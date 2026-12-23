#!chezscheme
;; (janetc bytecode): Janet's bytecode compiler, for disasm and marshal of natively compiled
;; functions, and for finding the operations Janet's optimizer drops.
;;
;; janetc compiles Janet to native code, so its functions carry no bytecode. A program that
;; uses disasm or marshal records the source form of each of its top-level functions (see lower-fn and
;; jfn-source! in the runtime); the first disasm of such a function compiles that form here,
;; as Janet would have, into a funcdef the runtime's asm/disasm/interpreter already handle.
;; The compiler runs it over each top-level form too (dropped-operations). Code evaluated under
;; (dyn :debug) runs as its bytecode (compile-thunk). Of the programs, only
;; those that disassemble, marshal or evaluate code import this library.
;;
;; This is a port of compile.c (scopes, slots, symbol resolution, calls, symbol and source
;; maps), specials.c (the special forms), cfuns.c (the inlined core functions), emit.c and
;; regalloc.c (instruction emission and register allocation), and of bytecode.c's
;; janet_bytecode_optimize at the default level 0 (jump threading, removal of unused writes
;; and dead code, constant/closure pruning and slot compaction). Compile errors raise; the
;; runtime then falls back to the arity-only description of the function.
;;
;; Differences from Janet, all from the value model: Janet's own macros that janetc lowers
;; as special forms (defn, when, let, each, ...) are expanded here as boot.janet expands
;; them (those whose expansion is not reproduced make the compile fail); janetc's builtins
;; are native procedures, so only the core functions cfuns.c inlines (+, <, in, ...) get
;; specialised code and calls to other functions get no arity checks; lints are not kept.
(library (janetc bytecode)
  (export janetc-bytecode-install! janetc-compile-function janetc-dropped-install!)
  (import (except (chezscheme) map) (janet runtime) (rename (only (janetc lower) map-in-order form-children core-sym core-public core-macro-name special-macro? set-find-dropped! core-name? bt indexed->list idempotent? expand-match janetc-global $curenv defn-attrs set-compile-bytecode!)
                                                              (map-in-order map)))

  (define (janetc-bytecode-install!) (set-bc-native-compiler! janetc-compile-function))
  (define (janetc-dropped-install!) (set-find-dropped! dropped-operations) (set-compile-bytecode! compile-thunk))

  ;; ---- opcodes (bytecode.c janet_instructions order) ----
  (define-syntax defops
    (syntax-rules () [(_ (name n) ...) (begin (define name n) ...)]))
  (defops (NOOP 0) (ERR 1) (TCHCK 2) (RET 3) (RETN 4) (ADDIM 5) (ADD 6) (SUBIM 7) (SUB 8)
          (MULIM 9) (MUL 10) (DIVIM 11) (DIV 12) (DIVF 13) (MOD 14) (REM 15) (BAND 16) (BOR 17)
          (BXOR 18) (BNOT 19) (SL 20) (SLIM 21) (SR 22) (SRIM 23) (SRU 24) (SRUIM 25) (MOVF 26)
          (MOVN 27) (JMP 28) (JMPIF 29) (JMPNO 30) (JMPNI 31) (JMPNN 32) (GT 33) (GTIM 34) (LT 35)
          (LTIM 36) (EQ 37) (EQIM 38) (CMP 39) (LDN 40) (LDT 41) (LDF 42) (LDI 43) (LDC 44) (LDU 45)
          (LDS 46) (SETU 47) (CLO 48) (PUSH 49) (PUSH2 50) (PUSH3 51) (PUSHA 52) (CALL 53) (TCALL 54)
          (RES 55) (SIG 56) (PROP 57) (IN 58) (GET 59) (PUT 60) (GETI 61) (PUTI 62) (LEN 63)
          (MKARR 64) (MKBUF 65) (MKSTR 66) (MKSTU 67) (MKTAB 68) (MKTUP 69) (MKBTP 70) (GTE 71)
          (LTE 72) (NEXT 73) (NEQ 74) (NEQIM 75) (CNCL 76))
  (define itypes
    '#(0 S ST S 0 SSI SSS SSI SSS SSI SSS SSI SSS SSS SSS SSS SSS SSS SSS SS SSS SSI SSS SSI SSS
       SSU SS SS L SL SL SL SL SSS SSI SSS SSI SSS SSI SSS S S S SI SC SES S SES SD S SS SSS S SS
       S SSS SSU SSS SSS SSS SSS SSU SSU SS S S S S S S S SSS SSS SSS SSS SSI SSS))
  (define (itype w) (let ([op (fxand w #x7f)]) (if (fx< op (vector-length itypes)) (vector-ref itypes op) 0)))
  (define (u32 x) (bitwise-and x #xFFFFFFFF))
  (define (s32 w) (if (>= w #x80000000) (- w #x100000000) w))
  (define (w-ds w) (bitwise-arithmetic-shift-right (s32 w) 8))
  (define (w-es w) (bitwise-arithmetic-shift-right (s32 w) 16))

  ;; ---- slots (compile.h) ----
  (define SLOT-CONSTANT #x10000) (define SLOT-NAMED #x20000) (define SLOT-MUTABLE #x40000)
  (define SLOT-REF #x80000) (define SLOT-RETURNED #x100000) (define SLOT-SPLICED #x1000000)
  (define SLOTTYPE-ANY #xFFFF)
  (define FOPTS-TAIL #x10000) (define FOPTS-HINT #x20000) (define FOPTS-DROP #x40000)
  (define FOPTS-ACCEPT-SPLICE #x80000)
  (define SCOPE-FUNCTION 1) (define SCOPE-ENV 2) (define SCOPE-TOP 4) (define SCOPE-UNUSED 8)
  (define SCOPE-CLOSURE 16) (define SCOPE-WHILE 32)
  (define DEFFLAG-NO-SHADOWCHECK 1) (define DEFFLAG-NO-UNUSED 2)
  (define JANET-FUNCTION 12)
  (define INT32-MAX 2147483647)
  (define (flag? x f) (not (fx= 0 (fxand x f))))

  (define-record-type slot (fields (mutable constant) (mutable index) (mutable envindex) (mutable flags)))
  (define (slot-copy s) (make-slot (slot-constant s) (slot-index s) (slot-envindex s) (slot-flags s)))
  (define (slot-with-flags s f) (let ([c (slot-copy s)]) (slot-flags-set! c f) c))
  (define (janet-type x)
    (cond [(number? x) 0] [(eq? x jnil) 1] [(boolean? x) 2] [(string? x) 4] [(symbol? x) 5]
          [(jkw? x) 6] [(jarray? x) 7] [(or (vector? x) (pair? x) (null? x)) 8] [(jtable? x) 9]
          [(jstruct? x) 10] [(jbuffer? x) 11] [(procedure? x) 12] [else 14]))
  (define (cslot x) (make-slot x -1 -1 (fxior (fxsll 1 (janet-type x)) SLOT-CONSTANT)))
  ;; janet_checkint: a number that is an int32 is one to the compiler, and -0.0 is 0.
  (define (as-int x)
    (if (and (flonum? x) (flinteger? x) (fl<= -2147483648.0 x 2147483647.0)) (flonum->fixnum x) x))
  (define (nil-slot) (cslot jnil))
  (define-record-type fopts (fields flags hint))
  (define (fopts-default) (make-fopts 0 (nil-slot)))
  (define (fopts-with-flags o f) (make-fopts f (fopts-hint o)))

  ;; ---- register allocator (regalloc.c): a bitset of 32-bit chunks ----
  (define-record-type ra (fields (mutable bits) (mutable count) (mutable max) (mutable temps)))
  (define (ra-new) (make-ra 0 0 0 0))
  (define (ra-clone r) (make-ra (ra-bits r) (ra-count r) (ra-max r) 0))
  (define (ra-chunk r i) (bitwise-bit-field (ra-bits r) (* 32 i) (* 32 (+ i 1))))
  ;; Registers 240-255 are always allocated (reserved).
  (define (ra-push! r)
    (when (= (ra-count r) 7) (ra-bits-set! r (bitwise-ior (ra-bits r) (bitwise-arithmetic-shift-left #xFFFF0000 224))))
    (ra-count-set! r (+ 1 (ra-count r))))
  (define (ra-touch! r reg)
    (let loop () (when (>= (bitwise-arithmetic-shift-right reg 5) (ra-count r)) (ra-push! r) (loop)))
    (ra-bits-set! r (bitwise-ior (ra-bits r) (bitwise-arithmetic-shift-left 1 reg))))
  (define (ra-alloc1! r)
    (let ([reg (let loop ([c 0])
                 (cond [(= c (ra-count r)) (ra-push! r) (* 32 c)]
                       [(= (ra-chunk r c) #xFFFFFFFF) (loop (+ c 1))]
                       [else (+ (* 32 c) (bitwise-first-bit-set (bitwise-not (ra-chunk r c))))]))])
      (ra-bits-set! r (bitwise-ior (ra-bits r) (bitwise-arithmetic-shift-left 1 reg)))
      (when (> reg (ra-max r)) (ra-max-set! r reg))
      reg))
  (define (ra-findn r n)
    (let ([lim (* 32 (ra-count r))])
      (let loop ([i 0] [run 0])
        (if (>= i lim)
            (- (+ 1 i) run 1)
            (let ([run (if (bitwise-bit-set? (ra-bits r) i) 0 (+ run 1))])
              (if (= run n) (- (+ 1 i) n) (loop (+ i 1) run)))))))
  (define (ra-free! r reg)
    (ra-bits-set! r (bitwise-and (ra-bits r) (bitwise-not (bitwise-arithmetic-shift-left 1 reg)))))
  (define (ra-temp! r nth)
    (let ([oldmax (ra-max r)])
      (when (bitwise-bit-set? (ra-temps r) nth) (bc-error "regtemp already allocated"))
      (ra-temps-set! r (bitwise-ior (ra-temps r) (fxsll 1 nth)))
      (let ([reg (ra-alloc1! r)])
        (if (> reg #xFF)
            (let ([reg (+ #xF0 nth)]) (ra-max-set! r (max reg oldmax)) reg)
            reg))))
  (define (ra-freetemp! r reg nth)
    (ra-temps-set! r (bitwise-and (ra-temps r) (bitwise-not (fxsll 1 nth))))
    (when (< reg #xF0) (ra-free! r reg)))

  ;; ---- compiler state (compile.h JanetCompiler, JanetScope, SymPair) ----
  (define-record-type scope
    (fields name (mutable parent) (mutable child) (mutable consts) (mutable syms) (mutable defs)
            (mutable ra) ua (mutable envs) bytecode-start (mutable flags)))
  ;; death is #f while the binding is live (UINT32_MAX in Janet).
  (define-record-type sympair (fields (mutable slot) (mutable sym) (mutable sym2) (mutable keep) (mutable referenced) (mutable birth) (mutable death)))
  (define-record-type envref (fields envindex scope))
  ;; A funcdef under construction. symbolmap entries are #(birth death slot symbol), birth
  ;; 'upvalue (UINT32_MAX in Janet) for captured bindings, whose death is the env index.
  (define-record-type fdef
    (fields (mutable name) (mutable source) (mutable arity) (mutable min-arity) (mutable max-arity)
            (mutable vararg) (mutable structarg) (mutable namedargs) (mutable named-count)
            (mutable slotcount) (mutable bytecode) (mutable constants) (mutable defs)
            (mutable envs) (mutable sourcemap) (mutable symbolmap) (mutable closure-bitset)
            symbols?     ; whether it had a symbolmap before the optimizer, which may empty it
            upnames))    ; (env slot name) of the enclosing functions' locals in scope where it is made

  (define cur-scope #f)
  (define buf (make-vector 64 0))
  (define mapbuf (make-vector 64 #f))
  (define nbuf 0)
  (define cur-env jnil)
  (define cur-globals #f)     ; the bindings recorded with a function's source (source-globals)
  (define cur-source jnil)
  (define cur-line -1)
  (define cur-col -1)
  (define guard-depth 0)
  (define fun-tags #f)

  (define (bc-error msg . args)
    (error 'janetc-bytecode (if (null? args) msg (apply format msg args))))
  ;; What Janet refuses because its bytecode cannot hold it. Janet refuses it in the program too,
  ;; so dropped-operations reports it.
  (define (limit-error msg)
    (if finding (raise (vector msg cur-line cur-col)) (bc-error msg)))

  (define (emit! w)
    (when (= nbuf (vector-length buf))
      (let ([nb (make-vector (* 2 nbuf) 0)] [nm (make-vector (* 2 nbuf) #f)])
        (do ([i 0 (+ i 1)]) ((= i nbuf)) (vector-set! nb i (vector-ref buf i)) (vector-set! nm i (vector-ref mapbuf i)))
        (set! buf nb) (set! mapbuf nm)))
    (vector-set! buf nbuf (u32 w))
    (vector-set! mapbuf nbuf (cons cur-line cur-col))
    (set! nbuf (+ nbuf 1)))
  (define (buf-or! i x) (vector-set! buf i (u32 (bitwise-ior (vector-ref buf i) (u32 x)))))
  (define (sh x n) (bitwise-arithmetic-shift-left x n))

  ;; ---- emit.c ----
  (define (cur-ra) (scope-ra cur-scope))
  (define (allocfar)
    (let ([reg (ra-alloc1! (cur-ra))])
      (when (> reg #xFFFF) (bc-error "ran out of internal registers"))
      reg))
  (define (allocnear tag) (ra-temp! (cur-ra) tag))
  (define (fn-scope) (fn-scope-of cur-scope))
  (define (fn-scope-of scope)
    (let loop ([s scope]) (if (or (not s) (flag? (scope-flags s) SCOPE-FUNCTION)) s (loop (scope-parent s)))))
  (define (janet-equal? a b)
    (and (eq? (number? a) (number? b))
         (or (not (number? a)) (eq? (exact? a) (exact? b)))
         ($= a b)))
  (define (add-const! x)
    (let* ([s (fn-scope)] [cs (scope-consts s)])
      (let loop ([l cs] [i 0])
        (cond [(null? l)
               (when (>= i #xFFFF) (limit-error "too many constants"))
               (scope-consts-set! s (append cs (list x)))
               i]
              [(janet-equal? x (car l)) i]
              [else (loop (cdr l) (+ i 1))]))))
  (define (loadconst! k reg)
    (cond [(eq? k jnil) (emit! (fxior (sh reg 8) LDN))]
          [(boolean? k) (emit! (fxior (sh reg 8) (if k LDT LDF)))]
          [(let ([i (as-int k)]) (and (fixnum? i) (<= -32768 i 32767) i))
           => (lambda (i) (emit! (bitwise-ior (sh (u32 i) 16) (sh reg 8) LDI)))]
          [else (emit! (bitwise-ior (sh (add-const! k) 16) (sh reg 8) LDC))]))
  (define (movenear! dest src)
    (cond [(flag? (slot-flags src) (fxior SLOT-CONSTANT SLOT-REF))
           (loadconst! (slot-constant src) dest)
           (when (flag? (slot-flags src) SLOT-REF)
             (emit! (bitwise-ior (sh dest 16) (sh dest 8) GETI)))]
          [(>= (slot-envindex src) 0)
           (when (> (slot-index src) 255) (bc-error "upvalue index > 255, cannot load"))
           (emit! (bitwise-ior (sh (slot-index src) 24) (sh (slot-envindex src) 16) (sh dest 8) LDU))]
          [(not (= (slot-index src) dest))
           (emit! (bitwise-ior (sh (slot-index src) 16) (sh dest 8) MOVN))]))
  (define (moveback! dest src)
    (cond [(flag? (slot-flags dest) SLOT-REF)
           (let ([refreg (ra-temp! (cur-ra) 5)])
             (loadconst! (slot-constant dest) refreg)
             (emit! (bitwise-ior (sh src 16) (sh refreg 8) PUTI))
             (ra-freetemp! (cur-ra) refreg 5))]
          [(>= (slot-envindex dest) 0)
           (let ([src (if (> src 255)
                          (let ([ns (+ 5 #xF0)]) (emit! (bitwise-ior MOVN (sh src 16) (sh ns 8))) ns)
                          src)])
             (when (> (slot-index dest) 255) (bc-error "upvalue index > 255, cannot store"))
             (emit! (bitwise-ior (sh (slot-index dest) 24) (sh (slot-envindex dest) 16) (sh src 8) SETU)))]
          [(not (= (slot-index dest) src))
           (let ([src (if (> src 255)
                          (let ([ns (+ 5 #xF0)]) (emit! (bitwise-ior MOVN (sh src 16) (sh ns 8))) ns)
                          src)])
             (emit! (bitwise-ior (sh (slot-index dest) 16) (sh src 8) MOVF)))]))
  (define (free-regnear! s reg tag)
    (when (or (not (= reg (slot-index s))) (>= (slot-envindex s) 0)
              (flag? (slot-flags s) (fxior SLOT-CONSTANT SLOT-REF)))
      (ra-freetemp! (cur-ra) reg tag)))
  (define (regfar s tag)
    (if (and (< (slot-envindex s) 0) (>= (slot-index s) 0))
        (slot-index s)
        (let ([nearreg (ra-temp! (cur-ra) tag)])
          (movenear! nearreg s)
          (if (>= nearreg #xF0)
              (let ([reg (allocfar)])
                (emit! (bitwise-ior MOVF (sh nearreg 8) (sh reg 16)))
                (ra-freetemp! (cur-ra) nearreg tag)
                reg)
              (begin (ra-freetemp! (cur-ra) nearreg tag)
                     (ra-touch! (cur-ra) nearreg)
                     nearreg)))))
  (define (regnear s tag)
    (if (and (< (slot-envindex s) 0) (<= 0 (slot-index s) #xFF))
        (slot-index s)
        (let ([reg (ra-temp! (cur-ra) tag)]) (movenear! reg s) reg)))
  (define (sequal? a b)
    (and (= (fxand (slot-flags a) (fxnot SLOTTYPE-ANY)) (fxand (slot-flags b) (fxnot SLOTTYPE-ANY)))
         (= (slot-index a) (slot-index b))
         (= (slot-envindex a) (slot-envindex b))
         (or (not (flag? (slot-flags a) (fxior SLOT-REF SLOT-CONSTANT)))
             (janet-equal? (slot-constant a) (slot-constant b)))))
  (define (copy! dest src)
    (when (flag? (slot-flags dest) SLOT-CONSTANT) (bc-error "cannot write to constant"))
    (cond [(sequal? dest src) (void)]
          [(and (< (slot-envindex dest) 0) (<= 0 (slot-index dest) #xFF)) (movenear! (slot-index dest) src)]
          [(and (< (slot-envindex src) 0) (<= 0 (slot-index src) #xFF)) (moveback! dest (slot-index src))]
          [else (let ([near (allocnear 3)])
                  (movenear! near src)
                  (moveback! dest near)
                  (ra-freetemp! (cur-ra) near 3))]))
  (define (emit1s! op s rest wr)
    (let* ([reg (regnear s 0)] [label nbuf])
      (emit! (bitwise-ior op (sh reg 8) (sh (u32 rest) 16)))
      (when wr (moveback! s reg))
      (free-regnear! s reg 0)
      label))
  (define (emit-s! op s wr)
    (let* ([reg (regfar s 0)] [label nbuf])
      (emit! (bitwise-ior op (sh reg 8)))
      (when wr (moveback! s reg))
      (free-regnear! s reg 0)
      label))
  (define (emit-si! op s imm wr) (emit1s! op s imm wr))
  (define (emit-su! op s imm wr) (emit1s! op s imm wr))
  (define (emit2s! op s1 s2 rest wr)
    (let* ([r1 (regnear s1 0)] [r2 (regnear s2 1)] [label nbuf])
      (emit! (bitwise-ior op (sh r1 8) (sh r2 16) (sh (bitwise-and rest #xFF) 24)))
      (free-regnear! s2 r2 1)
      (when wr (moveback! s1 r1))
      (free-regnear! s1 r1 0)
      label))
  (define (emit-ss! op s1 s2 wr)
    (let* ([r1 (regnear s1 0)] [r2 (regfar s2 1)] [label nbuf])
      (emit! (bitwise-ior op (sh r1 8) (sh r2 16)))
      (free-regnear! s2 r2 1)
      (when wr (moveback! s1 r1))
      (free-regnear! s1 r1 0)
      label))
  (define (emit-ssi! op s1 s2 imm wr) (emit2s! op s1 s2 imm wr))
  (define (emit-ssu! op s1 s2 imm wr) (emit2s! op s1 s2 imm wr))
  (define (emit-sss! op s1 s2 s3 wr)
    (let* ([r1 (regnear s1 0)] [r2 (regnear s2 1)] [r3 (regnear s3 2)] [label nbuf])
      (emit! (bitwise-ior op (sh r1 8) (sh r2 16) (sh r3 24)))
      (free-regnear! s2 r2 1)
      (free-regnear! s3 r3 2)
      (when wr (moveback! s1 r1))
      (free-regnear! s1 r1 0)
      label))

  ;; ---- compile.c ----
  (define (freeslot! s)
    (unless (or (flag? (slot-flags s) (fxior SLOT-CONSTANT SLOT-REF SLOT-NAMED)) (>= (slot-envindex s) 0))
      (ra-free! (cur-ra) (slot-index s))))
  (define (sym-underscore? sym) (let ([s (symbol->string sym)]) (and (> (string-length s) 0) (char=? (string-ref s 0) #\_))))
  (define (nameslot! sym s flags)
    (let ([sp (make-sympair (slot-with-flags s (fxior (slot-flags s) SLOT-NAMED)) sym sym #f
                            (if (flag? flags DEFFLAG-NO-UNUSED) #t (sym-underscore? sym))
                            (if (> nbuf 0) (- nbuf 1) 0) #f)])
      (scope-syms-set! cur-scope (append (scope-syms cur-scope) (list sp)))))
  (define (farslot) (make-slot jnil (allocfar) -1 SLOTTYPE-ANY))
  (define (push-scope! flags name)
    (let ([s (make-scope name cur-scope #f '() '() '()
                         (if (and (not (flag? flags SCOPE-FUNCTION)) cur-scope) (ra-clone (scope-ra cur-scope)) (ra-new))
                         (ra-new) '() nbuf flags)])
      (when cur-scope (scope-child-set! cur-scope s))
      (set! cur-scope s)
      s))
  (define (pop-scope!)
    (let* ([old cur-scope] [new (scope-parent old)])
      (when (and new (not (flag? (scope-flags old) (fxior SCOPE-FUNCTION SCOPE-UNUSED))))
        (when (flag? (scope-flags old) SCOPE-CLOSURE)
          (scope-flags-set! new (fxior (scope-flags new) SCOPE-CLOSURE)))
        (when (< (ra-max (scope-ra new)) (ra-max (scope-ra old)))
          (ra-max-set! (scope-ra new) (ra-max (scope-ra old))))
        (for-each (lambda (p)
                    (let ([p (make-sympair (sympair-slot p) #f (sympair-sym2 p) (sympair-keep p)
                                           (sympair-referenced p) (sympair-birth p) (or (sympair-death p) nbuf))])
                      (when (sympair-keep p)
                        (sympair-sym2-set! p #f)
                        (ra-touch! (scope-ra new) (slot-index (sympair-slot p))))
                      (scope-syms-set! new (append (scope-syms new) (list p)))))
                  (scope-syms old)))
      (when new (scope-child-set! new #f))
      (set! cur-scope new)))
  (define (pop-scope-keepslot! retslot)
    (pop-scope!)
    (when (and cur-scope (< (slot-envindex retslot) 0) (>= (slot-index retslot) 0))
      (ra-touch! (scope-ra cur-scope) (slot-index retslot))))

  ;; A form recorded as the program was built can hold the core's own name of a macro or a
  ;; function (lower.sls, core-sym) that nothing has asked this process for.
  (define (note-core-name! sym)
    (let* ([s (symbol->string sym)] [n (string-length s)])
      (when (and (fx> n 5) (string=? (substring s 0 5) "core "))
        (core-sym (string->symbol (substring s 5 n))))))
  ;; Global names, as janet_resolve_ext sees them in janetc's environment.
  (define (global-binding sym)
    (cond [(and finding (assq sym (analysis-tops finding))) => cdr]
          [finding (let-values ([(kind v) ((analysis-global finding) sym)])
                      (if (eq? kind 'unknown) (cons 'def unknown-constant) (cons kind v)))]
          [(and cur-globals (assq sym cur-globals))
           => (lambda (p)
                (if (pair? (cdr p)) (cdr p) (entry-binding (cdr p))))]
          [else (note-core-name! sym)
                (call-with-values (lambda () (janetc-global (if (and cur-globals (not (core-public sym)) (core-name? sym)) (core-sym sym) sym) cur-env)) cons)]))
  (define (resolve sym)
    (let loop ([scope cur-scope] [foundlocal #t] [unused #f])
      (if (not scope)
          (let ([b (global-binding sym)])
            (case (car b)
              [(def macro) (cslot (cdr b))]
              [(var) (let ([s (cslot (cdr b))])
                       (slot-flags-set! s (fxand (fxior (slot-flags s) SLOT-REF SLOT-NAMED SLOT-MUTABLE SLOTTYPE-ANY)
                                                 (fxnot SLOT-CONSTANT)))
                       s)]
              [else (bc-error "unknown symbol ~a" sym)]))
          (let* ([unused (or unused (flag? (scope-flags scope) SCOPE-UNUSED))]
                 [pair (let find ([l (reverse (scope-syms scope))])
                         (cond [(null? l) #f] [(eq? (sympair-sym (car l)) sym) (car l)] [else (find (cdr l))]))])
            (if (not pair)
                (loop (scope-parent scope) (and foundlocal (not (flag? (scope-flags scope) SCOPE-FUNCTION))) unused)
                (let ([ret (slot-copy (sympair-slot pair))])
                  (sympair-referenced-set! pair #t)
                  (cond
                    [(flag? (slot-flags ret) (fxior SLOT-CONSTANT SLOT-REF)) ret]
                    [foundlocal (slot-envindex-set! ret -1) ret]
                    [unused (slot-index-set! ret 0) (slot-envindex-set! ret -1) ret]
                    [(> (slot-index ret) #xFF) (limit-error (format "too many closure upvalues: ~a" sym))]
                    [else
                     (let ([original scope])
                       (sympair-keep-set! pair #t)
                       (let ([fs (fn-scope-of scope)])
                         (unless fs (bc-error "invalid scopes"))
                         (scope-flags-set! fs (fxior (scope-flags fs) SCOPE-ENV))
                         (ra-touch! (scope-ua fs) (slot-index ret))
                         (let down ([s (scope-child fs)] [envindex -1])
                           (if (not s)
                               (begin (slot-envindex-set! ret envindex) ret)
                               (if (flag? (scope-flags s) SCOPE-FUNCTION)
                                   (let find ([es (scope-envs s)] [j 0])
                                     (cond [(null? es)
                                            (scope-envs-set! s (append (scope-envs s) (list (make-envref envindex original))))
                                            (down (scope-child s) j)]
                                           [(= (envref-envindex (car es)) envindex) (down (scope-child s) j)]
                                           [else (find (cdr es) (+ j 1))]))
                                   (down (scope-child s) envindex))))))])))))))
  (define (return-slot! s)
    (if (flag? (slot-flags s) SLOT-RETURNED)
        s
        (begin
          (if (and (flag? (slot-flags s) SLOT-CONSTANT) (eq? (slot-constant s) jnil))
              (emit! RETN)
              (emit-s! RET s #f))
          (slot-with-flags s (fxior (slot-flags s) SLOT-RETURNED)))))
  (define (gettarget opts)
    (let ([h (fopts-hint opts)])
      (if (and (flag? (fopts-flags opts) FOPTS-HINT) (< (slot-envindex h) 0) (<= 0 (slot-index h) #xFF))
          h
          (make-slot jnil (allocfar) -1 0))))
  (define (toslots vals)
    (let ([o (make-fopts FOPTS-ACCEPT-SPLICE (nil-slot))])
      (map (lambda (v) (value o v)) vals)))
  ;; A dictionary's entries in its order, and as janetc_toslotskv sorts them.
  (define (entries h) (map cons (dict-keys h) (dict-values h)))
  (define (sorted-entries h) (list-sort (lambda (a b) (< ($cmp (car a) (car b)) 0)) (entries h)))
  (define (toslotskv ds)
    (let ([o (make-fopts FOPTS-ACCEPT-SPLICE (nil-slot))])
      (apply append (map (lambda (kv) (let* ([k (value o (car kv))] [v (value o (cdr kv))]) (list k v))) (sorted-entries ds)))))
  (define (spliced? s) (flag? (slot-flags s) SLOT-SPLICED))
  (define (pushslots! slots)
    (let loop ([s slots] [min-arity 0] [splice #f])
      (cond
        [(null? s) (if splice (- -1 min-arity) min-arity)]
        [(spliced? (car s)) (emit-s! PUSHA (car s) #f) (loop (cdr s) min-arity #t)]
        [(null? (cdr s)) (emit-s! PUSH (car s) #f) (loop (cdr s) (+ min-arity 1) splice)]
        [(spliced? (cadr s)) (emit-s! PUSH (car s) #f) (emit-s! PUSHA (cadr s) #f) (loop (cddr s) (+ min-arity 1) #t)]
        [(null? (cddr s)) (emit-ss! PUSH2 (car s) (cadr s) #f) (loop (cddr s) (+ min-arity 2) splice)]
        [(spliced? (caddr s))
         (emit-ss! PUSH2 (car s) (cadr s) #f) (emit-s! PUSHA (caddr s) #f) (loop (cdddr s) (+ min-arity 2) #t)]
        [else (emit-sss! PUSH3 (car s) (cadr s) (caddr s) #f) (loop (cdddr s) (+ min-arity 3) splice)])))
  (define (freeslots! slots) (for-each freeslot! slots))
  (define (throwaway! opts x)
    (let ([start nbuf])
      (push-scope! SCOPE-UNUSED "unused")
      (if finding
          (let ([ops (analysis-ops finding)])
            (value opts x)
            ;; Janet's test is right, but the constant may be one janetc has another value for.
            (analysis-ops-set! finding (append (map (lambda (o) (cons (car o) #f)) (list-head (analysis-ops finding) (- (length (analysis-ops finding)) (length ops)))) ops)))
          (value opts x))
      (pop-scope!)
      (set! nbuf start)))
  (define (fun-tag f)
    (and (procedure? f)
         (let ([t (or fun-tags (init-fun-tags!))]) (hashtable-ref t f #f))))
  (define (call! opts slots fun form)
    (let ([o (and (flag? (slot-flags fun) SLOT-CONSTANT) (not (exists spliced? slots))
                  (let ([tag (fun-tag (slot-constant fun))]) (and tag (vector-ref optimizers (- tag 1)))))])
      (let ([ret
             (if (and o (or (not (car o)) ((car o) slots)))
                 (let* ([start nbuf] [r ((cdr o) opts slots)])
                   (when finding (note-operation! form start))
                   r)
                 (let ([min-arity (pushslots! slots)])
                   (when (flag? (slot-flags fun) SLOT-CONSTANT)
                     (let ([f (slot-constant fun)])
                       (cond [(procedure? f) (void)]  ; native functions are cfunctions here
                             [(or (eq? f jnil) (jarray? f) (jtable? f) (jstruct? f) (jbuffer? f) (string? f)
                                  (symbol? f) (vector? f) (pair? f) (null? f) (number? f) (boolean? f))
                              (when (eq? f jnil) (void))
                              (unless (eq? f jnil)
                                (when (or (> min-arity 1) (= min-arity 0))
                                  (bc-error "~a expects 1 argument, got ~a" ($describe f) min-arity))
                                (when (< min-arity -2)
                                  (bc-error "~a expects 1 argument, got at least ~a" ($describe f) (- -1 min-arity))))]
                             [(jkw? f) (when (= min-arity 0) (bc-error "~a expects at least 1 argument, got 0" ($describe f)))]
                             [else (void)])))
                   (if (and (flag? (fopts-flags opts) FOPTS-TAIL) (not (flag? (scope-flags cur-scope) SCOPE-TOP)))
                       (begin (emit-s! TCALL fun #f)
                              (let ([r (nil-slot)]) (slot-flags-set! r SLOT-RETURNED) r))
                       (let ([r (gettarget opts)])
                         (emit-ss! CALL r fun #t)
                         r))))])
        (freeslots! slots)
        ret)))
  (define (maker! opts slots op)
    (let ([inline (for-all (lambda (s) (and (flag? (slot-flags s) SLOT-CONSTANT) (not (spliced? s)))) slots)])
      (cond
        [(and inline (= op MKSTU))
         (let ([r (cslot (apply $make-struct (map slot-constant slots)))]) (freeslots! slots) r)]
        [(and inline (= op MKTUP))
         (let ([r (cslot (list->vector (map slot-constant slots)))]) (freeslots! slots) r)]
        [else
         (pushslots! slots)
         (freeslots! slots)
         (let ([r (gettarget opts)]) (emit-s! op r #t) r)])))

  ;; janetc's forms: a paren tuple is a list, a bracket tuple a vector; forms built at run
  ;; time by macros are mutable vectors (paren tuples), taken as calls.
  (define (form-map x)
    (let ([m (if (or (pair? x) (vector? x)) ($tuple/sourcemap x) '#(-1 -1))])
      (and (vector? m) (>= (vector-ref m 0) 0) m)))
  (define (runtime-form x)
    (cond [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0))
           (map runtime-form (vector->list x))]
          [else x]))
  (define (macro-binding name)
    (let ([b (global-binding name)])
      (case (car b) [(macro) (cdr b)] [(special) 'special] [else #f])))

  ;; A name for a local of a macro's expansion, as gensym makes them. The forms compiled hold
  ;; names gensym made as the program was built, so these start far from its first.
  (define symbols-made (expt 62 5))
  (define (fresh-symbol)
    (set! symbols-made (+ symbols-made 1))
    (gensym-symbol symbols-made))
  ;; compile.c macroexpand1: (values expanded? form special)
  (define (macroexpand1 x)
    (define (expand-special name x)
      (let ([y (runtime-form (expand-janet-macro name (cdr x)))])
        ;; (++ x) and the like: the operation is the macro form's.
        (when (and finding (memq name '(++ -- += -= *= /=))) (hashtable-set! (analysis-origins finding) (caddr y) x))
        y))
    ;; boot.janet's defn and its kin, with the metadata a definition that runs records.
    (define (expand-defn name x)
      (let ([fname (cadr x)])
        `(def ,fname
           ,@(if (memq name '(defmacro defmacro-)) (list ($kw "macro")) '())
           ,@(if (memq name '(defn- defmacro-)) (list ($kw "private")) '())
           ,@(defn-attrs x)
           (fn ,fname ,@(let loop ([l (cddr x)]) (if (or (pair? (car l)) (null? (car l)) (vector? (car l))) l (loop (cdr l))))))))
    ;; A bracketed tuple has a position too.
    (when (or (pair? x) (and (vector? x) (fx> (vector-length x) 0)))
      (let ([m (form-map x)]) (when m (set! cur-line (vector-ref m 0)) (set! cur-col (vector-ref m 1)))))
    (if (not (pair? x))
        (values #f x #f)
        (begin
          (let ([head (car x)])
            (cond
              [(not (symbol? head)) (values #f x #f)]
              [(special-form head) => (lambda (s) (values #f x s))]
              [(eq? head '%%core) (values #t (cons (core-sym (cadr x)) (cddr x)) #f)]
              [(or finding expander)
               (let-values ([(kind y) ((if finding (analysis-expand finding) expander) x)])
                 (case kind
                   [(macro) (values #t y #f)]
                   [(special)
                    (values #t (if (and expander (memq y '(defn defn- defmacro defmacro-))) (expand-defn y x) (expand-special y x)) #f)]
                   [else (values #f x #f)]))]
              [else
               (let ([m (macro-binding head)])
                 (cond [(not m) (values #f x #f)]
                       [(eq? m 'special) (values #t (expand-special (or (core-public head) head) x) #f)]
                       [(procedure? m)
                        (values #t (runtime-form
                                     (guard (c [#t (bc-error "(macro) ~a" (if (condition? c) (condition-message* c) ($describe c)))])
                                       (apply m (cdr x))))
                                #f)]
                       [else (values #f x #f)]))])))))
  (define (condition-message* c)
    (if (message-condition? c) (condition-message c) "macro failed"))

  (define (value opts x)
    (let ([line cur-line] [col cur-col])
      (set! guard-depth (- guard-depth 1))
      (when (<= guard-depth 0) (bc-error "recursed too deeply"))
      (let-values ([(x spec) (let loop ([x x] [i 200])
                               (when (= i 0) (bc-error "recursed too deeply in macro expansion"))
                               (let-values ([(again x spec) (macroexpand1 x)])
                                 (if again (loop x (- i 1)) (values x spec))))])
        (let* ([ret (cond
                      [spec (spec opts (cdr x))]
                      [(pair? x)
                       (let* ([head (value (fopts-default) (car x))]
                              [r (call! opts (toslots (cdr x)) head x)])
                         (freeslot! head)
                         (slot-with-flags r (fxand (slot-flags r) (fxnot SLOT-SPLICED))))]
                      [(null? x) (cslot '#())]
                      [(vector? x)
                       (let ([r (maker! opts (toslots (vector->list x)) MKTUP)])
                         (slot-with-flags r (fxand (slot-flags r) (fxnot SLOT-SPLICED))))]
                      [(symbol? x) (resolve x)]
                      [(jarray? x) (maker! opts (toslots ($->list x)) MKARR)]
                      [(jstruct? x) (maker! opts (toslotskv x) MKSTU)]
                      [(jtable? x) (maker! opts (toslotskv x) MKTAB)]
                      [(jbuffer? x) (maker! opts (toslots (list (jbuffer->string x))) MKBUF)]
                      [else (cslot x)])]
               [ret (if (flag? (fopts-flags opts) FOPTS-TAIL) (return-slot! ret) ret)]
               [ret (if (flag? (fopts-flags opts) FOPTS-HINT)
                        (begin (copy! (fopts-hint opts) ret) (fopts-hint opts))
                        ret)])
          (set! cur-line line) (set! cur-col col)
          (set! guard-depth (+ guard-depth 1))
          ret))))

  ;; (env slot name) for those of syms, function s's named locals, that scope's function reaches
  ;; through its environment for s.
  (define (env-names scope s syms)
    (let loop ([es (scope-envs scope)] [j 0])
      (cond [(null? es) '()]
            [(eq? (fn-scope-of (envref-scope (car es))) s)
             (map (lambda (p) (list j (slot-index (sympair-slot p)) (sympair-sym p))) (filter sympair-sym syms))]
            [else (loop (cdr es) (+ j 1))])))
  ;; compile.c janetc_pop_funcdef
  (define (pop-funcdef! name)
    (let* ([scope cur-scope]
           [start (scope-bytecode-start scope)]
           [slotcount (+ 1 (ra-max (scope-ra scope)))]
           [len (- nbuf start)]
           [code (let ([v (make-vector len)]) (do ([i 0 (+ i 1)]) ((= i len) v) (vector-set! v i (vector-ref buf (+ start i)))))]
           [smap (and (not (eq? cur-source jnil))
                      (let ([v (make-vector len)]) (do ([i 0 (+ i 1)]) ((= i len) v) (vector-set! v i (vector-ref mapbuf (+ start i))))))]
           [ua (scope-ua scope)]
           [clobits (and (> (ra-count ua) 0)
                         (let* ([slotchunks (+ 1 (bitwise-arithmetic-shift-right (- slotcount 1) 5))]
                                [numchunks (min slotchunks (ra-count ua))]
                                [b (bitwise-bit-field (ra-bits ua) 0 (* 32 numchunks))])
                           (if (and (> (ra-count ua) 7) (> slotchunks 7))
                               (bitwise-and b (bitwise-not (bitwise-arithmetic-shift-left #xFFFF0000 224)))
                               b)))]
           [locals
            (append
              (let chain ([s (let top ([s cur-scope]) (if (scope-parent s) (top (scope-parent s)) s))])
                (if (not s)
                    '()
                    (append
                      (let envs ([es (scope-envs scope)] [j 0])
                        (cond [(null? es) '()]
                              [(eq? (envref-scope (car es)) s)
                               (append (map (lambda (p) (vector 'upvalue j (slot-index (sympair-slot p)) (sympair-sym2 p)))
                                            (filter sympair-sym2 (scope-syms s)))
                                       (envs (cdr es) (+ j 1)))]
                              [else (envs (cdr es) (+ j 1))]))
                      (chain (scope-child s)))))
              (map (lambda (p)
                     (vector (if (> start (sympair-birth p)) 0 (- (sympair-birth p) start))
                             (if (sympair-death p) (- (sympair-death p) start) len)
                             (slot-index (sympair-slot p)) (sympair-sym2 p)))
                   (filter sympair-sym2 (scope-syms scope))))]
           ;; The symbolmap leaves out the locals of a block (do, let) that a closure captured.
           [upnames
            (let up ([s (scope-parent scope)] [seen '()])
              (cond [(not s) '()]
                    [(flag? (scope-flags s) SCOPE-FUNCTION)
                     (append (env-names scope s (append (scope-syms s) seen)) (up (scope-parent s) '()))]
                    [else (up (scope-parent s) (append (scope-syms s) seen))]))]
           [def (make-fdef (and name (symbol->string name)) cur-source 0 0 0 #f #f #f 0 slotcount code
                           (list->vector (scope-consts scope)) (list->vector (scope-defs scope))
                           (list->vector (map envref-envindex (scope-envs scope)))
                           smap (list->vector locals) clobits (pair? locals) upnames)])
      (set! nbuf start)
      (pop-scope!)
      def))
  (define (add-funcdef! def)
    (let ([s (fn-scope)])
      (unless s (bc-error "could not add funcdef"))
      (scope-defs-set! s (append (scope-defs s) (list def)))
      (- (length (scope-defs s)) 1)))

  ;; ---- specials.c ----
  (define (check-16bit-jump a b) (unless (<= -32768 (- b a) 32767) (bc-error "bad 16-bit jump, too large")))
  (define (check-24bit-jump a b) (unless (<= (- #x1000000) (- b a) #xFFFFFF) (bc-error "bad 24-bit jump, too large")))
  (define (sp-quote opts argv)
    (unless (= (length argv) 1) (bc-error "expected 1 argument to quote"))
    (cslot (quoted-datum (car argv))))
  ;; A quoted form as janetc evaluates it: an empty paren tuple is the empty tuple.
  (define (quoted-datum x)
    (cond [(null? x) '#()]
          [(pair? x) (let ([m (form-map x)] [l (map quoted-datum x)]) (if m ($tuple/setmap l (vector-ref m 0) (vector-ref m 1)) l))]
          [else x]))
  (define (sp-splice opts argv)
    (unless (flag? (fopts-flags opts) FOPTS-ACCEPT-SPLICE)
      (bc-error "splice can only be used in function parameters and data constructors, it has no effect here"))
    (unless (= (length argv) 1) (bc-error "expected 1 argument to splice"))
    (let ([r (value opts (car argv))]) (slot-with-flags r (fxior (slot-flags r) SLOT-SPLICED))))
  (define (qq-slots opts slots op)
    (let ([target (gettarget opts)])
      (pushslots! slots)
      (freeslots! slots)
      (emit-s! op target #t)
      target))
  (define (qq-form opts x depth level)
    (when (= depth 0) (bc-error "quasiquote too deeply nested"))
    (let ([sub (fopts-with-flags opts (fxand (fopts-flags opts) (fxnot FOPTS-HINT)))])
      (cond
        [(or (pair? x) (null? x) (vector? x))
         (let* ([items (if (vector? x) (vector->list x) x)]
                [len (length items)])
           (let-values ([(unq level)
                         (if (and (> len 1) (symbol? (car items)))
                             (cond [(eq? (car items) 'unquote) (if (= level 0) (values #t level) (values #f (- level 1)))]
                                   [(eq? (car items) 'quasiquote) (values #f (+ level 1))]
                                   [else (values #f level)])
                             (values #f level))])
             (if unq
                 (value (make-fopts FOPTS-ACCEPT-SPLICE (nil-slot)) (cadr items))
                 (qq-slots opts (map (lambda (i) (qq-form sub i (- depth 1) level)) items)
                           (if (and (vector? x) (bracket-form? x)) MKBTP MKTUP)))))]
        [(jarray? x)
         (qq-slots opts (map (lambda (i) (qq-form sub i (- depth 1) level)) ($->list x)) MKARR)]
        [(jdict? x)
         (qq-slots opts
                   (apply append
                          (map (lambda (kv)
                                 (let* ([k (qq-form sub (car kv) (- depth 1) level)]
                                        [v (qq-form sub (cdr kv) (- depth 1) level)])
                                   (list (slot-with-flags k (fxand (slot-flags k) (fxnot SLOT-SPLICED)))
                                         (slot-with-flags v (fxand (slot-flags v) (fxnot SLOT-SPLICED))))))
                               (entries x)))
                   (if (jtable? x) MKTAB MKSTU))]
        [else (cslot x)])))
  (define (sp-quasiquote opts argv)
    (unless (= (length argv) 1) (bc-error "expected 1 argument to quasiquote"))
    (qq-form opts (car argv) guard-depth 0))
  (define (sp-unquote opts argv) (bc-error "cannot use unquote here"))

  ;; destructure: returns whether `right` can be freed.
  (define (destructure! left right leaf attr)
    (cond
      [(symbol? left) (leaf left right attr)]
      [(or (pair? left) (null? left) (vector? left) (jarray? left))
       (let ([values* (list->vector (cond [(vector? left) (vector->list left)] [(jarray? left) ($->list left)] [else left]))])
         (let ([len (vector-length values*)])
           (let loop ([i 0])
             (when (< i len)
               (let ([nextright (farslot)] [subval (vector-ref values* i)])
                 (if (eq? subval '&)
                     (begin
                       (when (>= (+ i 1) len) (bc-error "expected symbol following '& in destructuring pattern"))
                       (when (< (+ i 2) len) (bc-error "expected a single symbol follow '& in destructuring pattern"))
                       (unless (symbol? (vector-ref values* (+ i 1)))
                         (bc-error "expected symbol following '& in destructuring pattern, found ~a" ($describe (vector-ref values* (+ i 1)))))
                       (let* ([argi (farslot)] [arg (farslot)] [lens (farslot)])
                         (emit-si! LDI argi i #f)
                         (emit-ss! LEN lens right #f)
                         (let* ([start (emit-sss! LT arg argi lens #f)]
                                [condj (emit-si! JMPNO arg 0 #f)])
                           (emit-sss! GET arg right argi #f)
                           (emit-s! PUSH arg #f)
                           (emit-ssi! ADDIM argi argi 1 #f)
                           (let ([loopj nbuf])
                             (emit! JMP)
                             (let ([exit nbuf])
                               (check-16bit-jump condj exit)
                               (check-24bit-jump start loopj)
                               (buf-or! condj (sh (- exit condj) 16))
                               (buf-or! loopj (sh (- start loopj) 8)))))
                         (freeslot! argi) (freeslot! arg) (freeslot! lens)
                         (emit-s! MKTUP nextright #t)
                         (leaf (vector-ref values* (+ i 1)) nextright attr)
                         (freeslot! nextright)))
                     (begin
                       (let ([start nbuf])
                         (if (< i #x100)
                             (emit-ssu! GETI nextright right i #t)
                             (emit-sss! IN nextright right (cslot i) #t))
                         (when finding (note-operation! (lookup-of left i) start)))
                       (set! guard-depth (- guard-depth 1))
                       (when (destructure! subval nextright leaf attr) (freeslot! nextright))
                       (set! guard-depth (+ guard-depth 1))
                       (loop (+ i 1)))))))))
       #t]
      [(jdict? left)
       (for-each (lambda (kv)
                   (let* ([nextright (farslot)] [k (value (fopts-default) (car kv))] [start nbuf])
                     (emit-sss! IN nextright right k #t)
                     (when finding (note-operation! (lookup-of left (car kv)) start))
                     (set! guard-depth (- guard-depth 1))
                     (when (destructure! (cdr kv) nextright leaf attr) (freeslot! nextright))
                     (set! guard-depth (+ guard-depth 1))))
                 (entries left))
       #t]
      [else (bc-error "unexpected type in destructuring, got ~a" ($describe left))]))

  (define (sp-varset opts argv)
    (unless (= (length argv) 2) (bc-error "expected 2 arguments to set"))
    (let ([target (car argv)] [v (cadr argv)])
      (cond
        [(symbol? target)
         (let ([dest (resolve target)])
           (unless (flag? (slot-flags dest) SLOT-MUTABLE) (bc-error "cannot set constant"))
           (let ([ret (value (make-fopts FOPTS-HINT dest) v)])
             (copy! dest ret)
             ret))]
        [(pair? target)
         (unless (= (length target) 2) (bc-error "expected 2 element tuple for l-value to set"))
         (let* ([ds (value (fopts-default) (car target))]
                [key (value (fopts-default) (cadr target))]
                [rvalue (value (fopts-with-flags opts (fxand (fopts-flags opts) (fxnot (fxior FOPTS-TAIL FOPTS-DROP)))) v)])
           (emit-sss! PUT ds key rvalue #f)
           rvalue)]
        [else (bc-error "expected symbol or tuple for l-value to set")])))
  ;; handleattr: the metadata of a def or var, as an alist of keyword names.
  (define (handleattr kind argv)
    (when (< (length argv) 2) (bc-error "expected at least 2 arguments to ~a" kind))
    (let loop ([as (cdr argv)] [acc '()])
      (if (null? (cdr as))
          acc
          (let ([a (car as)])
            (cond [(pair? a) (bc-error "unexpected form - did you intend to use defn?")]
                  [(jkw? a) (loop (cdr as) (cons (cons (jkw-name a) #t) acc))]
                  [(string? a) (loop (cdr as) (cons (cons "doc" a) acc))]
                  [(jstruct? a) (loop (cdr as) (append (map (lambda (kv) (cons (if (jkw? (car kv)) (jkw-name (car kv)) (car kv)) (cdr kv)))
                                                            (sorted-entries a))
                                                       acc))]
                  [else (bc-error "cannot add metadata ~a to binding ~a" ($describe a) (if (symbol? (car argv)) (car argv) "<multiple bindings>"))])))))
  (define (attr-true? attr k) (let ([p (assoc k attr)]) (and p (jtruthy (cdr p)))))
  (define (splice-form? x) (and (pair? x) (eq? (car x) 'splice)))
  (define (dohead-destructure into opts lhs rhs)
    (when (<= guard-depth 0) (bc-error "C stack recursed too deeply"))
    (let* ([can-lhs (or (pair? lhs) (null? lhs) (vector? lhs) (jarray? lhs))]
           [rhs-indexed (or (jarray? rhs) (vector? rhs))]
           [drop (flag? (fopts-flags opts) FOPTS-DROP)]
           [sub-flags (fxand (fopts-flags opts) (fxnot (fxior FOPTS-TAIL FOPTS-DROP)))]
           [items (lambda (x) (cond [(vector? x) (vector->list x)] [(jarray? x) ($->list x)] [else x]))])
      (if (and drop can-lhs rhs-indexed
               (not (exists splice-form? (items rhs)))
               (not (memq '& (items lhs))))
          (let ([ls (items lhs)] [rs (items rhs)])
            (let loop ([ls ls] [rs rs] [into into])
              (if (null? ls)
                  into
                  (begin
                    (set! guard-depth (- guard-depth 1))
                    (let ([into (dohead-destructure into (make-fopts sub-flags (nil-slot)) (car ls) (if (null? rs) jnil (car rs)))])
                      (set! guard-depth (+ guard-depth 1))
                      (loop (cdr ls) (if (null? rs) rs (cdr rs)) into))))))
          (append into (list (cons lhs (value (make-fopts sub-flags (fopts-hint opts)) rhs)))))))
  (define (namelocal! head flags ret def-flags)
    (let* ([unnamed (and (not (flag? (slot-flags ret) SLOT-NAMED)) (> (slot-index ret) 0) (>= (slot-envindex ret) 0))]
           [alias (and (not (flag? flags SLOT-MUTABLE)) (not (flag? (slot-flags ret) SLOT-MUTABLE))
                       (flag? (slot-flags ret) SLOT-NAMED) (>= (slot-index ret) 0) (= (slot-envindex ret) -1))])
      (let-values ([(ret unnamed)
                    (cond [alias (values (slot-with-flags ret (fxand (slot-flags ret) (fxnot SLOT-MUTABLE))) #t)]
                          [(not unnamed) (let ([l (farslot)]) (copy! l ret) (values l #f))]
                          [else (values ret unnamed)])])
        (nameslot! head (slot-with-flags ret (fxior (slot-flags ret) flags))
                   (if (flag? (scope-flags cur-scope) SCOPE-TOP) (fxior def-flags DEFFLAG-NO-UNUSED) def-flags))
        (not unnamed))))
  (define (local-def-flags attr)
    (fxior (if (attr-true? attr "unused") DEFFLAG-NO-UNUSED 0) (if (attr-true? attr "shadow") DEFFLAG-NO-SHADOWCHECK 0)))
  (define (varleaf sym s attr)
    (if (flag? (scope-flags cur-scope) SCOPE-TOP)
        (let ([ref (cslot (list->jarray '()))])
          (cond [expander
                 (let-values ([(kind old) (janetc-global sym cur-env)])
                   (if (and (redef?) (eq? kind 'var) (not (jtruthy ($get (binding-entry sym) ($kw "redef")))))
                       (slot-constant-set! ref old)
                       ($array/push (slot-constant ref) jnil)))
                 (let ([e (attr-entry attr)])
                   ($put e ($kw "ref") (slot-constant ref))
                   ($put e ($kw "source-map") (source-position))
                   ($put cur-env sym e))]
                [finding (define-top! sym (cons 'var (slot-constant ref)))]
                [else (bc-error "top-level var is not compiled")])
          (emit-ssu! PUTI ref s 0 #f)
          #t)
        (namelocal! sym SLOT-MUTABLE s (local-def-flags attr))))
  ;; A binding's entry with the metadata, and the position its :source-map gives.
  (define (attr-entry attr)
    (let ([e ($make-table)])
      (for-each (lambda (a) ($put e (if (string? (car a)) ($kw (car a)) (car a)) (cdr a))) (reverse attr))
      e))
  (define (source-position) (vector cur-source cur-line cur-col))
  (define (redef?) (jtruthy ($get cur-env ($kw "redef"))))
  (define (binding-entry sym) (let ([e ($get cur-env sym)]) (if (jtable? e) e ($make-table))))
  (define (defleaf sym s attr)
    (if (flag? (scope-flags cur-scope) SCOPE-TOP)
        (if expander
            (let ([e (attr-entry attr)])
              ($put e ($kw "source-map") (source-position))
              (cond [(redef?)
                     (let* ([old (binding-entry sym)]
                            [ref (if (and (jtruthy ($get old ($kw "redef"))) (jarray? ($get old ($kw "ref"))))
                                     ($get old ($kw "ref"))
                                     (list->jarray (list jnil)))])
                       ($put e ($kw "redef") #t)
                       ($put e ($kw "ref") ref)
                       (emit-ssu! PUTI (cslot ref) s 0 #f))]
                    [else (emit-sss! PUT (cslot e) (cslot ($kw "value")) s #f)])
              (namelocal! sym 0 s (local-def-flags attr))
              ($put cur-env sym e)
              #t)
            (begin
              (unless finding (bc-error "top-level def is not compiled"))
              (define-top! sym (cons 'def unknown-constant))
              (emit-sss! PUT (cslot ($make-table)) (cslot ($kw "value")) s #f)
              #t))
        (namelocal! sym 0 s (local-def-flags attr))))
  (define (sp-def opts argv)
    (let* ([attr (handleattr "def" argv)]
           [opts (fopts-with-flags opts (fxand (fopts-flags opts) (fxnot FOPTS-HINT)))]
           [into (dohead-destructure '() opts (car argv) (car (last-pair argv)))])
      (fold-left (lambda (ret p) (destructure! (car p) (cdr p) defleaf attr) (cdr p)) (nil-slot) into)))
  (define (sp-var opts argv)
    (let* ([attr (handleattr "var" argv)]
           [into (dohead-destructure '() opts (car argv) (car (last-pair argv)))])
      (fold-left (lambda (ret p) (destructure! (car p) (cdr p) varleaf attr) (cdr p)) (nil-slot) into)))
  ;; (= nil x) or (not= nil x) with the function value at the head: (values match? x)
  (define (check-nil-form x tag)
    (if (and (pair? x) (= (length x) 3) (procedure? (car x)) (eqv? (fun-tag (car x)) tag))
        (cond [(eq? (cadr x) jnil) (values #t (caddr x))]
              [(eq? (caddr x) jnil) (values #t (cadr x))]
              [else (values #f x)])
        (values #f x)))
  (define TAG-EQ 24) (define TAG-NEQ 25)
  (define (sp-if opts argv)
    (unless (<= 2 (length argv) 3) (bc-error "expected 2 or 3 arguments to if"))
    (let* ([tail (flag? (fopts-flags opts) FOPTS-TAIL)]
           [drop (flag? (fopts-flags opts) FOPTS-DROP)]
           [truebody (cadr argv)]
           [falsebody (if (> (length argv) 2) (caddr argv) jnil)]
           [bodyopts (fopts-with-flags opts (fxand (fopts-flags opts) (fxnot FOPTS-ACCEPT-SPLICE)))]
           [target (if (or drop tail) (nil-slot) (gettarget opts))])
      (push-scope! 0 "if")
      (let*-values ([(condform ifnjmp)
                     (let-values ([(m x) (check-nil-form (car argv) TAG-EQ)])
                       (if m (values x JMPNN)
                           (let-values ([(m x) (check-nil-form (car argv) TAG-NEQ)])
                             (if m (values x JMPNI) (values (car argv) JMPNO)))))])
        (let ([cnd (value (fopts-default) condform)])
          (check-known! cnd)
          (if (flag? (slot-flags cnd) SLOT-CONSTANT)
              (let* ([c (slot-constant cnd)]
                     [swap (or (and (= ifnjmp JMPNO) (not (jtruthy c)))
                               (and (= ifnjmp JMPNI) (eq? c jnil))
                               (and (= ifnjmp JMPNN) (not (eq? c jnil))))]
                     [tb (if swap falsebody truebody)] [fb (if swap truebody falsebody)])
                (push-scope! 0 "if-true")
                (let ([right (value bodyopts tb)])
                  (unless (or drop tail) (copy! target right)))
                (pop-scope!)
                (unless (eq? fb jnil) (throwaway! bodyopts fb))
                (pop-scope!)
                target)
              (let ([labeljr (emit-si! ifnjmp cnd 0 #f)])
                (push-scope! 0 "if-true")
                (let ([left (value bodyopts truebody)])
                  (unless (or drop tail) (copy! target left)))
                (pop-scope!)
                (let ([labeljd nbuf])
                  (unless (or tail (and drop (eq? falsebody jnil))) (emit! JMP))
                  (let ([labelr nbuf])
                    (push-scope! 0 "if-false")
                    (let ([right (value bodyopts falsebody)])
                      (unless (or drop tail) (copy! target right)))
                    (pop-scope!)
                    (pop-scope!)
                    (let ([labeld nbuf])
                      (when (< labeljr labeld)
                        (check-16bit-jump labeljr labelr)
                        (buf-or! labeljr (sh (- labelr labeljr) 16))
                        (when (and (not tail) (< labeljd labeld))
                          (check-24bit-jump labeljd labeld)
                          (buf-or! labeljd (sh (- labeld labeljd) 8))))
                      (if tail (slot-with-flags target (fxior (slot-flags target) SLOT-RETURNED)) target))))))))))
  (define (body-forms opts argv)
    (let loop ([as argv] [ret (nil-slot)])
      (if (null? as)
          ret
          (let* ([last (null? (cdr as))]
                 [sub (if last (fopts-with-flags opts (fxand (fopts-flags opts) (fxnot FOPTS-ACCEPT-SPLICE))) (make-fopts FOPTS-DROP (nil-slot)))]
                 [r (value sub (car as))])
            (unless last (freeslot! r))
            (loop (cdr as) r)))))
  (define (sp-do opts argv)
    (push-scope! 0 "do")
    (let ([ret (body-forms opts argv)])
      (pop-scope-keepslot! ret)
      ret))
  (define (sp-upscope opts argv) (body-forms opts argv))
  (define (sp-break opts argv)
    (when (> (length argv) 1) (bc-error "expected at most 1 argument"))
    (let ([scope (let up ([s cur-scope]) (if (or (not s) (flag? (scope-flags s) (fxior SCOPE-FUNCTION SCOPE-WHILE))) s (up (scope-parent s))))])
      (unless scope (bc-error "break must occur in while loop or closure"))
      (cond
        [(flag? (scope-flags scope) SCOPE-FUNCTION)
         (if (and (not (flag? (scope-flags scope) SCOPE-WHILE)) (pair? argv))
             (begin (value (make-fopts FOPTS-TAIL (nil-slot)) (car argv)) (nil-slot))
             (begin (when (pair? argv) (value (make-fopts FOPTS-DROP (nil-slot)) (car argv)))
                    (emit! RETN)
                    (nil-slot)))]
        [else
         (when (pair? argv) (value (make-fopts FOPTS-DROP (nil-slot)) (car argv)))
         (emit! (fxior #x80 JMP))
         (nil-slot)])))
  (define (sp-while opts argv)
    (when (< (length argv) 1) (bc-error "expected at least 1 argument to while"))
    (let ([labelwt nbuf] [tempscope (push-scope! SCOPE-WHILE "while")])
      (let*-values ([(is-nil c1) (check-nil-form (car argv) TAG-EQ)]
                    [(is-notnil condform) (check-nil-form c1 TAG-NEQ)])
        (let* ([ifjmp (cond [is-notnil JMPNN] [is-nil JMPNI] [else JMPIF])]
               [ifnjmp (cond [is-notnil JMPNI] [is-nil JMPNN] [else JMPNO])]
               [cnd (let ([c (value (fopts-default) condform)]) (check-known! c) c)]
               [const (flag? (slot-flags cnd) SLOT-CONSTANT)]
               [never (and const (let ([c (slot-constant cnd)])
                                   (cond [is-nil (not (eq? c jnil))] [is-notnil (eq? c jnil)] [else (not (jtruthy c))])))])
          (if never
              (begin (pop-scope!) (nil-slot))
              (let ([infinite const])
                (let ([labelc (if infinite 0 (emit-si! ifnjmp cnd 0 #f))])
                  (for-each (lambda (b) (freeslot! (value (make-fopts FOPTS-DROP (nil-slot)) b))) (cdr argv))
                  (if (flag? (scope-flags tempscope) SCOPE-CLOSURE)
                      ;; A closure was made in the loop: recompile it as a tail-recursive function.
                      (begin
                        (scope-flags-set! tempscope (fxior (scope-flags tempscope) SCOPE-UNUSED))
                        (pop-scope!)
                        (set! nbuf labelwt)
                        (let ([fs (push-scope! SCOPE-FUNCTION "while-iife")])
                          (let ([cnd (value (fopts-default) condform)])
                            (unless (flag? (slot-flags cnd) SLOT-CONSTANT)
                              (emit-si! ifjmp cnd 2 #f)
                              (emit! RETN)))
                          (for-each (lambda (b) (freeslot! (value (make-fopts FOPTS-DROP (nil-slot)) b))) (cdr argv))
                          (let ([tempself (ra-temp! (scope-ra fs) 0)])
                            (emit! (fxior LDS (sh tempself 8)))
                            (emit! (fxior TCALL (sh tempself 8)))
                            (ra-freetemp! (cur-ra) tempself 0)))
                        (let* ([def (pop-funcdef! 'while)]
                               [defindex (add-funcdef! def)])
                          (when (> defindex 255) (limit-error "too many closures"))
                          (unless (flag? (scope-flags cur-scope) SCOPE-UNUSED) (optimize! def))
                          (let ([cloreg (ra-temp! (cur-ra) 0)])
                            (emit! (bitwise-ior CLO (sh cloreg 8) (sh defindex 16)))
                            (emit! (bitwise-ior CALL (sh cloreg 8) (sh cloreg 16)))
                            (ra-freetemp! (cur-ra) cloreg 0))
                          (scope-flags-set! cur-scope (fxior (scope-flags cur-scope) SCOPE-CLOSURE))
                          (nil-slot)))
                      (let ([labeljt nbuf])
                        (emit! JMP)
                        (let ([labeld nbuf])
                          (unless infinite
                            (check-16bit-jump labelc labeld)
                            (buf-or! labelc (sh (- labeld labelc) 16)))
                          (check-24bit-jump labeljt labelwt)
                          (buf-or! labeljt (sh (- labelwt labeljt) 8))
                          (do ([i labelwt (+ i 1)]) ((= i labeld))
                            (when (= (vector-ref buf i) (fxior #x80 JMP))
                              (check-24bit-jump i labeld)
                              (vector-set! buf i (u32 (bitwise-ior JMP (sh (- labeld i) 8))))))
                          (pop-scope!)
                          (nil-slot)))))))))))
  (define (sp-fn opts argv)
    (scope-flags-set! cur-scope (fxior (scope-flags cur-scope) SCOPE-CLOSURE))
    (let ([fnscope (push-scope! SCOPE-FUNCTION "function")])
      (define (fail msg) (pop-scope!) (bc-error msg))
      (when (null? argv) (fail "expected at least 1 argument to function literal"))
      (let* ([head (car argv)]
             [selfref (symbol? head)]
             [hasname (or (symbol? head) (jkw? head))]
             [parami (if hasname 1 0)])
        (when (or (>= parami (length argv))
                  (let ([p (list-ref argv parami)]) (not (or (pair? p) (null? p) (vector? p)))))
          (fail "expected function parameters"))
        (let* ([params (let ([p (list-ref argv parami)]) (list->vector (if (vector? p) (vector->list p) p)))]
               [paramcount (vector-length params)]
               [arity paramcount] [min-arity 0] [vararg #f] [structarg #f] [allow-extra #f]
               [seenamp #f] [seenopt #f] [namedargs #f] [named-keys '()] [named-slot #f]
               [destructed '()])
          (do ([i 0 (+ i 1)]) ((= i paramcount))
            (let ([param (vector-ref params i)])
              (cond
                [namedargs
                 (set! arity (- arity 1))
                 (unless (symbol? param) (fail "only named arguments can follow &named"))
                 (set! named-keys (append named-keys (list (cons ($kw (symbol->string param)) param))))
                 (farslot)]
                [(symbol? param)
                 (let ([s (symbol->string param)])
                   (if (and (> (string-length s) 0) (char=? (string-ref s 0) #\&))
                       (cond
                         [(string=? s "&")
                          (cond [seenamp (fail "& in unexpected location")]
                                [(= i (- paramcount 1)) (set! allow-extra #t) (set! arity (- arity 1))]
                                [(= i (- paramcount 2)) (set! vararg #t) (set! arity (- arity 2))]
                                [else (fail "& in unexpected location")])
                          (set! seenamp #t)]
                         [(string=? s "&opt")
                          (cond [seenopt (fail "only one &opt allowed")]
                                [(= i (- paramcount 1)) (fail "&opt cannot be last item in parameter list")])
                          (set! min-arity i) (set! arity (- arity 1)) (set! seenopt #t)]
                         [(string=? s "&keys")
                          (cond [seenamp (fail "&keys in unexpected location")]
                                [(= i (- paramcount 2)) (set! vararg #t) (set! structarg #t) (set! arity (- arity 2))]
                                [else (fail "&keys in unexpected location")])
                          (set! seenamp #t)]
                         [(string=? s "&named")
                          (when seenamp (fail "&named in unexpected location"))
                          (set! vararg #t) (set! structarg #t) (set! arity (- arity 1))
                          (set! seenamp #t) (set! namedargs #t)
                          (set! named-slot (farslot))]
                         [else (nameslot! param (farslot) 0)])
                       (nameslot! param (farslot) 0)))]
                [else (set! destructed (append destructed (list (farslot))))])))
          (when namedargs
            (let ([tab (apply $make-table (apply append (map (lambda (p) (list (car p) (cdr p))) named-keys)))])
              (destructure! tab named-slot defleaf '())
              (freeslot! named-slot)))
          (let loop ([i 0] [ds destructed])
            (when (< i paramcount)
              (let ([param (vector-ref params i)])
                (if (symbol? param)
                    (loop (+ i 1) ds)
                    (begin (destructure! param (car ds) defleaf '())
                           (freeslot! (car ds))
                           (loop (+ i 1) (cdr ds)))))))
          (let ([max-arity (if (or vararg allow-extra) INT32-MAX arity)]
                [min-arity (if seenopt min-arity arity)])
            (when selfref
              (unless (exists (lambda (p) (eq? (sympair-sym p) head)) (scope-syms cur-scope))
                (let ([s (farslot)])
                  (slot-flags-set! s (fxior SLOT-NAMED JANET-FUNCTION))
                  (emit-s! LDS s #t)
                  (nameslot! head s (fxior DEFFLAG-NO-UNUSED DEFFLAG-NO-SHADOWCHECK)))))
            (let ([body (list-tail argv (+ parami 1))])
              (if (null? body)
                  (emit! RETN)
                  (let loop ([b body])
                    (unless (null? b)
                      (value (make-fopts (if (null? (cdr b)) FOPTS-TAIL FOPTS-DROP) (nil-slot)) (car b))
                      (loop (cdr b))))))
            (let ([def (pop-funcdef! (and hasname (if (jkw? head) (string->symbol (jkw-name head)) head)))])
              ;; a defn's target is the tail of its form after the name (see follow-path)
              (when (and target-fn (or (eq? argv (cdr target-fn)) (and (pair? argv) (eq? (cdr argv) (cdr target-fn)))))
                (set! target-def def))
              (fdef-arity-set! def arity)
              (fdef-min-arity-set! def min-arity)
              (fdef-max-arity-set! def max-arity)
              (when namedargs (fdef-named-count-set! def (length named-keys)))
              (fdef-vararg-set! def vararg)
              (fdef-structarg-set! def structarg)
              (fdef-namedargs-set! def (and namedargs (> (length named-keys) 0)))
              (let ([defindex (add-funcdef! def)])
                (when (> defindex 255) (limit-error "too many closures"))
                (when (> (+ arity (if vararg 1 0)) (fdef-slotcount def))
                  (fdef-slotcount-set! def (+ arity (if vararg 1 0))))
                (optimize! def)
                (let ([ret (gettarget opts)])
                  (emit-su! CLO ret defindex #t)
                  ret))))))))
  (define (special-form name)
    (case name
      [(break) sp-break] [(def) sp-def] [(do) sp-do] [(fn) sp-fn] [(if) sp-if]
      [(quasiquote) sp-quasiquote] [(quote) sp-quote] [(set) sp-varset] [(splice) sp-splice]
      [(unquote) sp-unquote] [(upscope) sp-upscope] [(var) sp-var] [(while) sp-while]
      [else #f]))

  ;; ---- cfuns.c: core functions compiled to instructions ----
  (define (init-fun-tags!)
    (let ([t (make-eq-hashtable)])
      (for-each (lambda (name tag)
                  (let ([b (global-binding (core-sym name))])
                    (when (and (eq? (car b) 'def) (procedure? (cdr b))) (hashtable-set! t (cdr b) tag))))
                '(debug error apply yield resume in put length + - * / band bor bxor blshift brshift brushift
                  bnot > < >= <= = not= propagate get next mod % cmp cancel div)
                (iota-from 1 33))
      (set! fun-tags t)
      t))
  (define (iota-from a n) (if (= n 0) '() (cons a (iota-from (+ a 1) (- n 1)))))
  (define (n-args p) (lambda (slots) (p (length slots))))
  (define (generic-ss opts op s) (let ([t (gettarget opts)]) (emit-ss! op t s #t) t))
  (define (generic-ssi opts op s imm) (let ([t (gettarget opts)]) (emit-ssi! op t s imm #t) t))
  (define (opfunction opts args op default2)
    (let ([t (gettarget opts)])
      (if (= (length args) 1)
          (emit-sss! op t (car args) (cslot default2) #t)
          (emit-sss! op t (car args) (cadr args) #t))
      t))
  (define (slot-imm s)
    (and (flag? (slot-flags s) SLOT-CONSTANT)
         (let ([x (as-int (slot-constant s))]) (and (fixnum? x) (<= -128 x 127) x))))
  (define (opreduce opts args op opim nullary unary)
    (let ([len (length args)])
      (cond
        [(= len 0) (cslot nullary)]
        [(= len 1)
         (let ([t (gettarget opts)])
           (if (= op SUB)
               (emit-ssi! MULIM t (car args) -1 #t)
               (emit-sss! op t (cslot unary) (car args) #t))
           t)]
        [else
         (let ([t (gettarget opts)])
           (let ([imm (and opim (slot-imm (cadr args)))])
             (if imm (emit-ssi! opim t (car args) imm #t) (emit-sss! op t (car args) (cadr args) #t)))
           (for-each (lambda (a)
                       (let ([imm (and opim (slot-imm a))])
                         (if imm (emit-ssi! opim t t imm #t) (emit-sss! op t t a #t))))
                     (cddr args))
           t)])))
  (define (do-get opts args)
    (if (= (length args) 3)
        (let* ([t (gettarget opts)] [is-default (sequal? t (caddr args))]
               [dflt (if is-default (let ([d (farslot)]) (copy! d t) d) (caddr args))])
          (emit-sss! GET t (car args) (cadr args) #t)
          (let ([label (emit-si! JMPNN t 0 #f)])
            (copy! t dflt)
            (when is-default (freeslot! dflt))
            (buf-or! label (sh (- nbuf label) 16))
            t))
        (opreduce opts args GET #f jnil jnil)))
  (define (do-put opts args)
    (let ([imm (slot-imm (cadr args))] [drop (flag? (fopts-flags opts) FOPTS-DROP)])
      (cond
        [(and imm drop) (emit-ssi! PUTI (car args) (caddr args) imm #f) (nil-slot)]
        [imm (let ([t (gettarget opts)]) (copy! t (car args)) (emit-ssi! PUTI t (caddr args) imm #f) t)]
        [drop (emit-sss! PUT (car args) (cadr args) (caddr args) #f) (nil-slot)]
        [else (let ([t (gettarget opts)]) (copy! t (car args)) (emit-sss! PUT t (cadr args) (caddr args) #f) t)])))
  (define (do-apply opts args)
    (let* ([v (list->vector args)] [n (vector-length v)])
      (let loop ([i 1])
        (cond [(< i (- n 3)) (emit-sss! PUSH3 (vector-ref v i) (vector-ref v (+ i 1)) (vector-ref v (+ i 2)) #f) (loop (+ i 3))]
              [(= i (- n 3)) (emit-ss! PUSH2 (vector-ref v i) (vector-ref v (+ i 1)) #f)]
              [(= i (- n 2)) (emit-s! PUSH (vector-ref v i) #f)]))
      (emit-s! PUSHA (vector-ref v (- n 1)) #f)
      (if (flag? (fopts-flags opts) FOPTS-TAIL)
          (begin (emit-s! TCALL (car args) #f)
                 (let ([r (nil-slot)]) (slot-flags-set! r (fxior (slot-flags r) SLOT-RETURNED)) r))
          (let ([t (gettarget opts)]) (emit-ss! CALL t (car args) #t) t))))
  (define (compreduce opts args op opim invert)
    (let ([len (length args)])
      (if (< len 2)
          (cslot (not invert))
          (let ([t (gettarget opts)] [v (list->vector args)])
            (let ([labels
                   (let loop ([i 1] [labels '()])
                     (if (= i len)
                         labels
                         (let ([imm (and opim (slot-imm (vector-ref v i)))])
                           (if imm
                               (emit-ssi! opim t (vector-ref v (- i 1)) imm #t)
                               (emit-sss! op t (vector-ref v (- i 1)) (vector-ref v i) #t))
                           (loop (+ i 1)
                                 (if (= i (- len 1)) labels
                                     (cons (emit-si! (if invert JMPIF JMPNO) t 0 #t) labels))))))])
              (for-each (lambda (l)
                          (when (> (- nbuf l) 32767) (bc-error "16-bit jump overflow"))
                          (buf-or! l (sh (- nbuf l) 16)))
                        labels)
              t)))))
  (define prevent-huge (n-args (lambda (n) (< n 1000))))
  (define optimizers
    (vector
      (cons (n-args (lambda (n) (<= n 1)))
            (lambda (o a) (let ([t (gettarget o)]) (emit-ssu! SIG t (if (= (length a) 1) (car a) (nil-slot)) 2 #t) t)))
      (cons (n-args (lambda (n) (= n 1))) (lambda (o a) (emit-s! ERR (car a) #f) (nil-slot)))
      (cons (n-args (lambda (n) (>= n 2))) do-apply)
      (cons (n-args (lambda (n) (<= n 1))) (lambda (o a) (generic-ssi o SIG (if (null? a) (nil-slot) (car a)) 3)))
      (cons (n-args (lambda (n) (<= 1 n 2))) (lambda (o a) (opfunction o a RES jnil)))
      (cons (n-args (lambda (n) (= n 2))) (lambda (o a) (opreduce o a IN #f jnil jnil)))
      (cons (n-args (lambda (n) (= n 3))) do-put)
      (cons (n-args (lambda (n) (= n 1))) (lambda (o a) (generic-ss o LEN (car a))))
      (cons #f (lambda (o a) (opreduce o a ADD ADDIM 0 0)))
      (cons #f (lambda (o a) (opreduce o a SUB SUBIM 0 0)))
      (cons #f (lambda (o a) (opreduce o a MUL MULIM 1 1)))
      (cons #f (lambda (o a) (opreduce o a DIV DIVIM 1 1)))
      (cons #f (lambda (o a) (opreduce o a BAND #f -1 -1)))
      (cons #f (lambda (o a) (opreduce o a BOR #f 0 0)))
      (cons #f (lambda (o a) (opreduce o a BXOR #f 0 0)))
      (cons #f (lambda (o a) (opreduce o a SL SLIM 1 1)))
      (cons #f (lambda (o a) (opreduce o a SR SRIM 1 1)))
      (cons #f (lambda (o a) (opreduce o a SRU SRUIM 1 1)))
      (cons (n-args (lambda (n) (= n 1))) (lambda (o a) (generic-ss o BNOT (car a))))
      (cons prevent-huge (lambda (o a) (compreduce o a GT GTIM #f)))
      (cons prevent-huge (lambda (o a) (compreduce o a LT LTIM #f)))
      (cons prevent-huge (lambda (o a) (compreduce o a GTE #f #f)))
      (cons prevent-huge (lambda (o a) (compreduce o a LTE #f #f)))
      (cons prevent-huge (lambda (o a) (compreduce o a EQ EQIM #f)))
      (cons prevent-huge (lambda (o a) (compreduce o a NEQ NEQIM #t)))
      (cons (n-args (lambda (n) (= n 2))) (lambda (o a) (opreduce o a PROP #f jnil jnil)))
      (cons (n-args (lambda (n) (<= 2 n 3))) do-get)
      (cons (n-args (lambda (n) (<= 1 n 2))) (lambda (o a) (opfunction o a NEXT jnil)))
      (cons #f (lambda (o a) (opreduce o a MOD #f 0 1)))
      (cons #f (lambda (o a) (opreduce o a REM #f 0 1)))
      (cons (n-args (lambda (n) (= n 2))) (lambda (o a) (opreduce o a CMP #f jnil jnil)))
      (cons (n-args (lambda (n) (= n 2))) (lambda (o a) (opfunction o a CNCL jnil)))
      (cons #f (lambda (o a) (opreduce o a DIVF #f 1 1)))))

  ;; ---- boot.janet macros that janetc lowers as special forms ----
  ;; Janet's own value of a core name, as boot.janet's templates unquote it.
  (define (global-value name)
    (let ([b (global-binding (core-sym name))])
      (if (eq? (car b) 'def) (cdr b) (bc-error "unknown symbol ~a" name))))
  (define (expand-janet-macro name args)
    (define (need n) (when (< (length args) n) (bc-error "macro arity mismatch, expected at least ~a, got ~a" n (length args))))
    (case name
      [(defn defn-)
       (need 1)
       (let* ([fname (car args)] [more (cdr args)]
              [start (let loop ([l more] [i 0]) (cond [(null? l) i] [(or (pair? (car l)) (vector? (car l))) i] [else (loop (cdr l) (+ i 1))]))]
              [mods (let loop ([l more] [i 0] [acc '()] [doc ""])
                      (if (or (null? l) (= i start))
                          (append (reverse acc) (list (string-append "(" (symbol->string fname) ")\n\n" doc)))
                          (if (string? (car l)) (loop (cdr l) (+ i 1) acc (car l)) (loop (cdr l) (+ i 1) (cons (car l) acc) doc))))])
         `(def ,fname ,@(if (eq? name 'defn-) (list ($kw "private")) '()) ,@mods (fn ,fname ,@(list-tail more start))))]
      [(def- var-) (need 1) `(,(if (eq? name 'def-) 'def 'var) ,(car args) ,($kw "private") ,@(cdr args))]
      [(when) (need 1) `(if ,(car args) (do ,@(cdr args)))]
      [(unless) (need 1) `(if ,(car args) ,jnil (do ,@(cdr args)))]
      [(cond)
       (let aux ([cs args])
         (cond [(null? cs) jnil] [(null? (cdr cs)) (car cs)] [else `(if ,(car cs) ,(cadr cs) ,(aux (cddr cs)))]))]
      [(case)
       (need 1)
       (let* ([dispatch (car args)] [atm (idempotent? dispatch)] [sym (if atm dispatch (fresh-symbol))] [eqf (global-value '=)]
              [body (let aux ([cs (cdr args)])
                      (cond [(null? cs) jnil] [(null? (cdr cs)) (car cs)]
                            [else `(if (,eqf ,sym ,(car cs)) ,(cadr cs) ,(aux (cddr cs)))]))])
         (if atm body `(do (def ,sym ,dispatch) ,body)))]
      [(and)
       (if (null? args)
           #t
           (let loop ([i (- (length args) 1)] [ret #t])
             (if (< i 0)
                 ret
                 (let ([v (list-ref args i)])
                   (loop (- i 1)
                         (cond [(= i (- (length args) 1)) v]
                               [(idempotent? v) `(if ,v ,ret ,v)]
                               [else (let ([s (fresh-symbol)]) `(if (def ,s ,v) ,ret ,s))]))))))]
      [(or)
       (if (null? args)
           jnil
           (let loop ([i (- (length args) 1)] [ret (list-ref args (- (length args) 1))])
             (if (= i 0)
                 ret
                 (let ([fi (list-ref args (- i 1))])
                   (loop (- i 1)
                         (if (idempotent? fi)
                             `(if ,fi ,fi ,ret)
                             (let ([s (fresh-symbol)]) `(do (def ,s ,fi) (if ,s ,s ,ret)))))))))]
      [(let)
       (need 1)
       (let ([b (let ([x (car args)]) (if (vector? x) (vector->list x) x))])
         (when (odd? (length b)) (bc-error "expected even number of bindings to let"))
         `(do ,@(let loop ([b b]) (if (null? b) '() (cons `(def ,(car b) ,(cadr b)) (loop (cddr b))))) ,@(cdr args)))]
      [(++) `(set ,(car args) (,(global-value '+) ,(car args) 1))]
      [(--) `(set ,(car args) (,(global-value '-) ,(car args) 1))]
      [(+= -= *= /=)
       `(set ,(car args) (,(global-value (case name [(+=) '+] [(-=) '-] [(*=) '*] [else '/])) ,(car args) ,@(cdr args)))]
      [(repeat)
       (need 1)
       (let ([iter (fresh-symbol)])
         `(do (var ,iter ,(car args)) (while (,(global-value '>) ,iter 0) ,@(cdr args) (set ,iter (,(global-value '-) ,iter 1)))))]
      [(for)
       (need 3)
       (let* ([i (fresh-symbol)] [s (fresh-symbol)])
         `(do (var ,i ,(cadr args)) (def ,s ,(caddr args))
              (while (,(global-value '<) ,i ,s) (def ,(car args) ,i) ,@(cdddr args) (set ,i (,(global-value '+) ,i 1)))))]
      [(each eachk eachp)
       (need 2)
       (let* ([binding (car args)] [inx (cadr args)] [k (fresh-symbol)]
              [ds (if (idempotent? inx) inx (fresh-symbol))]
              [nextf (global-value 'next)] [inf (global-value 'in)])
         `(do ,(if (eq? ds inx) jnil `(def ,ds ,inx))
              (var ,k (,nextf ,ds ,jnil))
              (while (,(global-value 'not=) ,jnil ,k)
                (def ,binding ,(case name
                                 [(each) `(,inf ,ds ,k)]
                                 [(eachk) k]
                                 [else (vector->immutable-vector (vector k `(,inf ,ds ,k)))]))
                ,@(cddr args)
                (set ,k (,nextf ,ds ,k)))))]
      [(-> ->>)
       (need 1)
       (fold-left (lambda (last n)
                    (let-values ([(h t) (cond [(pair? n) (values (car n) (cdr n))]
                                              [(vector? n) (let ([l (vector->list n)]) (if (null? l) (values jnil '()) (values (car l) (cdr l))))]
                                              [else (values n '())])])
                      (let ([parts (if (eq? name '->) (cons* h last t) (append (list h) t (list last)))])
                        (if (vector? n) (vector->immutable-vector (list->vector parts)) parts))))
                  (car args) (cdr args))]
      [(comment) jnil]
      [(import)
       (need 1)
       (cons* (global-value 'import*) ($string (car args))
              (let loop ([l (cdr args)])
                (cond [(null? l) '()]
                      [(not (and (pair? (cdr l)) (jkw? (car l)))) (bc-error "bad arguments of import")]
                      [else (cons* (car l)
                                   (case (string->symbol (jkw-name (car l)))
                                     [(as) ($string (cadr l))]
                                     [(only) (list 'quote (cadr l))]
                                     [else (cadr l)])
                                   (loop (cddr l)))])))]
      [(use) `(do ,@(map (lambda (m) (list (global-value 'import*) ($string m) ($kw "prefix") "")) args))]
      [(as-macro)
       (need 1)
       (let ([f (car args)])
         (unless (procedure? f) (bc-error "as-macro: expected a function"))
         (cond [(core-macro-name f) => (lambda (n) (if (special-macro? n) (expand-janet-macro n (cdr args)) (apply f (cdr args))))]
               [else (apply f (cdr args))]))]
      [(try) (need 2) (expand-try (car args) (cadr args))]
      [(loop) (need 1) (loop1 (cdr args) (car args) 0)]
      [(seq catseq)
       (need 1)
       (let ([acc (fresh-symbol)])
         `(do (def ,acc ,(list->jarray '()))
              (as-macro ,(bc-mac 'loop) ,(car args)
                        (,(global-value (if (eq? name 'seq) 'array/push 'array/concat)) ,acc (do ,@(cdr args))))
              ,acc))]
      [(tabseq)
       (need 2)
       (let ([acc (fresh-symbol)])
         `(do (def ,acc ,($make-table))
              (as-macro ,(bc-mac 'loop) ,(car args) (,(global-value 'put) ,acc ,(cadr args) (do ,@(cddr args))))
              ,acc))]
      [(generate)
       (need 1)
       `(,(global-value 'fiber/new)
         (fn ,($kw "generate") ,(bt) (as-macro ,(bc-mac 'loop) ,(car args) (,(global-value 'yield) (do ,@(cdr args)))))
         ,($kw "yi"))]
      [(coro) `(,(global-value 'fiber/new) (fn ,($kw "coro") ,(bt) ,@args) ,($kw "yi"))]
      [(ev/spawn) `(,(global-value 'ev/go) (fn ,($kw "spawn") ,(bt '&) ,@args))]
      [(ev/do-thread) `(,(global-value 'ev/thread) (fn ,($kw "do-thread") ,(bt '&) ,@args))]
      [(ev/spawn-thread) `(,(global-value 'ev/thread) (fn ,($kw "spawn-thread") ,(bt '&) ,@args) ,jnil ,($kw "n"))]
      [(short-fn) (need 1) (expand-short-fn (car args) (if (pair? (cdr args)) (cadr args) jnil))]
      [(match) (need 1) (expand-match (car args) (cdr args) global-value bc-error)]
      [else (bc-error "~a is not supported by janetc's bytecode compiler" name)]))

  ;; Ports of the remaining boot.janet macros that janetc lowers itself (try, loop, seq,
  ;; generate, coro, ev/spawn..., short-fn, match), so disasm reproduces their bytecode.
  ;; match's port, expand-match, is in (janetc lower).
  ;; A macro function for (as-macro f ...), as boot.janet splices the macro's value.
  (define (bc-mac name) (lambda args (expand-janet-macro name args)))
  (define (jsym . parts)
    (string->symbol (apply string-append (map (lambda (p) (if (symbol? p) (symbol->string p) p)) parts))))
  (define (expand-try body catch)
    (let ([c (indexed->list catch)])
      (unless (and c (pair? c) (indexed->list (car c)))
        (bc-error "the first element of `catch` must be a tuple or array"))
      (let* ([b (indexed->list (car c))]
             [err (if (pair? b) (car b) jnil)]
             [fib (if (and (pair? b) (pair? (cdr b))) (cadr b) jnil)]
             [r (fresh-symbol)] [f (fresh-symbol)])
        `(let ,(bt f `(,(global-value 'fiber/new) (fn ,($kw "try") ,(bt) ,body) ,($kw "ie"))
                   r `(,(global-value 'resume) ,f))
           (if (,(global-value '=) (,(global-value 'fiber/status) ,f) ,($kw "error"))
               (do ,(if (jtruthy err) `(def ,err ,r) jnil)
                   ,(if (jtruthy fib) `(def ,fib ,f) jnil)
                   ,@(cdr c))
               ,r)))))
  (define (for-var-template i start stop step comparison delta body)
    (let* ([s (fresh-symbol)] [st (if (idempotent? step) step (fresh-symbol))]
           [loop-body `(while (,comparison ,i ,s) ,@body (set ,i (,delta ,i ,st)))])
      `(do (var ,i ,start)
           (def ,s ,stop)
           ,@(if (eq? st step) '() `((def ,st ,step)))
           ,(if (and (number? st) (> st 0)) loop-body `(if (,(global-value '>) ,st 0) ,loop-body)))))
  (define (range-template binding object kind rest op comparison)
    (let ([o (indexed->list object)])
      (unless o (bc-error "expected tuple for range, got ~a" ($describe object)))
      (let* ([n (length o)] [a (if (> n 0) (car o) jnil)] [b (if (> n 1) (cadr o) jnil)] [c (if (> n 2) (caddr o) jnil)])
        (let-values ([(start stop step)
                      (case n
                        [(1) (if (eq? kind 'range) (values 0 a 1) (values a 0 1))]
                        [(2) (values a b 1)]
                        [else (values a b c)])])
          (let ([i (fresh-symbol)])
            (for-var-template i start stop step (global-value comparison) (global-value op)
                              (list `(def ,binding ,i) rest)))))))
  (define (loop1 body head i)
    (let* ([h (or (indexed->list head) (bc-error "expected tuple for loop head"))] [n (length h)])
      (define (at k) (if (< k n) (list-ref h k) jnil))
      (if (<= n i)
          `(do ,@body)
          (let ([binding (at i)] [verb (at (+ i 1))])
            (if (jkw? binding)
                (let ([rest (loop1 body head (+ i 2))] [m (jkw-name binding)])
                  (cond
                    [(string=? m "until") `(do (if ,verb (break) ,jnil) ,rest)]
                    [(string=? m "while") `(do (if ,verb ,jnil (break)) ,rest)]
                    [(string=? m "let") `(as-macro ,(bc-mac 'let) ,verb (do ,rest))]
                    [(string=? m "after") `(do ,rest ,verb ,jnil)]
                    [(string=? m "before") `(do ,verb ,rest ,jnil)]
                    [(string=? m "repeat")
                     (let ([iter (fresh-symbol)])
                       `(do (var ,iter ,verb) (while (,(global-value '>) ,iter 0) ,rest (as-macro ,(bc-mac '--) ,iter))))]
                    [(string=? m "when") `(as-macro ,(bc-mac 'when) ,verb ,rest)]
                    [(string=? m "unless") `(as-macro ,(bc-mac 'unless) ,verb ,rest)]
                    [else (bc-error "unexpected loop modifier ~a" m)]))
                (let ([object (at (+ i 2))] [rest (loop1 body head (+ i 3))]
                      [v (if (jkw? verb) (jkw-name verb) "")])
                  (cond
                    [(string=? v "range") (range-template binding object 'range rest '+ '<)]
                    [(string=? v "range-to") (range-template binding object 'range rest '+ '<=)]
                    [(string=? v "down") (range-template binding object 'down rest '- '>)]
                    [(string=? v "down-to") (range-template binding object 'down rest '- '>=)]
                    [(string=? v "keys") (expand-janet-macro 'eachk (list binding object rest))]
                    [(string=? v "pairs") (expand-janet-macro 'eachp (list binding object rest))]
                    [(string=? v "in") (expand-janet-macro 'each (list binding object rest))]
                    [(string=? v "iterate")
                     (let ([it (fresh-symbol)])
                       `(do (var ,it ,jnil) (while (set ,it ,object) (def ,binding ,it) ,rest)))]
                    [else (bc-error "unexpected loop verb ~a" ($describe verb))])))))))
  ;; short-fn renames $-symbols with Janet's own macex (from the prelude), as boot.janet does.
  (define (expand-short-fn arg name)
    (let* ([max-seen -1] [vararg #f] [prefix (symbol->string (fresh-symbol))]
           [on-binding
            (lambda (x)
              (let ([str (symbol->string x)])
                (cond
                  [(not (and (> (string-length str) 0) (char=? (string-ref str 0) #\$))) x]
                  [(string=? str "$") (set! max-seen (max max-seen 0)) (jsym prefix "$0")]
                  [(string=? str "$&") (set! vararg #t) (jsym prefix str)]
                  [else
                   (let ([num ($scan-number (substring str 1 (string-length str)))])
                     (if (number? num)
                         (begin
                           (unless (and (integer? num) (>= num 0)) (bc-error "expected indexed parameter, got ~a" str))
                           (unless (<= num 9999) (bc-error "too many short-fn parameters (~a)" str))
                           (set! max-seen (max max-seen (exact num)))
                           (jsym prefix str))
                         x))])))]
           [expanded (from-runtime-form ((global-value 'macex) (to-runtime-form arg) on-binding))])
      `(fn ,(if (jtruthy name) name ($kw "short-fn"))
           ,(apply bt (append (let loop ([i 0]) (if (> i max-seen) '() (cons (jsym prefix "$" (number->string i)) (loop (+ i 1)))))
                              (if vararg (list '& (jsym prefix "$&")) '())))
           ,expanded)))
  ;; Source forms hold paren tuples as lists and bracket tuples as vectors; Janet code run at
  ;; compile time (macex) sees tuples as vectors, paren ones mutable and bracket ones not.
  (define (map-form f x)
    (cond [(jarray? x) (list->jarray (map f ($->list x)))]
          [(jdict? x) (apply (if (jtable? x) $table $struct) (apply append (map (lambda (e) (list (f (car e)) (f (cdr e)))) (entries x))))]
          [else x]))
  (define (to-runtime-form x)
    (cond [(or (pair? x) (null? x)) (list->vector (map to-runtime-form x))]
          [(vector? x) (vector->immutable-vector (vector-map to-runtime-form x))]
          [else (map-form to-runtime-form x)]))
  (define (from-runtime-form x)
    (cond [(and (vector? x) (not (bracket-form? x)))
           (map from-runtime-form (vector->list x))]
          [(vector? x) (vector->immutable-vector (vector-map from-runtime-form x))]
          [(pair? x) (map from-runtime-form x)]
          [else (map-form from-runtime-form x)]))
  (define (bracket-form? x) (eq? ($tuple/type x) ($kw "brackets")))
  ;; ---- bytecode.c janet_bytecode_optimize (level 0) ----
  (define (opt-code def) (fdef-bytecode def))
  (define (leaders code)
    (let* ([n (vector-length code)] [v (make-vector (+ n 1) #f)])
      (let loop ([pc 0] [did #t])
        (when (< pc n)
          (when did (vector-set! v pc #t))
          (let* ([w (vector-ref code pc)] [op (fxand w #x7f)])
            (cond [(memv op (list RETN RET ERR TCALL)) (loop (+ pc 1) #t)]
                  [(= op JMP) (vector-set! v (+ pc (w-ds w)) #t) (loop (+ pc 1) #t)]
                  [(memv op (list JMPIF JMPNI JMPNO JMPNN)) (vector-set! v (+ pc (w-es w)) #t) (loop (+ pc 1) #t)]
                  [else (loop (+ pc 1) #f)]))))
      v))
  ;; Basic blocks: a vector of #(start end next0 next1).
  (define (basic-blocks code)
    (let* ([n (vector-length code)] [lead (leaders code)]
           [blocks (let loop ([pc 0] [acc '()])
                     (if (>= pc n)
                         (list->vector (reverse acc))
                         (let end ([e (+ pc 1)])
                           (if (or (>= e n) (vector-ref lead e))
                               (loop e (cons (vector pc e -1 -1) acc))
                               (end (+ e 1))))))]
           [nb (vector-length blocks)])
      (define (find-block target)
        (let loop ([j 0]) (cond [(= j nb) (bc-error "did not find next block")]
                                [(= (vector-ref (vector-ref blocks j) 0) target) j]
                                [else (loop (+ j 1))])))
      (do ([i 0 (+ i 1)]) ((= i nb) blocks)
        (let* ([b (vector-ref blocks i)] [lastpc (- (vector-ref b 1) 1)] [w (vector-ref code lastpc)] [op (fxand w #x7f)])
          (cond [(memv op (list ERR RET RETN TCALL)) (void)]
                [(memv op (list JMPIF JMPNI JMPNO JMPNN))
                 (vector-set! b 3 (+ i 1))
                 (vector-set! b 2 (find-block (+ lastpc (w-es w))))]
                [(= op JMP) (vector-set! b 2 (find-block (+ lastpc (w-ds w))))]
                [else (vector-set! b 2 (+ i 1))])))))
  (define (jump-threading! def)
    (let* ([code (opt-code def)] [n (vector-length code)])
      (let recur ()
        (let ([again #f])
          (do ([i 0 (+ i 1)]) ((= i n))
            (let* ([w (vector-ref code i)] [op (fxand w #x7f)])
              (cond
                [(or (= op MOVN) (= op MOVF))
                 (when (= (fxand (fxsrl w 8) #xFF) (fxsrl w 16)) (vector-set! code i NOOP))]
                [(or (= op JMP) (memv op (list JMPIF JMPNO JMPNI JMPNN)))
                 (let* ([branch (not (= op JMP))]
                        [target (+ i (if branch (w-es w) (w-ds w)))])
                   (cond
                     [(= target i) (void)]
                     [(= target (+ i 1)) (vector-set! code i NOOP) (set! again #t)]
                     [else
                      (let* ([target (let skip ([t target]) (if (and (< t n) (= (fxand (vector-ref code t) #x7f) NOOP)) (skip (+ t 1)) t))])
                        (if (and (< target n) (= (fxand (vector-ref code target) #x7f) RETN) (not branch))
                            (begin (vector-set! code i RETN) (set! again #t))
                            (let* ([target (if (and (< target n) (= (fxand (vector-ref code target) #x7f) JMP))
                                               (+ target (w-ds (vector-ref code target)))
                                               target)]
                                   [new (if branch
                                            (u32 (bitwise-ior (bitwise-and w #xFFFF) (sh (- target i) 16)))
                                            (u32 (bitwise-ior (bitwise-and w #xFF) (sh (- target i) 8))))])
                              (unless (= new w) (set! again #t))
                              (vector-set! code i new))))]))]
                [else (void)])))
          (when again (recur))))))
  ;; movopt: (values out ins pin) for an instruction
  (define (use-def w)
    (let ([op (fxand w #x7f)] [a (fxand (fxsrl w 8) #xFF)] [b (fxand (fxsrl w 16) #xFF)] [c (fxsrl w 24)]
          [d (fxsrl w 8)] [e (fxsrl w 16)])
      (cond
        [(memv op (list JMP NOOP RETN)) (values -1 '() #f)]
        [(= op CALL) (values a (list e) #t)]
        [(= op SIG) (values a (list b) #t)]
        [(memv op (list TCHCK JMPIF JMPNO JMPNI JMPNN SETU)) (values -1 (list a) #t)]
        [(memv op (list ERR RET PUSH PUSHA TCALL)) (values -1 (list d) #t)]
        [(memv op (list PUT PUSH3)) (values -1 (list a b c) #t)]
        [(memv op (list MKARR MKBUF MKSTR MKSTU MKTAB MKTUP MKBTP)) (values a '() #t)]
        [(memv op (list LDI LDC LDU CLO)) (values a '() #f)]
        [(= op PUTI) (values -1 (list a b) #t)]
        [(= op PUSH2) (values -1 (list a e) #t)]
        [(memv op (list PROP RES CNCL NEXT)) (values a (list b c) #t)]
        [(memv op (list LDN LDT LDF LDS)) (values d '() #f)]
        [(= op MOVF) (values e (list a) #f)]
        [(memv op (list MOVN LEN BNOT)) (values a (list e) #f)]
        [(memv op (list BAND BOR BXOR ADD SUB MUL DIV DIVF MOD REM SL SR SRU GT LT EQ CMP IN GET GTE LTE NEQ))
         (values a (list b c) #f)]
        [(memv op (list ADDIM SUBIM MULIM DIVIM SLIM SRIM SRUIM GTIM LTIM EQIM NEQIM GETI))
         (values a (list b) #f)]
        [else (values -1 '() #t)])))
  (define (movopt-block! def bb bits mode)
    (let ([code (opt-code def)] [start (vector-ref bb 0)] [end (vector-ref bb 1)]
          [words (+ 1 (bitwise-arithmetic-shift-right (- (fdef-slotcount def) 1) 5))]
          [clo (fdef-closure-bitset def)])
      (if (>= start end)
          bits
          (let loop ([i (- end 1)]
                     [bits (if (= mode 0) (bitwise-xor bits (- (sh 1 (* 32 words)) 1)) 0)])
            (if (< i start)
                bits
                (let-values ([(out ins pin) (use-def (vector-ref code i))])
                  (if (= mode 0)
                      (let ([bits (if (= out -1)
                                      bits
                                      (begin
                                        (when (and (not pin) (bitwise-bit-set? bits out)
                                                   (not (and clo (bitwise-bit-set? clo out))))
                                          (vector-set! code i NOOP))
                                        (bitwise-ior bits (sh 1 out))))])
                        (loop (- i 1) (fold-left (lambda (b s) (bitwise-and b (bitwise-not (sh 1 s)))) bits ins)))
                      (let ([bits (if (= out -1) bits (bitwise-and bits (bitwise-not (sh 1 out))))])
                        (loop (- i 1) (fold-left (lambda (b s) (bitwise-ior b (sh 1 s))) bits ins))))))))))
  (define (movopt-full! def blocks)
    (let* ([nb (vector-length blocks)] [sets (make-vector nb 0)])
      (do ([i 0 (+ i 1)]) ((= i nb)) (vector-set! sets i (movopt-block! def (vector-ref blocks i) 0 1)))
      (let recur ()
        (let ([again #f])
          (do ([i 0 (+ i 1)]) ((= i nb))
            (for-each (lambda (j)
                        (let ([nx (vector-ref (vector-ref blocks i) j)])
                          (unless (= nx -1)
                            (let ([new (bitwise-ior (vector-ref sets i) (vector-ref sets nx))])
                              (unless (= new (vector-ref sets i)) (set! again #t))
                              (vector-set! sets i new)))))
                      '(2 3)))
          (when again (recur))))
      (do ([i 0 (+ i 1)]) ((= i nb)) (movopt-block! def (vector-ref blocks i) (vector-ref sets i) 0))))
  (define (dead-code! def)
    (let* ([code (opt-code def)] [n (vector-length code)] [visited (make-vector n #f)])
      (let stack ([pcs '(0)])
        (unless (null? pcs)
          (let walk ([pc (car pcs)] [rest (cdr pcs)])
            (if (or (>= pc n) (vector-ref visited pc))
                (stack rest)
                (let* ([w (vector-ref code pc)] [op (fxand w #x7f)])
                  (vector-set! visited pc #t)
                  (cond [(memv op (list RETN RET ERR TCALL)) (stack rest)]
                        [(= op JMP) (stack (cons (+ pc (w-ds w)) rest))]
                        [(memv op (list JMPIF JMPNI JMPNO JMPNN)) (walk (+ pc 1) (cons (+ pc (w-es w)) rest))]
                        [else (walk (+ pc 1) rest)]))))))
      (do ([pc 0 (+ pc 1)]) ((= pc n)) (unless (vector-ref visited pc) (vector-set! code pc NOOP)))))
  (define (remove-noops! def)
    (let* ([code (opt-code def)] [n (vector-length code)] [pcmap (make-vector (+ n 1) 0)])
      (let loop ([i 0] [k 0])
        (if (= i n)
            (vector-set! pcmap n k)
            (begin (vector-set! pcmap i k) (loop (+ i 1) (if (= (fxand (vector-ref code i) #x7f) NOOP) k (+ k 1))))))
      (let ([newlen (vector-ref pcmap n)] [sm (fdef-sourcemap def)])
        (let ([out (make-vector newlen)] [smout (and sm (make-vector newlen))])
          (let loop ([i 0] [j 0])
            (when (< i n)
              (let* ([w (vector-ref code i)] [op (fxand w #x7f)])
                (if (= op NOOP)
                    (loop (+ i 1) j)
                    (let ([w (cond [(= op JMP)
                                    (let* ([old (+ i (w-ds w))] [new (vector-ref pcmap old)])
                                      (u32 (+ w (sh (+ (- new old) (- i j)) 8))))]
                                   [(memv op (list JMPIF JMPNI JMPNO JMPNN))
                                    (let* ([old (+ i (w-es w))] [new (vector-ref pcmap old)])
                                      (u32 (+ w (sh (+ (- new old) (- i j)) 16))))]
                                   [else w])])
                      (vector-set! out j w)
                      (when sm (vector-set! smout j (vector-ref sm i)))
                      (loop (+ i 1) (+ j 1)))))))
          ;; rewrite_symbolmap (against the old length, as there)
          (fdef-symbolmap-set! def
            (list->vector
              (filter (lambda (e) e)
                      (map (lambda (e)
                             (if (eq? (vector-ref e 0) 'upvalue)
                                 e
                                 (let* ([b (vector-ref pcmap (vector-ref e 0))]
                                        [d (min n (vector-ref pcmap (min n (vector-ref e 1))))])
                                   (and (< b d) (vector b d (vector-ref e 2) (vector-ref e 3))))))
                           (vector->list (fdef-symbolmap def))))))
          (fdef-bytecode-set! def out)
          (when sm (fdef-sourcemap-set! def smout))))))
  (define (remove-unused-closures! def)
    (let ([n (vector-length (fdef-defs def))] [code (opt-code def)])
      (when (> n 0)
        (let ([used (make-vector n #f)])
          (vector-for-each (lambda (w) (when (= (fxand w #x7f) CLO) (vector-set! used (fxsrl w 16) #t))) code)
          (unless (for-all (lambda (x) x) (vector->list used))
            (let ([remap (make-vector n 0)])
              (let loop ([i 0] [j 0] [keep '()])
                (if (= i n)
                    (fdef-defs-set! def (list->vector (reverse keep)))
                    (begin (vector-set! remap i j)
                           (if (vector-ref used i)
                               (loop (+ i 1) (+ j 1) (cons (vector-ref (fdef-defs def) i) keep))
                               (loop (+ i 1) j keep)))))
              (do ([pc 0 (+ pc 1)]) ((= pc (vector-length code)))
                (let ([w (vector-ref code pc)])
                  (when (= (fxand w #x7f) CLO)
                    (vector-set! code pc (u32 (bitwise-ior (bitwise-and w #xFFFF) (sh (vector-ref remap (fxsrl w 16)) 16)))))))))))))
  (define (remove-unused-constants! def)
    (let ([n (vector-length (fdef-constants def))] [code (opt-code def)])
      (when (> n 0)
        (let ([used (make-vector n #f)])
          (when (fdef-namedargs def)
            (do ([i 0 (+ i 1)]) ((or (= i n) (= i (fdef-named-count def)))) (vector-set! used i #t)))
          (vector-for-each (lambda (w) (when (= (fxand w #x7f) LDC) (vector-set! used (fxsrl w 16) #t))) code)
          (unless (for-all (lambda (x) x) (vector->list used))
            (let ([remap (make-vector n 0)])
              (let loop ([i 0] [j 0] [keep '()])
                (if (= i n)
                    (fdef-constants-set! def (list->vector (reverse keep)))
                    (begin (vector-set! remap i j)
                           (if (vector-ref used i)
                               (loop (+ i 1) (+ j 1) (cons (vector-ref (fdef-constants def) i) keep))
                               (loop (+ i 1) j keep)))))
              (do ([pc 0 (+ pc 1)]) ((= pc (vector-length code)))
                (let ([w (vector-ref code pc)])
                  (when (= (fxand w #x7f) LDC)
                    (vector-set! code pc (u32 (bitwise-ior (bitwise-and w #xFFFF) (sh (vector-ref remap (fxsrl w 16)) 16)))))))))))))
  (define (compact-slots! def)
    (let ([sc (fdef-slotcount def)])
      (unless (> sc 256)
        (let* ([remap (make-vector (* 2 sc) -1)] [invert (make-vector (* 2 sc) -1)]
               [code (opt-code def)] [arity (fdef-arity def)] [next arity] [greatest 0]
               [clo (fdef-closure-bitset def)])
          (define (new-slot s)
            (when (= (vector-ref remap s) -1)
              (let loop () (unless (= (vector-ref invert next) -1) (set! next (+ next 1)) (loop)))
              (vector-set! remap s next) (vector-set! invert next s) (set! next (+ next 1)))
            (vector-ref remap s))
          (when clo
            (do ([i 0 (+ i 1)]) ((= i sc))
              (when (bitwise-bit-set? clo i) (vector-set! remap i i) (vector-set! invert i i) (set! greatest i))))
          (do ([i 0 (+ i 1)]) ((or (= i arity) (= i sc)))
            (vector-set! remap i i) (vector-set! invert i i) (when (> i greatest) (set! greatest i)))
          (when (or (fdef-vararg def) (fdef-namedargs def) (fdef-structarg def))
            (vector-set! remap arity arity) (vector-set! invert arity arity) (set! next (+ next 1)))
          (do ([pc 0 (+ pc 1)]) ((= pc (vector-length code)))
            (let ([w (vector-ref code pc)])
              (vector-set! code pc
                (u32
                  (case (itype w)
                    [(0 L) w]
                    [(S) (bitwise-ior (bitwise-and w #xFF) (sh (new-slot (bitwise-and (fxsrl w 8) #xFFFFFF)) 8))]
                    [(SES SI SU ST SL SD SC) (bitwise-ior (bitwise-and w #xFFFF00FF) (sh (bitwise-and (new-slot (fxand (fxsrl w 8) #xFF)) #xFF) 8))]
                    [(SS) (let* ([a (new-slot (fxand (fxsrl w 8) #xFF))] [b (new-slot (fxand (fxsrl w 16) #xFFFF))])
                            (bitwise-ior (bitwise-and w #xFF) (sh (bitwise-and a #xFF) 8) (sh b 16)))]
                    [(SSI SSU) (let* ([a (new-slot (fxand (fxsrl w 8) #xFF))] [b (new-slot (fxand (fxsrl w 16) #xFF))])
                                 (bitwise-ior (bitwise-and w #xFF0000FF) (sh (bitwise-and a #xFF) 8) (sh (bitwise-and b #xFF) 16)))]
                    [(SSS) (let* ([a (new-slot (fxand (fxsrl w 8) #xFF))] [b (new-slot (fxand (fxsrl w 16) #xFF))] [c (new-slot (fxsrl w 24))])
                             (bitwise-ior (bitwise-and w #xFF) (sh (bitwise-and a #xFF) 8) (sh (bitwise-and b #xFF) 16) (sh c 24)))]
                    [else w])))))
          ;; Fix symbol mappings (upvalue entries are skipped in place, as there).
          (let* ([sm (vector-copy (fdef-symbolmap def))] [n (vector-length sm)])
            (let loop ([i 0] [out 0])
              (if (= i n)
                  (fdef-symbolmap-set! def (vector-head sm out))
                  (let ([e (vector-ref sm i)])
                    (cond [(eq? (vector-ref e 0) 'upvalue) (loop (+ i 1) (+ out 1))]
                          [(not (= (vector-ref remap (vector-ref e 2)) -1))
                           (vector-set! sm out (vector (vector-ref e 0) (vector-ref e 1) (vector-ref remap (vector-ref e 2)) (vector-ref e 3)))
                           (loop (+ i 1) (+ out 1))]
                          [else (loop (+ i 1) out)])))))
          (fdef-slotcount-set! def (max next (+ greatest 1)))))))
  (define (vector-head v n) (let ([r (make-vector n)]) (do ([i 0 (+ i 1)]) ((= i n) r) (vector-set! r i (vector-ref v i)))))
  (define (optimize! def)
    (let loop ()
      (let ([before (vector-length (opt-code def))])
        (when (> before 0)
          (jump-threading! def)
          (movopt-full! def (basic-blocks (opt-code def)))
          (dead-code! def)
          (remove-noops! def))
        (when (< (vector-length (opt-code def)) before) (loop))))
    (remove-unused-constants! def)
    (remove-unused-closures! def)
    (compact-slots! def))

  ;; ---- entry point ----
  (define (->bcdef d)
    (make-bcdef (or (fdef-name d) jnil) (fdef-source d) (fdef-arity d) (fdef-min-arity d) (fdef-max-arity d)
                (fdef-vararg d) (fdef-structarg d) (and (fdef-namedargs d) (fdef-named-count d))
                (fdef-slotcount d) (fdef-bytecode d) (fdef-constants d)
                (vector-map ->bcdef (fdef-defs d)) (fdef-envs d) (fdef-sourcemap d)
                (and (fdef-symbols? d) (fdef-symbolmap d))
                (let ([b (fdef-closure-bitset d)])
                  (and b (let ([n (+ 1 (bitwise-arithmetic-shift-right (- (max 1 (fdef-slotcount d)) 1) 5))])
                           (let ([v (make-vector n 0)])
                             (do ([i 0 (+ i 1)]) ((= i n) v)
                               (vector-set! v i (bitwise-bit-field b (* 32 i) (* 32 (+ i 1)))))))))
                #f (fdef-upnames d)))
  ;; The funcdef of `target` with, for marshal, the frame size of the function each of its
  ;; environments belongs to (Janet sizes a closure's funcenv by that function's slotcount).
  (define (->bcdef/envsizes root target)
    (let ([chain (let find ([d root])
                   (if (eq? d target)
                       (list d)
                       (let loop ([i 0])
                         (and (< i (vector-length (fdef-defs d)))
                              (let ([c (find (vector-ref (fdef-defs d) i))])
                                (if c (cons d c) (loop (+ i 1))))))))]
          [b (->bcdef target)])
      (when chain
        (let ([up (reverse chain)])   ; target first, then its enclosing functions
          (bcdef-envsizes-set! b
            (vector-map (lambda (k)
                          (let resolve ([ds up] [k k])
                            (cond [(or (null? (cdr ds)) (>= k (vector-length (fdef-envs (car ds))))) 0]
                                  [else (let ([e (vector-ref (fdef-envs (car ds)) k)])
                                          (if (< e 0) (fdef-slotcount (cadr ds)) (resolve (cdr ds) e)))])))
                        (list->vector (iota (vector-length (fdef-envs target))))))))
      b))
  ;; Compiles the function form `form` (a (fn ...) form) as janet_compile would compile it at
  ;; the top level of `source`, and returns the funcdef of the function, or #f.
  ;; globals: the bindings it refers to (lower.sls, source-globals). For a nested function, path
  ;; leads from `form` (the enclosing top-level function) to its (fn ...) form, whose funcdef
  ;; sp-fn keeps in target-def.
  (define target-fn #f)
  (define target-def #f)
  (define (follow-path form path)
    (fold-left (lambda (x i)
                 (cond [(and (pair? i) (pair? x) (< (cadr i) (length x))) (list-tail x (cadr i))]
                       [(pair? i) (bc-error "nested function form not found")]
                       [(and (pair? x) (< i (length x))) (list-ref x i)]
                       [(and (vector? x) (< i (vector-length x))) (vector-ref x i)]
                       [(or (jarray? x) (jstruct? x) (jtable? x)) (vector-ref (form-children x) i)]
                       [else (bc-error "nested function form not found")]))
               form path))
  (define (janetc-compile-function form source globals . path)
    (guard (c [#t (when (getenv "JANETC_BYTECODE_TRACE")
                    (display-condition c (current-error-port)) (newline (current-error-port)))
                  #f])
      (let* ([nested (pair? path)] [path (and nested (car path))])
        (fluid-let ([cur-scope #f] [buf (make-vector 64 0)] [mapbuf (make-vector 64 #f)] [nbuf 0]
                    [cur-env (cond [(pair? source) (car source)] ; recorded by runtime eval: its environment and source
                                   [else (let ([e ($curenv)]) (if (jtable? e) e $root-env))])]
                    [cur-globals globals]
                    [cur-source (let ([s (if (pair? source) (cdr source) source)]) (if (string? s) s jnil))] [cur-line -1] [cur-col -1]
                    [guard-depth 1024] [expander #f]
                    [target-fn (and nested (follow-path form path))] [target-def #f])
          (when (and nested (not (pair? target-fn))) (bc-error "nested function form not found"))
          (push-scope! (fxior SCOPE-FUNCTION SCOPE-TOP) "root")
          (value (make-fopts (fxior FOPTS-TAIL SLOTTYPE-ANY) (nil-slot)) form)
          (if nested
              (and target-def
                   (let ([defs (scope-defs cur-scope)])
                     (if (pair? defs) (->bcdef/envsizes (car (last-pair defs)) target-def) (->bcdef target-def))))
              (let ([defs (scope-defs cur-scope)])
                (and (pair? defs) (->bcdef (car (last-pair defs))))))))))

  ;; The function of a form (janet_compile), run as bytecode, for code whose instructions the
  ;; debugger is to see. (janetc lower) has found it to compile; #f for a form this compiler
  ;; cannot take. expand: as for dropped-operations.
  (define (compile-thunk form expand env source)
    (guard (c [#t (when (getenv "JANETC_BYTECODE_TRACE")
                    (display-condition c (current-error-port)) (newline (current-error-port)))
                  #f])
      (fluid-let ([cur-scope #f] [buf (make-vector 64 0)] [mapbuf (make-vector 64 #f)] [nbuf 0]
                  [cur-env env] [cur-globals #f] [finding #f] [target-fn #f] [target-def #f] [expander expand]
                  [cur-source (if (string? source) source jnil)] [cur-line -1] [cur-col -1] [guard-depth 1024])
        (push-scope! (fxior SCOPE-FUNCTION SCOPE-TOP) "root")
        (value (make-fopts (fxior FOPTS-TAIL SLOTTYPE-ANY) (nil-slot)) form)
        (let ([def (pop-funcdef! 'thunk)])
          (fdef-max-arity-set! def INT32-MAX)
          (optimize! def)
          (bc-make-function (->bcdef def) '#())))))

  ;; ---- operations Janet drops ----
  ;; Its optimizer (movopt-full!) removes an instruction whose result nothing reads, even one
  ;; that would have raised an error or called an operator method; which registers are read
  ;; again is known only from the bytecode. dropped-operations: the call forms in the top-level
  ;; form whose instructions are all removed, and the lookups of its binding patterns that are, as
  ;; #(pattern key), for native code to leave out too.
  ;; expand: a form -> (values kind y): macro, expanded to y; special, janetc's own macro named
  ;; y; or #f. global: what janetc-global gives for a name, or kind unknown for a constant whose
  ;; value is not known at compile time.
  (define-record-type (analysis make-analysis analysis?)
    (fields expand global origins      ; origins: an operation's form -> the macro form it is from
            lookups                    ; a binding pattern -> its lookups: ((key . #(pattern key)) ...)
            (mutable ops)              ; (form or lookup . the source map entry of its instruction, or #f)
            (mutable tops))            ; the names the form has defined at top level
    (nongenerative))
  (define finding #f)
  ;; The expander (as analysis's) while a form that is to run as bytecode is compiled.
  (define expander #f)
  (define (define-top! sym b) (analysis-tops-set! finding (cons (cons sym b) (analysis-tops finding))))
  (define (unknown-constant . args) (void))
  (define (check-known! s)
    (when (and finding (flag? (slot-flags s) SLOT-CONSTANT) (eq? (slot-constant s) unknown-constant))
      (bc-error "a test of an unknown constant")))
  (define (lookup-of pattern key)
    (let ([known (hashtable-ref (analysis-lookups finding) pattern '())])
      (cond [(assv key known) => cdr]
            [else (let ([l (vector pattern key)])
                    (hashtable-set! (analysis-lookups finding) pattern (cons (cons key l) known))
                    l)])))
  ;; The instructions from start on are those of the operation form.
  (define (note-operation! form start)
    (let ([form (hashtable-ref (analysis-origins finding) form form)])
      (do ([i start (+ i 1)]) ((>= i nbuf))
        (when (memv (fxand (vector-ref buf i) #x7f) droppable)
          (analysis-ops-set! finding (cons (cons form (vector-ref mapbuf i)) (analysis-ops finding)))))))
  (define droppable
    (list ADDIM ADD SUBIM SUB MULIM MUL DIVIM DIV DIVF MOD REM BAND BOR BXOR BNOT SL SLIM SR SRIM SRU SRUIM
          GT GTIM LT LTIM EQ EQIM CMP GTE LTE NEQ NEQIM IN GET GETI LEN))
  ;; The operations of form that are dropped, or #(message line column) for a form Janet's
  ;; compiler refuses at a limit of its bytecode.
  (define (dropped-operations form expand global)
    (guard (c [(vector? c) c]
              [#t (when (getenv "JANETC_BYTECODE_TRACE")
                    (display-condition c (current-error-port)) (newline (current-error-port)))
                  '()])
      (fluid-let ([cur-scope #f] [buf (make-vector 64 0)] [mapbuf (make-vector 64 #f)] [nbuf 0]
                  [cur-source ""] [cur-line -1] [cur-col -1] [guard-depth 1024] [target-fn #f]
                  [expander #f] [finding (make-analysis expand global (make-eq-hashtable) (make-eq-hashtable) '() '())])
        (push-scope! (fxior SCOPE-FUNCTION SCOPE-TOP) "root")
        (value (make-fopts (fxior FOPTS-TAIL SLOTTYPE-ANY) (nil-slot)) form)
        (let ([ops (analysis-ops finding)] [kept (make-eq-hashtable)] [live (make-eq-hashtable)])
          (unless (null? ops)
            (let ([root (pop-funcdef! #f)])
              (optimize! root)
              (let scan ([d root])
                (vector-for-each (lambda (m) (hashtable-set! kept m #t)) (fdef-sourcemap d))
                (vector-for-each scan (fdef-defs d))))
            (for-each (lambda (o) (when (or (not (cdr o)) (hashtable-ref kept (cdr o) #f)) (hashtable-set! live (car o) #t))) ops))
          (filter (lambda (f) (not (hashtable-ref live f #f))) (map car ops))))))
)
