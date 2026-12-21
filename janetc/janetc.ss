;; janetc: ahead-of-time Janet -> Chez Scheme -> native code.
;;
;;   scheme --script janetc.ss run      <in.janet>             compile natively, then run
;;   scheme --script janetc.ss build    <in.janet> [-o DIR] [--exe]
;;
;; Every output links janet's reader and lowering, so eval, eval-string, compile, curenv,
;; dofile and make-env work at run time.
;;   scheme --script janetc.ss --emit-ss <in.janet>            print the generated Scheme program
;;
;; build writes into DIR (default ./<stem>.build):
;;   <stem>.ss        the generated R6RS top-level program
;;   <stem>.so        whole-program native object (runtime library folded in), run with
;;                    `scheme --program <stem>.so`
;;   <stem>.boot      with --exe: petite.boot and the program (<stem>-exe.ss, which
;;                    registers itself as scheme-start) as one boot file
;;   <stem>           with --exe: standalone executable embedding that boot file
(import (chezscheme))

(define here
  (let ([script (car (command-line))])
    (let loop ([i (- (string-length script) 1)])
      (cond [(< i 0) "."]
            [(char=? (string-ref script i) #\/) (substring script 0 i)]
            [else (loop (- i 1))]))))
(define lib-dir (string-append here "/lib"))

(define (scheme-version-number-string)
  (let* ([v (scheme-version)] [sp (let loop ([i (- (string-length v) 1)])
                                   (if (char=? (string-ref v i) #\space) i (loop (- i 1))))])
    (substring v (+ sp 1) (string-length v))))

(define (mkdir-p dir)
  (unless (or (string=? dir "") (file-exists? dir))
    (mkdir-p (path-parent dir))
    (unless (file-exists? dir) (mkdir dir))))

;; The linked libraries are compiled once (optimize-level 2, keeping Chez's safety checks in
;; the runtime) into a cache directory, and every program links them: its object is the
;; libraries' objects followed by its own (compile-native). The objects live in a directory named
;; by a fingerprint of what they are built from (the Chez version, the machine, the layout tag
;; and the bytes of every linked library source), janetc/.cache/<ver>-<machine>-o2/<fingerprint>
;; or $JANETC_CACHE/..., so a link can only ever use objects built from the sources as they are
;; now: an edit rebuilds whatever the files' modification times say (git checkout can restore
;; older ones), and a cache shared between Chez versions or machines keeps them apart. The set
;; is compiled in a private directory that is renamed into place only once complete, so an
;; interrupted build leaves no partial set, and two builds at once never mix their objects (Chez
;; library objects from separate compilations do not link with each other). runtime-cache is #f when the cache cannot be written; builds
;; then compile the libraries under their obj directory the same way.
(define runtime-src (string-append lib-dir "/janet/runtime.sls"))
;; The libraries every program links, in dependency order: the runtime, and janetc's own
;; reader and lowering for runtime eval, and Janet's bytecode compiler, which only programs
;; that use disasm import, and the native-module bridge, which only programs that import a
;; native module do (see generate).
(define linked-libs '("janet/runtime" "janetc/reader" "janetc/lower" "janetc/bytecode" "janet/cmod"))
(define (runtime-compile-params thunk)
  (parameterize ([optimize-level 2]
                 [debug-level 0]
                 [generate-inspector-information #f]
                 [generate-procedure-source-information #f]
                 [compile-imported-libraries #f]
                 [library-directories (list (cons lib-dir lib-dir))]
                 [compile-file-message #f])
    (thunk)))
;; A 32-bit FNV-1a and a 48-bit multiplicative hash (fixnum arithmetic only) of the layout and of every
;; linked source's length and bytes: about 4 ms for the 0.9 MB of sources, at build time only.
(define (linked-libs-fingerprint)
  (let ([h1 #x811c9dc5] [h2 #x84222325cb])
    (define (feed! b)
      (set! h1 (fxlogand (fx* (fxlogxor h1 b) 16777619) #xffffffff))
      (set! h2 (fxlogand (fx+ (fx* h2 4093) b 1) #xffffffffffff)))
    (define (feed-bv! bv)
      (let ([n (bytevector-length bv)])
        (do ([i 0 (fx+ i 1)]) ((fx= i n)) (feed! (bytevector-u8-ref bv i)))))
    (feed-bv! (string->utf8 (format "o2 ~a ~a" (scheme-version-number-string) (machine-type))))
    (for-each (lambda (l)
                (let ([bv (call-with-port (open-file-input-port (string-append lib-dir "/" l ".sls"))
                            get-bytevector-all)])
                  (let ([bv (if (eof-object? bv) (bytevector) bv)])
                    (feed-bv! (string->utf8 (format "~a ~a\n" l (bytevector-length bv))))
                    (feed-bv! bv))))
              linked-libs)
    (format "~8,'0x~12,'0x" h1 h2)))
(define (remove-tree p)
  (if (file-directory? p)
      (begin (for-each (lambda (f) (remove-tree (string-append p "/" f))) (directory-list p))
             (delete-directory p))
      (delete-file p)))
;; Returns base/<fingerprint>, compiling the linked libraries into it (as <lib>.so) unless a
;; complete set is already there.
(define (compile-linked-libs! base)
  (let ([dir (string-append base "/" (linked-libs-fingerprint))])
    (unless (file-exists? dir)
      (mkdir-p base)
      (let ([tmp (format "~a/tmp-~a-~a" base (time-second (current-time)) (time-nanosecond (current-time)))])
        (mkdir tmp)
        (guard (e [#t (guard (e2 [#t #f]) (remove-tree tmp)) (raise e)])
          (for-each
            (lambda (l)
              (mkdir-p (path-parent (string-append tmp "/" l)))
              (runtime-compile-params
                (lambda ()
                  (parameterize ([library-directories (list (cons lib-dir tmp))])
                    ;; Read without source annotations, which would only add to every program's
                    ;; object (a program keeps inspector information for its own code only).
                    (let ([form (call-with-input-file (string-append lib-dir "/" l ".sls") read)]
                          [op (open-file-output-port (string-append tmp "/" l ".so") (file-options no-fail))])
                      (compile-to-port (list form) op)
                      (close-port op))))))
            linked-libs))
        ;; rename fails when a concurrent build put its complete set there first. This process
        ;; has already loaded its own compilation of the libraries, which the other set does
        ;; not link with, so it keeps using its own set, under a name later builds ignore.
        (guard (e [#t (unless (file-exists? dir) (remove-tree tmp) (raise e))
                      (let ([own (string-append dir (substring tmp (+ (string-length base) 4) (string-length tmp)))])
                        (rename-file tmp own)
                        (set! dir own))])
          (rename-file tmp dir))))
    dir))
(define runtime-cache
  (guard (e [#t #f])
    (let ([root (or (getenv "JANETC_CACHE") (string-append here "/.cache"))])
      ;; The layout tag names how the objects are built (optimize level, no WPO), so a
      ;; janetc that changes it never links objects an older one left in the cache.
      (compile-linked-libs! (format "~a/~a-~a-o2" root (scheme-version-number-string) (machine-type))))))
(library-directories (list (cons lib-dir (or runtime-cache lib-dir))))
(import (janetc reader) (janetc lower))

(define (usage)
  (display "usage: scheme --script janetc.ss (run|build|--emit-ss) <input.janet> [-o DIR] [--exe]\n"
           (current-error-port))
  (exit 2))

(define (path-stem path)
  (let* ([base (path-last path)] [root (path-root base)]) root))

(define (slurp-text path)
  (let ([b (call-with-port (open-file-input-port path) get-bytevector-all)])
    (if (eof-object? b) "" (list->string (map integer->char (bytevector->u8-list b))))))

;; The C shim native modules link against (lib/cmod/janetc-cmod.c, which implements part of
;; Janet's C API), built with cc into the cache when a program first imports a native module and
;; rebuilt when its source is newer. Programs load it from this absolute path at run time
;; (or from $JANETC_CMOD_SHIM).
(define (build-cmod-shim!)
  (let* ([src-dir (string-append lib-dir "/cmod")]
         [src (string-append src-dir "/janetc-cmod.c")]
         [dir (string-append (or runtime-cache (error 'janetc "native modules need a writable JANETC_CACHE")) "/cmod")]
         [so (string-append dir "/janetc-cmod." (if (machine-os? "nt") "dll" "so"))])
    (unless (and (file-exists? so)
                 (for-all (lambda (f) (time<=? (file-modification-time (string-append src-dir "/" f)) (file-modification-time so)))
                          '("janetc-cmod.c" "janet.h" "janetconf.h")))
      (mkdir-p dir)
      (let ([tmp (format "~a-~a" so (time-nanosecond (current-time)))])
        (run-cmd "~a -O2 -fPIC -shared -I~a -o ~a ~a~a"
                 (or (getenv "CC") "cc") (shell-quote src-dir) (shell-quote tmp) (shell-quote src)
                 (if (or (machine-os? "osx") (machine-os? "nt")) "" " -ldl"))
        (rename-file tmp so)))
    so))

;; Runtime eval is always available: the lowering library and the prelude source are linked
;; into every output.
(define (generate input . janet-exe)
  (let* ([prelude-file (string-append lib-dir "/janet/prelude.janet")]
         [body (lower-program (read-janet-file input) (path-parent input)
                              (read-janet-file prelude-file) input)]
         ;; disasm of a native function compiles its recorded source form to bytecode, so a
         ;; program that keeps such records (jfn-source!) links Janet's compiler.
         [bytecode? (let scan ([e body])
                      (cond [(memq e '(jfn-source! $marshal)) #t]
                            [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
                            [else #f]))]
         ;; Only a program that imports a native (C) module links (janet cmod) and its C shim.
         [cmod? (let scan ([e body])
                  (cond [(eq? e 'jcmod-install!) #t]
                        [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
                        [else #f]))]
         ;; Only a program that sets a var of a module required at run time imports the setter.
         [mset? (let scan ([e body])
                  (cond [(eq? e 'jmodule-set!) #t]
                        [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
                        [else #f]))])
    `((import (chezscheme) (janet runtime) (only (janetc lower) set-eval-prelude! jmacro-value jmodule-ref ,@(if mset? '(jmodule-set!) '()) ,@(map (lambda (n) (string->symbol (string-append "$" (symbol->string n)))) eval-names))
              ,@(if bytecode? '((only (janetc bytecode) janetc-bytecode-install!)) '())
              ,@(if cmod? '((only (janet cmod) jcmod-install!)) '()))
      (begin (set-eval-prelude! ,(slurp-text prelude-file))
             ,@(if bytecode? '((janetc-bytecode-install!)) '())
             ,@(if cmod? `((jcmod-install! ,(build-cmod-shim!))) '())
             ,@(if (and (pair? janet-exe) (car janet-exe)) `((set-janet-executable! ,(car janet-exe))) '())
             ,body))))

(define (write-program forms out)
  (call-with-output-file out
    (lambda (p)
      (display ";; Generated by janetc. Do not edit.\n" p)
      (let-values ([(annotated stripped) (annotate-sites forms)])
        (for-each (lambda (f) (pretty-print f p)) stripped)))
    'replace))

;; Call sites and lambdas the lowering marks (%ann i e) for uncaught-error stack traces
;; (lower-program) become Chez annotations whose source position is i, an index into the
;; program's site table; with inspector information, each return point keeps its call's.
;; Returns the annotated forms and the plain ones.
(define sites-sfd (make-source-file-descriptor "janetc-sites" (open-bytevector-input-port (bytevector))))
(define (annotate-sites x)
  (cond [(and (pair? x) (eq? (car x) '%ann) (pair? (cdr x)) (fixnum? (cadr x)) (pair? (cddr x)) (null? (cdddr x)))
         (let-values ([(a s) (annotate-sites (caddr x))])
           (values (make-annotation a (make-source-object sites-sfd (cadr x) (+ (cadr x) 1)) s) s))]
        [(and (pair? x) (eq? (car x) 'quote)) (values x x)]
        [(pair? x)
         (let-values ([(a1 s1) (annotate-sites (car x))] [(a2 s2) (annotate-sites (cdr x))])
           (values (if (and (eq? a1 (car x)) (eq? a2 (cdr x))) x (cons a1 a2))
                   (if (and (eq? s1 (car x)) (eq? s2 (cdr x))) x (cons s1 s2))))]
        [else (values x x)]))

(define (run-cmd fmt . args)
  (let ([cmd (apply format fmt args)])
    (unless (zero? (system cmd)) (error 'janetc "command failed" cmd))))

;; Compile the program (its forms, annotated as annotate-sites does) against the linked
;; libraries, and write so-file as the objects of the libraries it imports, in dependency order,
;; then the program's, and returns those objects' files. Inspector information keeps the program's call sites for stack traces;
;; it adds to the object, not to the code, and the libraries' objects carry none.
(define (compile-native forms so-file)
  (let* ([obj-dir (string-append (path-parent so-file) "/obj")]
         [part (string-append obj-dir "/" (path-last (path-root so-file)) ".program.so")])
    (unless (file-exists? obj-dir) (mkdir obj-dir))
    (let* (;; Without a writable cache, compile the linked libraries here.
           [libs-dir (or runtime-cache (compile-linked-libs! (string-append obj-dir "/libs")))])
      (parameterize ([optimize-level 3]
                     [debug-level 0]
                     [generate-inspector-information #t]
                     [generate-procedure-source-information #f]
                     [compile-imported-libraries #f]
                     [library-directories (list (cons lib-dir libs-dir))]
                     [compile-file-message #f])
        (let-values ([(annotated stripped) (annotate-sites forms)])
          (let ([op (open-file-output-port part (file-options no-fail))])
            (compile-to-port (list `(top-level-program ,@annotated)) op)
            (close-port op))))
      (let* ([imported (let ([imports (cdar forms)])
                         (map (lambda (spec)
                                (let ([spec (if (and (pair? spec) (eq? (car spec) 'only)) (cadr spec) spec)])
                                  (format "~a/~a" (car spec) (cadr spec))))
                              (filter (lambda (spec) (and (pair? spec) (not (equal? spec '(chezscheme))))) imports)))]
             ;; lower needs the runtime and the reader; bytecode and cmod need lower.
             [needed (filter (lambda (l) (or (member l imported) (member l '("janet/runtime" "janetc/reader" "janetc/lower"))))
                             linked-libs)]
             [parts (append (map (lambda (l) (string-append libs-dir "/" l ".so")) needed) (list part))]
             [out (open-file-output-port so-file (file-options no-fail))])
        (for-each (lambda (f) (put-bytevector out (call-with-port (open-file-input-port f) get-bytevector-all)))
                  parts)
        (close-port out)
        parts))))

(define (chez-lib-dir)
  (let ([candidates
         (append (let ([env (getenv "CHEZ_LIB_DIR")]) (if env (list env) '()))
                 (map (lambda (root) (format "~a/csv~a/~a" root (scheme-version-number-string) (machine-type)))
                      '("/usr/lib" "/usr/local/lib" "/opt/homebrew/lib")))])
    (or (find (lambda (d) (file-exists? (string-append d "/scheme.h"))) candidates)
        (error 'janetc "cannot find scheme.h and the kernel library; set CHEZ_LIB_DIR" candidates))))

;; Chez 9.5 installs the runtime kernel as kernel.o, Chez 10 as libkernel.a.
(define (kernel-file chez)
  (let ([lib (string-append chez "/libkernel.a")] [obj (string-append chez "/kernel.o")])
    (cond [(file-exists? lib) lib] [(file-exists? obj) obj]
          [else (error 'janetc "no libkernel.a or kernel.o in Chez library directory" chez)])))

;; The kernel's own dependencies. zlib and LZ4 are linked from the system (Homebrew on macOS).
(define (machine-os? suffix)
  (let ([mt (symbol->string (machine-type))] [n (string-length suffix)])
    (and (>= (string-length mt) n) (string=? (substring mt (- (string-length mt) n) (string-length mt)) suffix))))
;; On Windows, Chez's own static libz.a and liblz4.a are expected beside libkernel.a.
(define (default-ldlibs chez)
  (cond [(machine-os? "osx") "-L/opt/homebrew/lib -L/usr/local/lib -llz4 -lz -liconv -lncurses"]
        [(machine-os? "nt") (format "-L~a -lz -llz4 -lshell32 -luser32 -lole32 -lrpcrt4 -luuid -lws2_32" (shell-quote chez))]
        [else "-lm -ldl -lpthread -luuid -lz -llz4 -ltinfo"]))
;; Quotes a path for the shell that system runs: cmd.exe on Windows, sh elsewhere.
(define (shell-quote p)
  (if (machine-os? "nt") (string-append "\"" p "\"") (string-append "'" p "'")))

;; Chez 9.5: petite.boot without its compile-time library information (syntax and export
;; data of the system libraries). Only Chez's expander needs it, so only programs that can reach
;; runtime eval (reaches-eval?) keep the full petite.boot. Decoding 167 KB less (1.83 MB -> 1.66 MB) cuts a hello program's start by
;; about 7% of its instructions and 3-6 ms of CPU. Kept beside the cached runtime objects.
(define (stripped-petite-boot chez so-file)
  (let ([src (string-append chez "/petite.boot")]
        [dst (string-append (or runtime-cache (string-append (path-parent so-file) "/obj"))
                            "/petite-stripped.boot")])
    (unless (and (file-exists? dst)
                 (time>=? (file-modification-time dst) (file-modification-time src)))
      ;; Written under a unique name and renamed, so parallel builds never read a partial file.
      (let ([tmp (format "~a.~a.tmp" dst (random 1000000000))])
        (strip-fasl-file src tmp (fasl-strip-options compile-time-information))
        (rename-file tmp dst)))
    dst))

;; Chez 10.3's vfasl writer copies a closure's code before it records the closure as copied
;; (s/vfasl.ss, do-copy), so a static closure (no free variables) whose code reaches the
;; closure again, directly or through other objects (a procedure that returns itself, passes
;; itself to map, or a cycle of such procedures), is copied twice, and the copies are not eq?.
;; vfasl-hazard? reads the objects of a fasl file without running them and reports whether one
;; holds a closure on a cycle of references, which every duplicated closure is; it may also
;; report closures that the writer happens to copy correctly.
(define (vfasl-hazard? file)
  (let ([get-reloc (foreign-procedure "(cs)s_get_reloc" (scheme-object boolean) scheme-object)]
        [code? (eval '($primitive $code?))]
        [closure-code (eval '($primitive $closure-code))]
        [closure-ref (eval '($primitive $closure-ref))]
        [free-count (eval '($primitive $code-free-count))]
        [code-name (eval '($primitive $code-name))]
        [code-info (eval '($primitive $code-info))]
        [code-pinfo* (eval '($primitive $code-pinfo*))]
        [index (make-eq-hashtable)] [low (make-eq-hashtable)] [on-stack (make-eq-hashtable)])
    (define (node? x) (or (pair? x) (vector? x) (box? x) (procedure? x) (code? x) (record? x)))
    (define (children x)
      (filter node?
        (cond [(pair? x) (list (car x) (cdr x))]
              [(vector? x) (vector->list x)]
              [(box? x) (list (unbox x))]
              [(procedure? x)
               (let ([c (closure-code x)])
                 (cons c (let f ([i 0]) (if (fx= i (free-count c)) '() (cons (closure-ref x i) (f (fx+ i 1)))))))]
              [(code? x) (cons* (code-name x) (code-info x) (code-pinfo* x) (get-reloc x #f))]
              [else (let* ([rtd (record-rtd x)] [n (length (csv7:record-type-field-names rtd))])
                      (cons rtd (let f ([i 0])
                                  (if (fx= i n) '() (cons ((csv7:record-field-accessor rtd i) x) (f (fx+ i 1)))))))])))
    ;; Tarjan's strongly connected components, iterative (the graphs are deep). A closure is on
    ;; a cycle when its component has another member or it refers to itself.
    (define n 0)
    (define stack '())
    (define (visit root)
      (let loop ([work (list (cons root #f))])
        (and (pair? work)
             (let* ([frame (car work)] [v (car frame)])
               (cond
                 [(not (cdr frame))
                  (hashtable-set! index v n) (hashtable-set! low v n) (set! n (+ n 1))
                  (set! stack (cons v stack)) (hashtable-set! on-stack v #t)
                  (set-cdr! frame (children v))
                  (loop work)]
                 [(pair? (cdr frame))
                  (let ([w (cadr frame)])
                    (set-cdr! frame (cddr frame))
                    (cond [(not (hashtable-contains? index w)) (loop (cons (cons w #f) work))]
                          [else (when (hashtable-ref on-stack w #f)
                                  (hashtable-set! low v (min (hashtable-ref low v 0) (hashtable-ref index w 0))))
                                (loop work)]))]
                 [else
                  (or (and (= (hashtable-ref low v 0) (hashtable-ref index v 0))
                           (let pop ([scc '()])
                             (let ([w (car stack)])
                               (set! stack (cdr stack))
                               (hashtable-delete! on-stack w)
                               (if (eq? w v)
                                   (let ([scc (cons w scc)])
                                     (exists (lambda (c) (and (procedure? c) (or (pair? (cdr scc)) (memq c (children c))) #t))
                                             scc))
                                   (pop (cons w scc))))))
                      (let ([rest (cdr work)])
                        (when (pair? rest)
                          (let ([p (caar rest)])
                            (hashtable-set! low p (min (hashtable-ref low p 0) (hashtable-ref low v 0)))))
                        (loop rest)))])))))
    (call-with-port (open-file-input-port file)
      (lambda (p)
        (let next ()
          (let ([x (fasl-read p 'load)])
            (cond [(eof-object? x) #f]
                  [(and (node? x) (not (hashtable-contains? index x)) (visit x)) #t]
                  [else (next)])))))))

;; Chez 10: the base heap for an executable, as one cached vfasl boot file: petite.boot and
;; the longest run of the program's linked libraries, in order, whose objects have no vfasl
;; hazard. Returns that file and the objects left to load as plain fasl after it: the other
;; libraries and the program itself, which is never converted, so the program's own closures
;; never meet the writer. Cached beside the runtime objects, named after the libraries.
(define (vfasl-base-boot chez parts so-file)
  (let* ([dir (or runtime-cache (string-append (path-parent so-file) "/obj"))]
         [petite (string-append chez "/petite.boot")]
         [libs (list-head parts (- (length parts) 1))]
         [fresh? (lambda (dst srcs)
                   (and (file-exists? dst)
                        (for-all (lambda (f) (time>=? (file-modification-time dst) (file-modification-time f))) srcs)))]
         ;; The verdict on each library, cached as an empty file named after the verdict.
         [clean? (lambda (lib)
                   (let ([ok (string-append lib ".vfasl-ok")] [bad (string-append lib ".vfasl-hazard")])
                     (cond [(fresh? ok (list lib)) #t]
                           [(fresh? bad (list lib)) #f]
                           [else (let* ([clean (not (vfasl-hazard? lib))]
                                        [dst (if clean ok bad)]
                                        [tmp (format "~a.~a.tmp" dst (random 1000000000))])
                                   (call-with-output-file tmp (lambda (p) (void)) 'replace)
                                   (rename-file tmp dst)
                                   clean)])))]
         [prefix (let loop ([libs libs])
                   (if (and (pair? libs) (clean? (car libs))) (cons (car libs) (loop (cdr libs))) '()))]
         [dst (format "~a/vfasl~{-~a~}.boot" dir
                      (map (lambda (f) (path-root (path-last f))) prefix))])
    (unless (fresh? dst (cons petite prefix))
      (let ([fasl (format "~a.~a.fasl.tmp" dst (random 1000000000))]
            [tmp (format "~a.~a.tmp" dst (random 1000000000))])
        (apply make-boot-file fasl '() petite prefix)
        ((top-level-value 'vfasl-convert-file) fasl tmp '())
        (delete-file fasl)
        (rename-file tmp dst)))
    (values dst (list-tail parts (length prefix)))))

(define (build-exe so-file parts boot-file exe-file eval?)
  (let* ([chez (chez-lib-dir)]
         [c-file (string-append (path-root exe-file) "-main.c")])
    ;; One self-contained boot file: base heaps first, then the program, which runs while the heap is built.
    ;; On Chez 10 the base heap and the runtime libraries are vfasl (vfasl-base-boot), which the
    ;; kernel loads by copying whole heap segments instead of decoding one object at a time;
    ;; the program stays plain fasl. Chez 9.5 has no vfasl.
    (if (top-level-bound? 'vfasl-convert-file)
        (let-values ([(base rest) (vfasl-base-boot chez parts so-file)])
          (apply make-boot-file boot-file '() base rest))
        (make-boot-file boot-file '()
                        (if eval? (string-append chez "/petite.boot") (stripped-petite-boot chez so-file))
                        so-file))
    (call-with-output-file c-file
      (lambda (p) (display (launcher-source boot-file) p))
      'replace)
    ;; Override the libraries with JANETC_LDLIBS if your Chez build differs.
    ;; -fno-lto: distro kernel.o files are fat LTO objects that may come from another GCC release.
    (run-cmd "~a -O2 -fno-lto -o ~a ~a -I~a ~a ~a"
             (or (getenv "CC") (if (machine-os? "nt") "gcc" "cc"))
             (shell-quote exe-file) (shell-quote c-file) (shell-quote chez) (shell-quote (kernel-file chez))
             (or (getenv "JANETC_LDLIBS") (default-ldlibs chez)))))

;; The boot image is embedded with .incbin and handed to Chez as a file descriptor: an anonymous
;; memfd on Linux, elsewhere a private temporary file that is unlinked as soon as it is open.
(define (launcher-source boot-file)
  (format "#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include \"scheme.h\"
#ifdef _WIN32
#include <windows.h>
#include <io.h>
#include <fcntl.h>
#include <sys/stat.h>
#define write _write
#define lseek _lseek
typedef int ssize_t_;
#else
#include <unistd.h>
typedef ssize_t ssize_t_;
#endif
#ifdef __linux__
#include <sys/mman.h>
#endif

#ifdef __APPLE__
#define SYM(s) \"_\" #s
#define RODATA \".const_data\"
#elif defined(_WIN32)
#define SYM(s) #s
#define RODATA \".section .rdata,\\\"dr\\\"\"
#else
#define SYM(s) #s
#define RODATA \".section .rodata\"
#endif
__asm__(RODATA \"\\n.globl \" SYM(janet_boot) \"\\n\" SYM(janet_boot) \":\\n.incbin \\\"~a\\\"\\n.globl \" SYM(janet_boot_end) \"\\n\" SYM(janet_boot_end) \":\\n.text\\n\");
extern const char janet_boot[], janet_boot_end[];

static int boot_fd(void) {
#ifdef _WIN32
  /* _O_TEMPORARY: Windows deletes the file when the last descriptor on it closes. */
  char dir[MAX_PATH], path[MAX_PATH];
  if (!GetTempPathA(MAX_PATH, dir) || !GetTempFileNameA(dir, \"jnb\", 0, path)) return -1;
  return _open(path, _O_RDWR | _O_BINARY | _O_TRUNC | _O_TEMPORARY, _S_IREAD | _S_IWRITE);
#else
#ifdef __linux__
  int fd = memfd_create(\"janet.boot\", 0);
  if (fd >= 0) return fd;
#endif
  char path[] = \"/tmp/janet-boot-XXXXXX\";
  int tfd = mkstemp(path);
  if (tfd >= 0) unlink(path);
  return tfd;
#endif
}

int main(int argc, char **argv) {
  int fd = boot_fd();
  if (fd < 0) { perror(\"janetc launcher\"); return 1; }
  size_t len = (size_t)(janet_boot_end - janet_boot), off = 0;
  while (off < len) {
    ssize_t_ n = write(fd, janet_boot + off, (unsigned)(len - off));
    if (n <= 0) { perror(\"janetc launcher\"); return 1; }
    off += (size_t)n;
  }
  lseek(fd, 0, SEEK_SET);
  Sscheme_init(NULL);
  Sregister_boot_file_fd(\"janet.boot\", fd);
  Sbuild_heap(argv[0], NULL);
  /* scheme-start receives the arguments after the program name, so argv[0] is passed again
     as the first of them; the program puts the whole list in (command-line). */
  const char **args = (const char **)malloc(sizeof(char *) * (size_t)(argc + 1));
  if (!args) { perror(\"janetc launcher\"); return 1; }
  args[0] = argv[0];
  for (int i = 0; i < argc; i++) args[i + 1] = argv[i];
  int status = Sscheme_start(argc + 1, args);
  Sscheme_deinit();
  return status;
}
" (forward-slashes (path-absolute boot-file))))

;; The boot path lands inside a C string and an assembler directive, where a Windows
;; backslash would start an escape; every Windows API accepts forward slashes.
(define (forward-slashes p) (list->string (map (lambda (c) (if (char=? c #\\) #\/ c)) (string->list p))))

(define (path-absolute p) (if (path-absolute? p) p (string-append (current-directory) "/" p)))

;; The janet-compatible CLI (cli/janet.janet) is built once into the cache as cli/janet, and
;; rebuilt when it, the prelude or a linked library is newer. Every other build bakes its absolute
;; path into the program as (dyn :executable), so programs that spawn janet run it.
;; Returns that path, or #f without a writable cache or when the CLI does not build.
(define cli-src (string-append here "/cli/janet.janet"))
(define (ensure-cli!)
  (and runtime-cache
       (let* ([dir (string-append runtime-cache "/cli")]
              [exe (string-append dir "/janet" (if (machine-os? "nt") ".exe" ""))]
              [sources (cons* cli-src (string-append lib-dir "/janet/prelude.janet")
                              (map (lambda (l) (string-append runtime-cache "/" l ".so")) linked-libs))])
         (if (and (file-exists? exe)
                  (for-all (lambda (f) (time<=? (file-modification-time f) (file-modification-time exe))) sources))
             (path-absolute exe)
             (guard (e [#t (display "janetc: could not build the janet CLI; (dyn :executable) stays argv[0]\n"
                                    (current-error-port))
                           #f])
               ;; Built under a private directory and renamed, so a concurrent build never runs
               ;; half an executable.
               (let ([tmp (format "~a/cli-~a" runtime-cache (time-nanosecond (current-time)))])
                 (mkdir-p tmp)
                 (build cli-src tmp #t #f)
                 (mkdir-p dir)
                 (when (file-exists? exe) (delete-file exe))
                 (rename-file (string-append tmp "/janet" (if (machine-os? "nt") ".exe" "")) exe)
                 (delete-tree tmp)
                 (path-absolute exe)))))))
(define (delete-tree p)
  (if (file-directory? p)
      (begin (for-each (lambda (f) (delete-tree (string-append p "/" f))) (directory-list p))
             (delete-directory p))
      (delete-file p)))

;; Whether a program body can reach runtime eval, whose lowering expands code against
;; (chezscheme) with Chez's expander: through an eval entry point, a macro or module binding
;; used as a value, or Janet's bytecode compiler (janetc-global).
(define (reaches-eval? body)
  (let ([entry (append (map (lambda (n) (string->symbol (string-append "$" (symbol->string n)))) eval-names)
                       '(jmacro-value jmodule-ref jmodule-set! janetc-bytecode-install!))])
    (let scan ([e body])
      (cond [(symbol? e) (and (memq e entry) #t)]
            [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
            [(vector? e) (exists scan (vector->list e))]
            [else #f]))))

(define (build input out-dir exe? . janet-exe)
  (let* ([stem (path-stem input)]
         [dir (or out-dir (string-append stem ".build"))]
         [ss (string-append dir "/" stem ".ss")]
         [so (string-append dir "/" stem ".so")])
    (unless (file-exists? dir) (mkdir dir))
    (let ([program (generate input (if (pair? janet-exe) (car janet-exe) (ensure-cli!)))])
      (write-program program ss)
      (compile-native program so)
      (when exe?
        ;; Code in a boot file runs while the heap is still being built, before Chez's error
        ;; handling is in place; the executable's variant only registers itself as scheme-start.
        (let* ([exe-ss (string-append dir "/" stem "-exe.ss")] [exe-so (string-append dir "/" stem "-exe.so")]
               [exe-program (list (car program) (quote (suppress-greeting #t))
                                  `(scheme-start (lambda args (command-line args) ,(cadr program) 0)))])
          (write-program exe-program exe-ss)
          (build-exe exe-so (compile-native exe-program exe-so)
                     (string-append dir "/" stem ".boot") (string-append dir "/" stem)
                     (reaches-eval? (cadr program))))))
    so))

(define (main args)
  (let loop ([args args] [cmd #f] [input #f] [out #f] [exe? #f])
    (cond
      [(null? args)
       (unless input (usage))
       (case cmd
         [(emit) (let-values ([(a stripped) (annotate-sites (generate input))]) (for-each pretty-print stripped))]
         [(build) (let ([so (build input out exe?)])
                    (printf "built ~a~a\n" so (if exe? (format " and ~a" (path-root so)) "")))]
         [else (let ([so (build input out #f)])
                 (load so))])]
      [(member (car args) '("run" "build" "--emit-ss"))
       (loop (cdr args) (cond [(string=? (car args) "run") 'run] [(string=? (car args) "build") 'build] [else 'emit])
             input out exe?)]
      [(string=? (car args) "-o") (if (null? (cdr args)) (usage) (loop (cddr args) cmd input (cadr args) exe?))]
      [(string=? (car args) "--exe") (loop (cdr args) cmd input out #t)]
      [(not input) (loop (cdr args) cmd (car args) out exe?)]
      [else (usage)])))

(main (cdr (command-line)))
