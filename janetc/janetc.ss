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

;; The linked libraries are compiled once (optimize-level 2, with wpo data) into a cache
;; directory, janetc/.cache/<chez version>-<machine> or $JANETC_CACHE/..., and rebuilt only when
;; a source is newer than the cached objects. The driver loads those objects instead of expanding
;; the sources, and every build folds the cached wpo data into its program. runtime-cache is #f
;; when the cache cannot be written; builds then compile the libraries into their obj directory.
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
                 [generate-wpo-files #t]
                 [compile-imported-libraries #f]
                 [library-directories (list (cons lib-dir lib-dir))]
                 [compile-file-message #f])
    (thunk)))
;; Compiles the linked libraries into dir (as dir/<lib>.so and .wpo) unless every object there
;; is newer than every source, since a change to one may change the others' expansions.
(define (compile-linked-libs! dir)
  (let ([newest-src (fold-left (lambda (t l) (let ([m (file-modification-time (string-append lib-dir "/" l ".sls"))])
                                                (if (time<? t m) m t)))
                               (make-time 'time-utc 0 0) linked-libs)])
    (unless (for-all (lambda (l)
                       (let ([so (string-append dir "/" l ".so")])
                         (and (file-exists? so) (file-exists? (string-append dir "/" l ".wpo"))
                              (time<=? newest-src (file-modification-time so)))))
                     linked-libs)
      (for-each
        (lambda (l)
          (mkdir-p (path-parent (string-append dir "/" l)))
          ;; Compile under a private name and rename, so a concurrent build never sees half a file.
          (let ([tmp (format "~a/~a-~a" dir l (time-nanosecond (current-time)))])
            (runtime-compile-params
              (lambda ()
                (parameterize ([library-directories (list (cons lib-dir dir))])
                  (compile-library (string-append lib-dir "/" l ".sls") (string-append tmp ".so")))))
            (rename-file (string-append tmp ".wpo") (string-append dir "/" l ".wpo"))
            (rename-file (string-append tmp ".so") (string-append dir "/" l ".so"))))
        linked-libs))))
(define runtime-cache
  (guard (e [#t #f])
    (let* ([root (or (getenv "JANETC_CACHE") (string-append here "/.cache"))]
           [dir (format "~a/~a-~a" root (scheme-version-number-string) (machine-type))])
      (compile-linked-libs! dir)
      dir)))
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
      (for-each (lambda (f) (pretty-print f p)) forms))
    'replace))

(define (run-cmd fmt . args)
  (let ([cmd (apply format fmt args)])
    (unless (zero? (system cmd)) (error 'janetc "command failed" cmd))))

;; Compile the program and every library it imports with wpo data, then fold them into one object.
(define (compile-native ss-file so-file)
  (let ([obj-dir (string-append (path-parent so-file) "/obj")])
    (unless (file-exists? obj-dir) (mkdir obj-dir))
    (parameterize ([optimize-level 3]
                   [debug-level 0]
                   [generate-inspector-information #f]
                   [generate-procedure-source-information #f]
                   [generate-wpo-files #t]
                   [compile-imported-libraries #t]
                   [library-directories (list (cons lib-dir (or runtime-cache obj-dir)))]
                   [compile-file-message #f])
      (let ([wpo (string-append (path-root so-file) ".wpo")]
            [partial (string-append obj-dir "/" (path-last (path-root so-file)) ".partial.so")])
        ;; Without a writable cache, compile the linked libraries here for their wpo data.
        (unless runtime-cache (compile-linked-libs! obj-dir))
        (compile-program ss-file partial)
        (rename-file (string-append (path-root partial) ".wpo") wpo)
        (let ([missing (compile-whole-program wpo so-file #t)])
          (unless (null? missing)
            (error 'janetc "libraries without wpo data were not folded in" missing)))))))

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

(define (build-exe so-file boot-file exe-file eval?)
  (let* ([chez (chez-lib-dir)]
         [c-file (string-append (path-root exe-file) "-main.c")])
    ;; One self-contained boot file: base heaps first, then the program, which runs while the heap is built.
    ;; On Chez 10 the boot file is converted to vfasl, which the kernel loads by copying whole
    ;; heap segments instead of decoding one object at a time: hello starts in about 38 ms instead
    ;; of 56 ms, for a boot image about 1.6 MB larger. Chez 9.5 has no vfasl.
    (if (top-level-bound? 'vfasl-convert-file)
        (let ([fasl-boot (string-append (path-root boot-file) "-fasl.boot")])
          (make-boot-file fasl-boot '() (string-append chez "/petite.boot") so-file)
          (when (file-exists? boot-file) (delete-file boot-file))
          ((top-level-value 'vfasl-convert-file) fasl-boot boot-file '())
          (delete-file fasl-boot))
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
      (compile-native ss so)
      (when exe?
        ;; Code in a boot file runs while the heap is still being built, before Chez's error
        ;; handling is in place; the executable's variant only registers itself as scheme-start.
        (let ([exe-ss (string-append dir "/" stem "-exe.ss")] [exe-so (string-append dir "/" stem "-exe.so")])
          (write-program (list (car program) (quote (suppress-greeting #t))
                                `(scheme-start (lambda args (command-line args) ,(cadr program) 0)))
                          exe-ss)
          (compile-native exe-ss exe-so)
          (build-exe exe-so (string-append dir "/" stem ".boot") (string-append dir "/" stem)
                     (reaches-eval? (cadr program))))))
    so))

(define (main args)
  (let loop ([args args] [cmd #f] [input #f] [out #f] [exe? #f])
    (cond
      [(null? args)
       (unless input (usage))
       (case cmd
         [(emit) (for-each pretty-print (generate input))]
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
