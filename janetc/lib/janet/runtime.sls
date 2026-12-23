#!chezscheme
;; (janet runtime): the value model and builtins every lowered Janet program links against.
;;
;; Value model (shared with the reader and the macro expander):
;;   nil      -> Chez (void)              true/false -> #t/#f
;;   number   -> Chez number (exact integers from literals; `/` yields flonums for non-integers)
;;   string   -> Chez string              keyword    -> interned `jkw` record
;;   symbol   -> Chez symbol              tuple      -> vector (a quoted paren form is a list)
;;   @[...]   -> `jarray` (growable)      @"..."     -> `jbuffer` (growable bytevector)
;;   {...}, @{...} -> `jdict`, laid out as Janet's structs and tables
;;   fiber    -> `jfiber` record driven by one-shot continuations
;;
;; Janet numbers are doubles. Exact integers stand in for them only within +/-2^53, where
;; doubles are exact; `jnorm` turns anything larger into a flonum so results agree with Janet.
;;
;; Every Janet-visible binding carries a `$` prefix so user names never collide with Chez.
;; The driver compiles this library at optimize-level 2 so its own checks stay on while
;; generated code runs at level 3; generated code only uses primitives it has guarded.
(library (janet runtime)
  (export runtime-builtins)
  (import (chezscheme))

  ;; Exports the names, and defines runtime-builtins: a list of (Janet name . value) for the
  ;; builtins among them. $x is the builtin x, unless it is one of the helpers that only compiled
  ;; code calls. The list is made here, at expansion, so that a program needs none of the
  ;; library's compile-time information to know its builtins.
  (define-syntax define-exports
    (lambda (x)
      (define helpers
        '($->list $import-module $apply-ds $apply-ds1 $arity-fail $arith-imm $call $getindex $getkey $kw $make-array $make-buffer
          $make-entry $make-struct $make-table $method $method-of $slice-from $splice-list $each $eachk $eachp))
      (define (builtin-name id)
        (let* ([s (syntax->datum id)] [str (symbol->string s)])
          (and (fx> (string-length str) 1) (char=? (string-ref str 0) #\$) (not (memq s helpers))
               (string->symbol (substring str 1 (string-length str))))))
      (syntax-case x ()
        [(k name ...)
         (with-syntax ([((id . janet) ...)
                        (map (lambda (id) (cons id (datum->syntax #'k (builtin-name id)))) (filter builtin-name #'(name ...)))]
                       [runtime-builtins (datum->syntax #'k 'runtime-builtins)])
           #'(begin (export name ...)
                    (define (runtime-builtins) (list (cons 'janet id) ...))))])))
  (define-exports
    jrun-source jwarnings! $janetc/warned? jform-ok? jentry-use jentry-ok? jcall-ok? jentry-changed jreplay-array! jreplay-buffer! jreplay-table! jentry-binding jredef-entry! jredef-var-entry! jput-entry! jput-core-entry! jset-main-entry! jvar-entry! jcell jcell-ref jcell-set! jinterpret-fibers! jinterpret-fibers? jnil jtruthy jnorm jmul z0 jmain jset-main! shown-name set-janet-executable! jnative from-native s->bv bv->s $kw jkw? jkw-name
    jarray? jarray-data jarray-count list->jarray jbuffer? string->jbuffer jbuffer->string
    jext jext? make-jext jext-name jext-tag jext-ops
    jstruct? jtable? jdict? dict-size dict-keys dict-values dict-kvs dict-slots dict-load! slots-by-content? $slice-from $table/setproto $table/getproto $fiber/last-value $fiber/can-resume? $sort $sorted $tuple/brackets $pp
    jminus-fn $< $> $<= $>= $= $not= $/ $% $mod $div $band $bor $bxor $bnot $blshift $brshift $brushift $abstract? $bytes? $indexed? $dictionary? $lengthable? $int? $nat? $memcmp $math/gamma $math/log-gamma $math/rng $math/rng-int $math/rng-uniform $math/rng-buffer $+ $- $* $call $apply-ds $apply-ds1 jerror-raise jerror-value
    $make-struct $make-table $make-entry $make-array $make-buffer $->list $each $eachk $eachp
    $print $prin $string $describe $length $get $getindex $getkey $in $put $array/push $array/pop $array/peek
    $array/concat $buffer/push-string $keys $values $pairs $map $filter $reduce $range $sum
    $inc $dec $not $nil? $number? $string? $keyword? $symbol? $array? $tuple? $table? $struct?
    $function? $fiber? $buffer? $even? $odd? $zero? $pos? $neg? $type $error $tuple $array
    $struct $table $identity $apply $max $min $string/join $string/format $printf $gensym
    $string/slice $string/find $string/find-all $string/has-prefix? $string/has-suffix?
    $string/split $string/replace $string/replace-all $string/ascii-upper $string/ascii-lower
    $string/trim $string/triml $string/trimr $string/repeat $string/reverse $string/bytes
    $string/from-bytes
    $fiber/new $fiber/status $resume $yield $first $last $empty?
    $arith-imm $splice-list $janetc/dict-into $janetc/map-n $signal $debug $trace $untrace $debug/fbreak $debug/unfbreak $debug/break $debug/unbreak $debug/step $janetc/debugged-file! $disasm gensym-symbol $asm make-bcdef bcdef-envsizes-set! bc-make-function jvm-functions! debugging-names jvm-functions? jwith-env jfn-source! jactivation set-bc-native-compiler! bc-native-compiler-installed? jtrace-on jtrace-call jframes-get jframes-set! jframe-pos! jtf-ta jtf-tb jtf-sites! jtf-eval-sites! make-jtf-mark japp jtf-tail-mark jwhile-first jwhile-each jwhile-eachk jwhile-eachp macro-fiber call-as-macro jfiber-trace jlive jself jkeep-locals! jkeep-locals? $method-of jtail-callee? sandbox-assert sb-compile sb-modules $debug/stack $debug/stacktrace jtry jcaught? jcaught-value $module/expand-path $cancel $fiber/current $fiber/root $dyn jmacro-table jmacro-table! jmacro-register! jmacro-entry! jboot-macros! jboot-macros-clear! jboot-macro jboot-macro-name jkeys-fn! jkeys-fn-info core-function? core-function-name jfn-name jfn-named! jfn-mask jfn-mask! jvar-ref jlate-ref jlate-set! jbound? jentry entry-binding jentry-value jentry-var? jentry-set! jmodule-env! jmodule-loaded! make-jmodule jmodule-register! make-module-error macro-fiber-frames module-file-for file-hash $import-module jimport! jexit? jexit-value jend-program! jform-end! $module/cache $module/loading $janetc/more-syspaths $janetc/compiled-module? $janetc/loads-compiled? $janetc/load-compiled $arity-fail $setdyn $fiber/getenv $fiber/setenv
    $ev/go $ev/call $ev/sleep $ev/chan $ev/give $ev/take $ev/chan-close $ev/count $ev/capacity $ev/full
    $ev/cancel $ev/select $ev/rselect $ev/deadline $ev/read $ev/chunk $ev/write $ev/close
    $os/spawn $os/pipe $os/proc-wait $os/proc-kill $os/proc-close $os/isatty $janetc/tty $janetc/macro-entry $os/open $method
    $net/connect $net/socket $net/listen $net/accept $net/accept-loop $net/server $net/read $net/chunk $net/write $net/close
    $net/address $net/address-unpack $net/localname $net/peername $net/recv-from $net/send-to
    $net/shutdown $net/setsockopt $net/flush
    $slurp $spit $file/open $file/read $file/write $file/flush $file/close
    $eprint $eprin $eprintf $eprinf $prinf $xprin $xprint $xprintf $xprinf $os/getenv $os/setenv $os/time $os/clock $os/exit $os/cwd $os/mkdir
    $os/rm $os/rename $os/dir $os/which $os/shell $os/execute $os/environ $flush $eflush
    $scan-number $keyword $symbol
    janet-read parse-error-message parse-error-place janet-scan-number $parse $parse-all
    $parser/new $parser/consume $parser/byte $parser/eof $parser/insert $parser/has-more $parser/status
    $parser/error $parser/produce $parser/flush $parser/where $parser/clone $parser/state
    $filewatch/new $filewatch/add $filewatch/remove $filewatch/listen $filewatch/unlisten
    $cmp $next $math/floor $math/ceil $math/trunc $math/round $math/abs $math/sqrt $math/cbrt
    $math/exp $math/exp2 $math/expm1 $math/log $math/log10 $math/log2 $math/log1p $math/sin $math/cos $math/tan
    $math/asin $math/acos $math/atan $math/sinh $math/cosh $math/tanh $math/atan2 $math/pow $math/hypot $math/gcd
    $math/lcm $math/acosh $math/asinh $math/atanh $math/erf $math/erfc $math/next $math/frexp $math/ldexp
    $buffer/fill $cfunction? $struct/rawget $fiber/maxstack $fiber/setmaxstack $os/arch $os/compiler $os/cpu-count
    $os/link $os/symlink $os/readlink $os/umask $os/setlocale $os/sigaction $os/posix-fork $os/posix-chroot $ev/give-supervisor $ev/all-tasks $ev/to-file $debug/lineage $debug/arg-stack $janet/config-bits $math/pi $math/e $math/inf $math/-inf $math/nan $math/int-min $math/int-max $math/int32-min
    $math/int32-max $math/random $math/seedrandom $nan? $array/new $array/weak $array/new-filled $array/clear $array/ensure
    $array/trim $array/fill $array/insert $array/remove $array/join $array/slice $tuple/slice $tuple/join $tuple/type
    $tuple/sourcemap $tuple/setmap $buffer/from-bytes $buffer/push-at $buffer/format-at $buffer/blit
    $struct/with-proto $struct/getproto $getproto $keyword/slice $symbol/slice $root-env $slice $reverse $reverse!
    $buffer/new $buffer/new-filled $buffer $buffer/push-byte $buffer/push $buffer/clear $buffer/popn $buffer/slice
    $buffer/trim $buffer/format $table/new $table/clone $table/clear $table/rawget $table/to-struct $struct/to-table
    $table/proto-flatten $struct/proto-flatten $hash $propagate $walk $string/check-set $buffer/push-uint16 $buffer/push-uint32
    $buffer/push-uint64 $buffer/push-float32 $buffer/push-float64 $buffer/push-word $buffer/bit $buffer/bit-set
    $buffer/bit-clear $buffer/bit-toggle $stdout $stderr $stdin $file/seek $file/tell $file/temp
    $os/lstat $os/rmdir $os/strftime $os/cryptorand $os/perm-int $os/perm-string
    $os/sleep $os/cd $os/getpid $os/touch $os/chmod $os/realpath $os/stat $os/date $os/mktime $os/posix-exec $sandbox
    $table/weak $table/weak-keys $table/weak-values $gccollect $gcinterval $gcsetinterval $ev/lock $ev/rwlock
    $ev/thread $ev/thread-chan $ev/acquire-lock $ev/release-lock $ev/acquire-wlock $ev/release-wlock $ev/acquire-rlock $ev/release-rlock
    $marshal $unmarshal $env-lookup $make-image-dict $load-image-dict jregister-core! set-core-entries! jenv-ref
    $default-peg-grammar $peg/compile $peg/match $peg/find $peg/find-all $peg/replace $peg/replace-all
    jint? jint-kind jint-v make-jint $int/s64 $int/u64 $int/to-number $int/to-bytes)

  (define jnil (void))
  ;; Event-loop state is per OS thread (ev/thread runs its own loop). Each hot variable lives
  ;; in one of Chez's per-thread virtual registers, which cost about as much as a global
  ;; (thread parameters made task switches several times dearer). Rarely touched ones share a
  ;; single register holding a per-thread vector ("cold" slots), so registers stay free.
  ;; All of them are declared in the one table below, nowhere else: expansion fails on a
  ;; register number outside 0-15, a number used twice, or a name declared twice.
  ;; `reset-thread-locals!` sets every one to its initial value (evaluated afresh, so a
  ;; new thread gets its own vectors); it runs once here and at the start of each new thread.
  (define-syntax define-thread-locals
    (lambda (x)
      (define (check-unique what xs ok? describe)
        (let loop ([xs xs] [seen '()])
          (unless (null? xs)
            (let ([d (syntax->datum (car xs))])
              (unless (ok? d) (syntax-violation 'define-thread-locals (describe d) x (car xs)))
              (when (member d seen)
                (syntax-violation 'define-thread-locals (format "~a used twice" what) x (car xs)))
              (loop (cdr xs) (cons d seen))))))
      (syntax-case x (cold)
        [(_ reset! (cold creg (cname cinit) ...) (name reg init) ...)
         (begin
           (check-unique "register number" #'(creg reg ...)
                         (lambda (d) (and (fixnum? d) (fx<= 0 d 15)))
                         (lambda (d) (format "register ~s is not an integer in 0-15" d)))
           (check-unique "name" #'(cname ... name ...) symbol? (lambda (d) "not a name"))
           (with-syntax ([(ci ...) (iota (length #'(cname ...)))])
             #'(begin
                 (define-syntax name
                   (identifier-syntax [id (virtual-register reg)]
                                      [(set! id e) (set-virtual-register! reg e)]))
                 ...
                 (define-syntax cname
                   (identifier-syntax [id (vector-ref (virtual-register creg) ci)]
                                      [(set! id e) (vector-set! (virtual-register creg) ci e)]))
                 ...
                 (define (reset!)
                   (set-virtual-register! reg init) ...
                   (set-virtual-register! creg (vector cinit ...)))
                 (define init-now (reset!)))))])))
  (define-thread-locals reset-thread-locals!
    ;; Cold: one register, one slot each.
    (cold 9
      (root-frames '())       ; debug/stack frames outside any fiber
      (fiber-chain '())       ; fibers resume has entered, innermost first
      (closed-copies #f)      ; #f, or files this thread closed its copy of
      (intr-deadlines '())
      (signals? #f)           ; whether this thread's loop has set a signal handler (os/sigaction)
      (active-tasks #f)       ; eq-hashtable of this thread's tasks, made on first use
      (pollers '())           ; tasks waiting on the OS: (fiber . check)
      (parked 0)              ; count of tasks waiting on anything
      (await-request #f))     ; what the running task's await signal waits on
    ;; Hot: a register each. Free: 11-15.
    (current-fiber 0 #f)
    (root-fiber 1 #f)
    (base-launch 2 #f)
    (ready 3 '())             ; (fiber value . sched-id), oldest first
    (ready-tail 4 '())
    (timers 5 '())            ; the heap (count . vector) of timers, or '(): see add-timer!
    ;; The tail-call bit of uncaught-error frames (see tf-frames): the callee a tail call
    ;; names, from a caller not entered by a tail call (ta) or from one that was (tb).
    (jtf-ta 6 #f)
    (jtf-tb 7 #f)
    ;; What jtail-callee? saw last: a function's code, and a C function.
    (tail-code 8 #f)
    (tail-cfun 10 #f))
  ;; Janet strings are byte strings. Here each byte is one Chez character (U+0000-U+00FF), and
  ;; the program's ports use Latin-1, which maps those characters to bytes one to one; UTF-8
  ;; text therefore passes through byte for byte. Text crossing into the OS (paths, the
  ;; environment, commands) is converted to and from the native UTF-8 strings Chez expects.
  (define latin1 (make-transcoder (latin-1-codec) (eol-style none) (error-handling-mode raise)))
  ;; Direct copies: far cheaper per call than going through the transcoder. Each checks its two
  ;; ranges once and then copies unchecked. A character above U+00FF (never produced for Janet
  ;; data) fails.
  (define-syntax check-range
    (syntax-rules () [(_ who x at n len) (unless (and (fx<= 0 n len) (fx<= 0 at (fx- len n))) (assertion-violation 'who "invalid range" x at n))]))
  (define (chars->bytes! s from bv at n)
    (check-range chars->bytes! s from n (string-length s))
    (check-range chars->bytes! bv at n (bytevector-length bv))
    (let loop ([i 0] [all 0])
      (if (#3%fx= i n)
          (unless (#3%fx< all 256) (assertion-violation 'chars->bytes! "not a byte string" s))
          (let ([c (#3%char->integer (#3%string-ref s (#3%fx+ from i)))])
            (#3%bytevector-u8-set! bv (#3%fx+ at i) (#3%fxlogand c 255))
            (loop (#3%fx+ i 1) (#3%fxlogor all c))))))
  (define (bytes->chars! bv from s at n)
    (check-range bytes->chars! bv from n (bytevector-length bv))
    (check-range bytes->chars! s at n (string-length s))
    (do ([i 0 (#3%fx+ i 1)]) ((#3%fx= i n))
      (#3%string-set! s (#3%fx+ at i) (#3%integer->char (#3%bytevector-u8-ref bv (#3%fx+ from i))))))
  (define (s->bv s)
    (let* ([n (string-length s)] [b (make-bytevector n)]) (chars->bytes! s 0 b 0 n) b))
  (define (bv->s b)
    (let* ([n (bytevector-length b)] [s (make-string n)]) (bytes->chars! b 0 s 0 n) s))
  (define (utf8-text s) (utf8->string (s->bv s)))
  ;; A string for a C function, as janet_getcstring gives it.
  (define (jnative s) (no-nuls s) (utf8-text s))
  (define (from-native s) (bv->s (string->utf8 s)))
  (define (native-getenv name) (let ([v (getenv (jnative name))]) (and v (from-native v))))
  (define-syntax jtruthy
    (syntax-rules () [(_ e) (let ([v e]) (not (or (eq? v #f) (eq? v jnil))))]))

  ;; ---- keywords -----------------------------------------------------------
  ;; hash: janet_hash of the keyword.
  (define-record-type jkw (fields name hash) (sealed #t) (nongenerative janet-kw4))
  (define kw-table (make-hashtable string-hash string=?))
  ;; Shared by all threads: inserts take the lock, and a miss is checked again under it.
  (define kw-lock (make-mutex))
  (define ($kw name)
    (or (hashtable-ref kw-table name #f)
        (with-mutex kw-lock
          (or (hashtable-ref kw-table name #f)
              (let ([k (make-jkw (string->immutable-string name) (string-hash32 name))])
                (hashtable-set! kw-table name k)
                k)))))

  ;; ---- hashing ------------------------------------------------------------
  ;; janet_hash (value.c, the default build without JANET_PRF) as a signed 32-bit integer: a
  ;; dictionary's order follows from it. A 64-bit word x is held as the fixnums a and b with
  ;; x = 8a + b (mod 2^64), 0 <= b < 8; a wraps at 61 bits as #3%fx+ and #3%fx* do.
  (meta define (wrap-61 n) (let ([m (modulo n (expt 2 61))]) (if (>= m (expt 2 60)) (- m (expt 2 61)) m)))
  ;; Binds a2 and b2 to the word (a, b) times the constant K.
  (define-syntax with-mul
    (lambda (x)
      (syntax-case x ()
        [(_ (a2 b2) (a0 b0 K) body)
         (let ([k (syntax->datum #'K)])
           (with-syntax ([low (wrap-61 k)] [high (wrap-61 (quotient k 8))] [digit (modulo k 8)])
             #'(let* ([a a0] [b b0] [p (#3%fx* b digit)]
                      [a2 (#3%fx+ (#3%fx* a low) (#3%fx* b high) (#3%fxsrl p 3))] [b2 (#3%fxlogand p 7)])
                 body)))])))
  ;; The end of every hash, murmur's finalizer: janet_hash_u64 of the word (a, b).
  (define-syntax finalize
    (syntax-rules ()
      [(_ a0 b0)
       (let* ([a a0] [b (#3%fxlogxor b0 (#3%fxlogand (#3%fxsrl a 30) 7))] [a (#3%fxlogxor a (#3%fxsrl a 33))])
         (with-mul (a b) (a b #xff51afd7ed558ccd)
           (let* ([b (#3%fxlogxor b (#3%fxlogand (#3%fxsrl a 30) 7))] [a (#3%fxlogxor a (#3%fxsrl a 33))])
             (with-mul (a b) (a b #xc4ceb9fe1a85ec53)
               (int32 (#3%fxsrl a 29))))))]))
  (define-syntax int32   ; of a word below 2^32
    (syntax-rules () [(_ e) (let ([n e]) (if (#3%fx> n #x7fffffff) (#3%fx- n #x100000000) n))]))
  ;; One round of the string and array hashes: h + w * K, rotated left by 31, times K2.
  (define-syntax with-round
    (syntax-rules ()
      [(_ (a2 b2) (ha hb wa wb) body)
       (with-mul (pa pb) (wa wb #xc2b2ae3d27d4eb4f)
         (let* ([sb (#3%fx+ hb pb)] [sa (#3%fx+ ha pa (#3%fxsrl sb 3))] [sb (#3%fxlogand sb 7)])
           (with-mul (a2 b2) ((#3%fxlogor (#3%fx+ (#3%fxsll sa 31) (#3%fxsll sb 28)) (#3%fxsrl sa 33)) (#3%fxlogand (#3%fxsrl sa 30) 7)
                              #x9e3779b185ebca87)
             body)))]))
  ;; The hash of a number is that of its double's bits, those of a -0.0 being 0's. An integer
  ;; below 2^50 needs no double: k = m * 2^(L-1) with L its length. Otherwise they are read from
  ;; the flonum, whose double is at 6, as little-endian halves.
  (define (number-hash x)
    (cond [(eq? x 0) 0]
          [(and (fixnum? x) (#3%fx< -1125899906842624 x 1125899906842624))
           (let* ([k (#3%fxabs x)] [L (#3%fxlength k)] [a (#3%fx+ (#3%fxsll (#3%fx+ 1021 L) 49) (#3%fxsll k (#3%fx- 50 L)))])
             (finalize (if (#3%fx< x 0) (#3%fxlogor a (most-negative-fixnum)) a) 0))]
          [else
           (let* ([f (fl+ (inexact x) 0.0)] [h (#3%$object-ref 'unsigned-32 f 10)] [l (#3%$object-ref 'unsigned-32 f 6)])
             (finalize (#3%fxlogor (#3%fxsll h 29) (#3%fxsrl l 3)) (#3%fxlogand l 7)))]))
  (define small-hashes (let ([v (make-fxvector 1024)]) (do ([i 0 (fx+ i 1)]) ((fx= i 1024) v) (fxvector-set! v i (number-hash i)))))
  (define-syntax fixnum-hash
    (syntax-rules () [(_ e) (let ([k e]) (if (#3%$fxu< k 1024) (#3%fxvector-ref small-hashes k) (number-hash k)))]))
  ;; janet_string_calchash. A string's characters are its bytes.
  (define (string-hash32 s)
    (define-syntax byte (syntax-rules () [(_ i shift) (#3%fxsll (#3%char->integer (#3%string-ref s i)) shift)]))
    (define-syntax word   ; of the bytes i.. and j.., without b's part of the first
      (syntax-rules ()
        [(_ c i j) (#3%fx+ (#3%fxsrl c 3) (byte (#3%fx+ i 1) 5) (byte (#3%fx+ i 2) 13) (byte (#3%fx+ i 3) 21)
                           (byte j 29) (byte (#3%fx+ j 1) 37) (byte (#3%fx+ j 2) 45) (byte (#3%fx+ j 3) 53))]))
    (let* ([len (string-length s)] [n (#3%fx+ len 1)])
      (with-mul (a b) ((#3%fxsrl n 3) (#3%fxlogand n 7) #x9e3779b97f4a7c15)
        (let loop ([i 0] [a a] [b b])
          (let ([left (#3%fx- len i)])
            (cond
              [(#3%fx>= left 8)
               (let* ([c (byte i 0)] [w (word c i (#3%fx+ i 4))])
                 (with-round (a b) (a b w (#3%fxlogand c 7)) (loop (#3%fx+ i 8) a b)))]
              [(#3%fx>= left 4)
               (let* ([c (byte i 0)] [w (word c i (#3%fx- len 4))])
                 (finalize (#3%fxlogxor a w) (#3%fxlogxor b (#3%fxlogand c 7))))]
              [(#3%fx> left 0)
               (let ([w (#3%fxlogor (byte i 16) (byte (#3%fx+ i (#3%fxsrl left 1)) 24) (byte (#3%fx- len 1) 0) (#3%fxsll left 8))])
                 (finalize (#3%fxlogxor a (#3%fxsrl w 3)) (#3%fxlogxor b (#3%fxlogand w 7))))]
              [else (finalize a b)]))))))
  ;; util.c janet_array_calchash of n values; next gives (step value rest) for what is left.
  (define-syntax array-hash
    (syntax-rules ()
      [(_ n (rest first) element next)
       (let ([m (#3%fx+ n 1)])
         (with-mul (a b) ((#3%fxsrl m 3) (#3%fxlogand m 7) #xc2b2ae3d27d4eb4f)
           (let loop ([i 0] [rest first] [a a] [b b])
             (if (#3%fx= i n)
                 (finalize a b)
                 (let ([w (#3%fxlogand (janet-hash element) #xffffffff)])
                   (with-round (a b) (a b (#3%fxsrl w 3) (#3%fxlogand w 7)) (loop (#3%fx+ i 1) next a b)))))))]))
  (define (janet-hash x)
    (cond [(fixnum? x) (fixnum-hash x)]
          [(jkw? x) (jkw-hash x)]
          [(or (eq? x jnil) (eq? x #f)) 0]
          [(string? x) (string-hash32 x)]
          [(vector? x)
           (let* ([n (vector-length x)] [h (array-hash n (i 0) (#3%vector-ref x i) (#3%fx+ i 1))])
             (if (bracket-tuple? x) (int32 (fxlogand (fx+ h 1) #xffffffff)) h))]
          [(jdict? x) (if (dict-kind x) (identity-hash x) (struct-hash x))]
          [(symbol? x) (string-hash32 (symbol->string x))]
          [(or (pair? x) (null? x)) (let ([n (length x)]) (array-hash n (l x) (#3%car l) (#3%cdr l)))]
          [(flonum? x) (number-hash x)]
          [(eq? x #t) 1]
          ;; inttypes.c janet_int64_hash: of the 64 bits, so equal boxes hash alike.
          [(jint? x) (let* ([v (jint-v x)] [v (if (> v #x7fffffffffffffff) (- v #x10000000000000000) v)])
                       (finalize (bitwise-arithmetic-shift-right v 3) (bitwise-and v 7)))]
          [else (identity-hash x)]))
  ;; struct.c janet_struct_end: computed when first asked for.
  (define (struct-hash s)
    (or (dict-hash s)
        (let* ([v (dict-data s)] [h (array-hash (#3%vector-length v) (i 0) (#3%vector-ref v i) (#3%fx+ i 1))]
               [p (dict-proto s)] [h (if p (int32 (fxlogand (#3%fx+ h (#3%fx* 2654435761 (struct-hash p))) #xffffffff)) h)])
          (jdict-hash-set! s h)
          h)))
  ;; What Janet hashes by address (tables, arrays, buffers, functions, fibers, abstracts) gets
  ;; the hash of a number handed out on first use, which a table keeps in its record and
  ;; anything else in a weak table. So the order of such keys is another than Janet's, whose own
  ;; changes from run to run, but the same in each run of a program.
  (define identity-hashes (make-weak-eq-hashtable))
  (define identity-lock (make-mutex))
  (define identity-next 0)
  (define (identity-hash x)
    (define (new!) (set! identity-next (fx+ identity-next 1)) (number-hash identity-next))
    (if (jdict? x)
        (or (dict-hash x)
            (with-mutex identity-lock (or (dict-hash x) (let ([h (new!)]) (jdict-hash-set! x h) h))))
        (with-mutex identity-lock
          (or (hashtable-ref identity-hashes x #f)
              (let ([h (new!)]) (hashtable-set! identity-hashes x h) h)))))
  ;; The equality of table keys: janet_equals, except that an abstract of a native module is itself only.
  (define (jkey=? a b)
    (or (eq? a b)
        (cond [(or (fixnum? a) (jkw? a) (symbol? a)) (and (eq? a 0) (eqv? b -0.0))]
              [(string? a) (and (string? b) (str=? a b))]
              [(jext? a) #f]
              [else (jequal? a b)])))
  (define (str=? a b)
    (let ([n (#3%string-length a)])
      (and (#3%fx= n (#3%string-length b))
           (let loop ([i 0]) (or (#3%fx= i n) (and (#3%char=? (#3%string-ref a i) (#3%string-ref b i)) (loop (#3%fx+ i 1))))))))

  ;; ---- dictionaries -------------------------------------------------------
  ;; Tables and structs are laid out as in Janet (table.c, struct.c, util.c janet_dict_find), so
  ;; the order of a walk is Janet's whatever happened to the table before or happens during it.
  ;; data: the slots, whose number is a power of two, as key, value, key, value... An empty slot
  ;; is nil, nil; one whose entry was removed is nil, #f. A key is looked for from slot
  ;; hash mod capacity on, up to an empty one. A removed entry's slot is not used again until the
  ;; table is laid out anew (rehash!).
  ;; kind: #f for a struct, #t for a table, a `weak` record for a weak table, a procedure for
  ;; root-env until something walks it (see fill-root!).
  ;; count: the entries. deleted: the removed ones' slots (of a struct being built: how many
  ;; entries were announced). proto: #f or a dictionary of the same type.
  ;; hash: a struct's hash or a table's identity hash, once computed, or #f.
  (define-record-type jdict
    (fields (mutable data) (mutable kind) (mutable count) (mutable deleted) (mutable proto) (mutable hash))
    (sealed #t) (nongenerative janet-dict))
  ;; Those fields of what is known to be a dictionary; data is the first, at 9.
  (define-syntax define-dict-fields
    (syntax-rules () [(_ (name at) ...) (begin (define-syntax name (syntax-rules () [(_ t) (#3%$object-ref 'scheme-object t at)])) ...)]))
  (define-dict-fields (dict-data 9) (dict-kind 17) (dict-count 25) (dict-deleted 33) (dict-proto 41) (dict-hash 49))
  (define (struct? x) (and (jdict? x) (not (dict-kind x))))
  (define (table? x) (and (jdict? x) (dict-kind x) #t))
  (define jstruct? struct?)
  (define jtable? table?)
  ;; The kind of a weak table. keys?: a key the collector may free is held through a weak pair,
  ;; and once dead it is a removed entry (sweep!). values?: the values are weak too, but only
  ;; across gccollect. swept: the number of collections when the table was last swept.
  (define-record-type weak (fields keys? values? (mutable swept)) (sealed #t))
  (define (weak-keyed? t) (let ([k (dict-kind t)]) (and (weak? k) (weak-keys? k))))
  (define (live-key p) (let ([k (car p)]) (if (bwp-object? k) jnil k)))
  ;; The key in the slot at i of t's data v, nil where there is none. Outside a table with weak
  ;; keys a pair is a tuple.
  (define-syntax slot-key
    (syntax-rules () [(_ t v i) (let ([x (#3%vector-ref v i)]) (if (and (pair? x) (weak-keyed? t)) (live-key x) x))]))
  (define-syntax slot-value (syntax-rules () [(_ v i) (#3%vector-ref v (#3%fx+ i 1))]))
  (define-syntax slot-value-set! (syntax-rules () [(_ v i x) (#3%vector-set! v (#3%fx+ i 1) x)]))
  (define empty-data (vector jnil jnil))   ; never written to: the first put of any table grows it
  (define (make-data n)   ; of at least n + 1 slots (util.c janet_tablen)
    (let ([slots (fxsll 1 (fxlength n))])
      (case slots
        [(1) empty-data]
        [(2) (vector jnil jnil jnil jnil)]
        [(4) (vector jnil jnil jnil jnil jnil jnil jnil jnil)]
        [else (make-vector (fx* 2 slots) jnil)])))
  (define (sized-table n) (make-jdict (make-data n) #t 0 0 #f #f))
  (define (new-table) (make-jdict empty-data #t 0 0 #f #f))
  ;; Janet numbers are all doubles, so 1 and 1.0 must name the same key.
  ;; An integral flonum key in [-2^53, 2^53] is the exact integer it equals (janetc keeps such
  ;; integers exact), so 2^53 reached by float arithmetic finds the key the literal 2^53 made.
  (define (jkey k) (if (and (flonum? k) (flinteger? k) (fl<= (flabs k) 9007199254740992.0)) (exact k) k))
  ;; The same as a dictionary has it: it keeps the -0.0 it was given, which is equal to 0.
  (define-syntax dict-key (syntax-rules () [(_ e) (let ([k e]) (if (and (flonum? k) (not (eqv? k -0.0))) (jkey k) k))]))
  ;; janet_table_put / janet_struct_put: nil and NaN keys are silently dropped.
  (define (ignored-key? k) (or (eq? k jnil) (and (flonum? k) (flnan? k))))
  ;; What janet_dict_find gives for the key k with the hash h in t's data v: the index of its
  ;; slot, or of the empty one that ends the search. More than half of the slots are empty.
  (define (find-slot t v k h)
    (define-syntax search
      (syntax-rules ()
        [(_ x same?)
         (let ([mask (#3%fx- (#3%vector-length v) 1)])
           (let loop ([i (home h mask)])
             (let ([x (#3%vector-ref v i)])
               (if (if (eq? x jnil) (eq? (slot-value v i) jnil) same?) i (loop (#3%fxlogand (#3%fx+ i 2) mask))))))]))
    (cond [(weak-keyed? t) (search x (let ([x (if (pair? x) (live-key x) x)]) (jkey=? x k)))]
          [(or (jkw? k) (and (fixnum? k) (not (eq? k 0)))) (search x (eq? x k))]
          [(string? k) (search x (and (string? x) (str=? x k)))]
          [(or (vector? k) (eq? k 0) (flonum? k) (pair? k) (null? k) (jint? k) (struct? k)) (search x (jkey=? x k))]
          [else (search x (eq? x k))]))
  (define-syntax home (syntax-rules () [(_ h mask) (#3%fxlogand (#3%fxsll h 1) mask)]))
  ;; For a keyword or a fixnum, which eq? decides: value with i the index of its slot, or absent.
  (define-syntax probe-eq
    (syntax-rules ()
      [(_ v k h i value absent)
       (let ([mask (#3%fx- (#3%vector-length v) 1)])
         (let loop ([i (home h mask)])
           (let ([x (#3%vector-ref v i)])
             (cond [(eq? x k) value]
                   [(and (eq? x jnil) (eq? (slot-value v i) jnil)) absent]
                   [else (loop (#3%fxlogand (#3%fx+ i 2) mask))]))))]))
  ;; The value of the key k in t itself, or dflt.
  (define (tref t k dflt)
    (define (search k)
      (if (eq? k jnil) dflt
          (let* ([v (dict-data t)] [i (find-slot t v k (janet-hash k))]) (if (eq? (#3%vector-ref v i) jnil) dflt (slot-value v i)))))
    (cond [(jkw? k) (let ([v (dict-data t)]) (probe-eq v k (jkw-hash k) i (slot-value v i) dflt))]
          [(fixnum? k) (let ([v (dict-data t)]) (probe-eq v k (fixnum-hash k) i (slot-value v i) (if (eq? k 0) (search k) dflt)))]
          [else (search (dict-key k))]))
  ;; The same in t or the nearest of its prototypes that has the key.
  (define (table-lookup t k dflt)
    (define-syntax along   ; (find t absent) for each
      (syntax-rules ()
        [(_ t next found)
         (let loop ([t t] [depth 1])
           (let-syntax ([next (syntax-rules ()
                                [(_) (let ([p (dict-proto t)]) (cond [(and p (#3%fx< depth max-proto-depth)) (loop p (#3%fx+ depth 1))]
                                                                   [(procedure? (dict-kind t)) ((dict-kind t) k dflt)]
                                                                   [else dflt]))])])
             found))]))
    (define (search k)
      (if (eq? k jnil) dflt
          (let ([h (janet-hash k)])
            (along t next (let* ([v (dict-data t)] [i (find-slot t v k h)]) (if (eq? (#3%vector-ref v i) jnil) (next) (slot-value v i)))))))
    (cond [(jkw? k) (let ([h (jkw-hash k)]) (along t next (let ([v (dict-data t)]) (probe-eq v k h i (slot-value v i) (next)))))]
          [(and (fixnum? k) (not (eq? k 0)))
           (let ([h (fixnum-hash k)]) (along t next (let ([v (dict-data t)]) (probe-eq v k h i (slot-value v i) (next)))))]
          [else (search (dict-key k))]))
  ;; The same in the environment t for a name, where an entry the root environment made itself
  ;; (root-entries) counts only in a table the program put it in.
  (define (jenv-ref t name)
    (let loop ([t t] [depth 0])
      (if (or (not t) (fx> depth max-proto-depth)) jnil
          (let ([e (tref t name jnil)])
            (if (or (eq? e jnil)
                    (and (eq? t $root-env) (jdict? e) (eq? (hashtable-ref made-entries e e) ($get e ($kw "value")))))
                (loop (jdict-proto t) (fx+ depth 1))
                e)))))
  (define max-proto-depth 200)   ; janet.h JANET_MAX_PROTO_DEPTH: tables may be their own prototypes
  (define missing (list 'missing))
  (define (thas? t k) (not (eq? (tref t k missing) missing)))
  ;; janet_table_put of a key that is not ignored and a value that is not nil.
  (define (tset! t k0 x)
    (define (search k h)
      (let* ([v (dict-data t)] [i (find-slot t v k h)])
        (if (eq? (#3%vector-ref v i) jnil) (add-entry! t v i k h x) (slot-value-set! v i x))))
    (sweep! t)
    (cond [(jkw? k0) (let ([v (dict-data t)] [h (jkw-hash k0)]) (probe-eq v k0 h i (slot-value-set! v i x) (add-entry! t v i k0 h x)))]
          [(and (fixnum? k0) (not (eq? k0 0)))
           (let ([v (dict-data t)] [h (fixnum-hash k0)]) (probe-eq v k0 h i (slot-value-set! v i x) (add-entry! t v i k0 h x)))]
          [else (let ([k (dict-key k0)]) (search k (janet-hash k)))]))
  ;; For a key that t has not, with i where the search in its data v ended.
  (define (add-entry! t v i k h x)
    (let* ([v2 (if (#3%fx> (#3%fxsll (#3%fx+ (dict-count t) (dict-deleted t) 1) 2) (#3%vector-length v)) (rehash! t v) v)]
           [i (if (eq? v2 v) i (find-slot t v2 k h))])
      ;; The value first, for a reader in another thread.
      (slot-value-set! v2 i x)
      (#3%vector-set! v2 i (if (weak-keyed? t) (weak-key k) k))
      (jdict-count-set! t (#3%fx+ (dict-count t) 1))))
  ;; janet_table_rehash, for one more than the entries t has. Gives the new data.
  (define (rehash! t old)
    (let* ([new (make-data (fx+ (fx* 2 (dict-count t)) 2))] [mask (#3%fx- (#3%vector-length new) 1)] [n (#3%vector-length old)])
      (let loop ([i 0])
        (when (#3%fx< i n)
          (let ([k (slot-key t old i)])
            (unless (eq? k jnil)
              (let place ([j (home (if (fixnum? k) (fixnum-hash k) (janet-hash k)) mask)])
                (if (eq? (#3%vector-ref new j) jnil)
                    (begin (#3%vector-set! new j (#3%vector-ref old i)) (slot-value-set! new j (slot-value old i)))
                    (place (#3%fxlogand (#3%fx+ j 2) mask))))))
          (loop (#3%fx+ i 2))))
      (jdict-deleted-set! t 0)
      (jdict-data-set! t new)
      new))
  ;; janet_table_put.
  (define (table-put! t k x)
    (cond [(ignored-key? k) (void)] [(eq? x jnil) (tdelete! t k)] [else (tset! t k x)]))
  (define (tdelete! t k0)
    (let ([k (dict-key k0)])
      (sweep! t)
      (let* ([v (dict-data t)] [i (find-slot t v k (janet-hash k))])
        (unless (eq? (#3%vector-ref v i) jnil) (remove-slot! t v i)))))
  (define (remove-slot! t v i)
    (#3%vector-set! v i jnil)
    (slot-value-set! v i #f)
    (jdict-count-set! t (#3%fx- (dict-count t) 1))
    (jdict-deleted-set! t (#3%fx+ (dict-deleted t) 1)))
  ;; gc.c janet_sweep: the entries of a weak table whose key died, removed when it is next used.
  (define-syntax sweep!
    (syntax-rules () [(_ t) (unless (eq? (dict-kind t) #t) (sweep-dead! t))]))
  ;; The same before a walk of all of t's entries, which root-env makes for it.
  (define-syntax complete!
    (syntax-rules () [(_ t) (unless (eq? (dict-kind t) #t) (let ([w (dict-kind t)]) (if (procedure? w) (w) (sweep-dead! t))))]))
  (define (sweep-dead! t)
    (let ([w (dict-kind t)])
      (when (and (weak? w) (weak-keys? w) (not (eqv? (weak-swept w) (collections))))
        (weak-swept-set! w (collections))
        (let ([v (dict-data t)])
          (do ([i 0 (fx+ i 2)]) ((fx= i (vector-length v)))
            (when (and (pair? (vector-ref v i)) (bwp-object? (car (vector-ref v i)))) (remove-slot! t v i)))))))
  (define (weak-key k) (if (and (weakable? k) (not (jkw? k))) (weak-cons k '()) k))
  (define (dict-size t) (complete! t) (dict-count t))
  (define (dict-clear! t)
    (vector-fill! (dict-data t) jnil)
    (when (procedure? (dict-kind t)) (jdict-kind-set! t #t))
    (jdict-count-set! t 0)
    (jdict-deleted-set! t 0))
  ;; janet_table_clone: the same slots, in an ordinary table even for a weak one.
  (define (dict-clone t)
    (complete! t)
    (let ([v (vector-copy (dict-data t))])
      (when (weak-keyed? t)
        (do ([i 0 (fx+ i 2)]) ((fx= i (vector-length v))) (vector-set! v i (slot-key t v i))))
      (make-jdict v #t (dict-count t) (dict-deleted t) (dict-proto t) #f)))
  ;; A struct is built as struct.c does it, from the number of entries announced (in deleted),
  ;; by Robin Hood probing with ties broken by hash and then janet_compare.
  (define (struct-begin n) (make-jdict (make-data (fx* 2 n)) #f 0 n #f #f))
  (define (struct-put! s k0 x0 replace?)
    (unless (or (ignored-key? k0) (eq? x0 jnil) (fx= (dict-count s) (dict-deleted s)))
      (let* ([v (dict-data s)] [mask (#3%fx- (#3%vector-length v) 1)] [k (dict-key k0)] [h (janet-hash k)])
        (let place ([k k] [x x0] [h h] [i (home h mask)] [dist 0])
          (let ([o (#3%vector-ref v i)] [next (#3%fxlogand (#3%fx+ i 2) mask)])
            (if (eq? o jnil)
                (begin (#3%vector-set! v i k) (slot-value-set! v i x) (jdict-count-set! s (#3%fx+ (dict-count s) 1)))
                (let* ([oh (janet-hash o)] [odist (#3%fxlogand (#3%fx- i (home oh mask)) mask)]
                       [c (if (#3%fx= dist odist) (if (#3%fx= h oh) (jcompare k o) (#3%fx- h oh)) (#3%fx- dist odist))])
                  (cond [(#3%fx> c 0)
                         (let ([ox (slot-value v i)])
                           (#3%vector-set! v i k)
                           (slot-value-set! v i x)
                           (place o ox oh next (#3%fx+ odist 2)))]
                        [(#3%fx< c 0) (place k x h next (#3%fx+ dist 2))]
                        [replace? (slot-value-set! v i x)]))))))))
  (define (struct-end s)
    (let ([s (if (fx= (dict-count s) (dict-deleted s)) s
                 (let ([s2 (struct-begin (dict-count s))]) (dict-each s (lambda (k x) (struct-put! s2 k x #t))) s2))])
      (jdict-deleted-set! s 0)
      s))
  ;; f on each entry of t in order, for an f that does not change t.
  (define (dict-each t f) (complete! t) (made-each t f))
  ;; The same, of root-env only for the entries made so far.
  (define (made-each t f)
    (let* ([v (dict-data t)] [n (#3%vector-length v)])
      (let loop ([i 0])
        (when (#3%fx< i n)
          (let ([k (slot-key t v i)]) (unless (eq? k jnil) (f k (slot-value v i))))
          (loop (#3%fx+ i 2))))))
  ;; The same for any f, as a loop on janet_next goes: on from the slot of the entry last given,
  ;; or where a search for its key ends if it is no longer there.
  (define (each-entry t f)
    (complete! t)
    (let loop ([v (dict-data t)] [i 0])
      (when (#3%fx< i (#3%vector-length v))
        (let ([k (slot-key t v i)])
          (if (eq? k jnil)
              (loop v (#3%fx+ i 2))
              (begin
                (f k (slot-value v i))
                (let ([now (dict-data t)])
                  (if (and (eq? now v) (eq? (slot-key t v i) k))
                      (loop v (#3%fx+ i 2))
                      (loop now (#3%fx+ (find-slot t now k (janet-hash k)) 2))))))))))
  ;; janet_next: the key after k0, or the first for nil; nil at the end.
  (define (dict-next t k0)
    (complete! t)
    (let* ([v (dict-data t)] [k (dict-key k0)])
      (let loop ([i (if (eq? k jnil) 0 (#3%fx+ (find-slot t v k (janet-hash k)) 2))])
        (if (#3%fx< i (#3%vector-length v))
            (let ([k (slot-key t v i)]) (if (eq? k jnil) (loop (#3%fx+ i 2)) k))
            jnil))))
  ;; The keys and the values, in order.
  (define (dict-list t f) (let ([acc '()]) (dict-each t (lambda (k x) (set! acc (cons (f k x) acc)))) (reverse! acc)))
  (define (dict-keys t) (dict-list t (lambda (k x) k)))
  (define (dict-values t) (dict-list t (lambda (k x) x)))
  ;; Key, value, key, value...
  (define (dict-kvs t) (let ([acc '()]) (dict-each t (lambda (k x) (set! acc (cons* x k acc)))) (reverse! acc)))
  ;; The whole layout, as the data of an ordinary table, and a table t given such a layout.
  ;; Keys that hash otherwise here than where it is from are put again, in its order.
  (define (dict-slots t) (dict-data (dict-clone t)))
  (define (dict-load! t slots)
    (let* ([n (vector-length slots)] [exact? (slots-by-content? slots)] [v (make-vector n jnil)])
      (jdict-data-set! t v)
      (jdict-count-set! t 0)
      (jdict-deleted-set! t 0)
      (do ([i 0 (fx+ i 2)]) ((fx= i n))
        (let ([k (vector-ref slots i)] [x (slot-value slots i)])
          (cond [(not exact?) (table-put! t k x)]
                [(not (eq? k jnil)) (vector-set! v i (dict-key k)) (slot-value-set! v i x) (jdict-count-set! t (fx+ (dict-count t) 1))]
                [(not (eq? x jnil)) (slot-value-set! v i x) (jdict-deleted-set! t (fx+ (dict-deleted t) 1))])))))
  ;; Whether the hashes of a layout's keys follow from what they are, not from which object.
  (define (slots-by-content? slots)
    (define (all? l) (or (null? l) (and (by-content? (car l)) (all? (cdr l)))))
    (define (by-content? k)
      (cond [(vector? k) (all? (vector->list k))]
            [(or (pair? k) (null? k)) (all? k)]
            [(struct? k) (and (all? (dict-kvs k)) (or (not (dict-proto k)) (by-content? (dict-proto k))))]
            [else (or (string? k) (number? k) (jkw? k) (symbol? k) (boolean? k) (eq? k jnil) (jint? k))]))
    (let loop ([i 0]) (or (fx= i (vector-length slots)) (and (by-content? (vector-ref slots i)) (loop (fx+ i 2))))))
  (define (dict->struct t)
    (let ([s (struct-begin (dict-size t))]) (dict-each t (lambda (k x) (struct-put! s k x #t))) (struct-end s)))

  ;; ---- arrays & buffers ---------------------------------------------------
  (define-record-type jarray (fields (mutable data) (mutable count)) (sealed #t) (nongenerative janet-array))
  (define (list->jarray xs)
    (let ([v (list->vector xs)]) (make-jarray v (vector-length v))))
  (define (jarray-reserve! a n)
    (let ([d (jarray-data a)])
      (when (> n (vector-length d))
        (let ([nd (make-vector (max n (* 2 (vector-length d)) 4) jnil)])
          (do ([i 0 (fx+ i 1)]) ((fx= i (jarray-count a))) (vector-set! nd i (vector-ref d i)))
          (jarray-data-set! a nd)))))
  (define (jarray-push! a x)
    (let ([n (jarray-count a)])
      (jarray-reserve! a (fx+ n 1))
      (vector-set! (jarray-data a) n x)
      (jarray-count-set! a (fx+ n 1))))

  (define-record-type jbuffer (fields (mutable bytes) (mutable len)) (sealed #t) (nongenerative janet-buffer))
  ;; Buffers being matched by a PEG may not grow (Janet's JANET_BUFFER_FLAG_NO_REALLOC).
  (define pinned-buffers (make-weak-eq-hashtable))
  (define (check-unpinned buf)
    (when (hashtable-contains? pinned-buffers buf) (jfail "buffer cannot reallocate pinned memory")))
  (define (string->jbuffer s)
    (let ([b (s->bv s)]) (make-jbuffer b (bytevector-length b))))
  ;; Room for m more bytes; returns the bytevector to write into at jbuffer-len.
  (define (jbuffer-reserve! buf m)
    (let* ([n (jbuffer-len buf)] [need (fx+ n m)] [bs (jbuffer-bytes buf)])
      (if (fx> need (bytevector-length bs))
          (begin
            (check-unpinned buf)
            (let ([nb (make-bytevector (fxmax (fx* 2 need) 8) 0)])
              (bytevector-copy! bs 0 nb 0 n)
              (jbuffer-bytes-set! buf nb)
              nb))
          bs)))
  (define (jbuffer-append! buf bv)
    (let* ([m (bytevector-length bv)] [bs (jbuffer-reserve! buf m)] [n (jbuffer-len buf)])
      (bytevector-copy! bv 0 bs n m)
      (jbuffer-len-set! buf (fx+ n m))))
  (define (jbuffer-append-byte! buf byte)   ; byte's low 8 bits
    (let* ([bs (jbuffer-reserve! buf 1)] [n (jbuffer-len buf)])
      (bytevector-u8-set! bs n (fxlogand byte 255))
      (jbuffer-len-set! buf (fx+ n 1))))
  ;; jbuffer-append! of (s->bv s) without the intermediate bytevector.
  (define (jbuffer-append-string! buf s) (jbuffer-append-piece! buf s 0 (string-length s)))
  ;; Appends src's current contents; src may be buf itself.
  (define (jbuffer-append-buffer! buf src)
    (let* ([m (jbuffer-len src)] [bs (jbuffer-reserve! buf m)] [n (jbuffer-len buf)])
      (bytevector-copy! (jbuffer-bytes src) 0 bs n m)
      (jbuffer-len-set! buf (fx+ n m))))
  (define (jbuffer->string b) (text-piece (jbuffer-bytes b) 0 (jbuffer-len b)))
  ;; ---- byte texts ----
  ;; The string and PEG functions read a byte sequence where it is, without copying it: a text
  ;; is a string, or the bytevector of a buffer, whose length is then the buffer's.
  (define-syntax text-byte
    (syntax-rules ()
      [(_ t i) (let ([b t]) (if (string? b) (char->integer (string-ref b i)) (bytevector-u8-ref b i)))]))
  (define (text-piece t from to)
    (if (string? t)
        (substring t from to)
        (let* ([n (fx- to from)] [s (make-string n)]) (bytes->chars! t from s 0 n) s)))
  (define (jbuffer-append-piece! buf t from to)
    (let* ([m (fx- to from)] [bs (jbuffer-reserve! buf m)] [n (jbuffer-len buf)])
      (if (string? t) (chars->bytes! t from bs n m) (bytevector-copy! t from bs n m))
      (jbuffer-len-set! buf (fx+ n m))))

  ;; ---- errors ---------------------------------------------------------------
  (define-record-type jerror (fields payload) (nongenerative janet-error))
  (define (jerror-raise v) (raise (make-jerror v)))
  (define ($error v) (jerror-raise v))
  ;; The value a `try` handler sees: the raised Janet value, or a message for host conditions.
  (define (jerror-value c)
    (cond [(jerror? c) (jerror-payload c)]
          [(and (condition? c) (message-condition? c) (irritants-condition? c)
                (equal? (condition-message c) "incorrect number of arguments ~s to ~s")
                (let ([irr (condition-irritants c)]) (and (= (length irr) 2) (fixnum? (car irr)) (procedure? (cadr irr)))))
           ;; Chez 10 names the count; Chez 9.5's message has only the procedure.
           (arity-error-text (cadr (condition-irritants c)) (car (condition-irritants c)))]
          [(and (condition? c) (message-condition? c))
           (let ([msg (condition-message c)] [irr (if (irritants-condition? c) (condition-irritants c) '())])
             (string-append
               (if (and (who-condition? c) (condition-who c)) (format "~a: " (condition-who c)) "")
               ;; Chez messages are format strings over their irritants; fall back if they are not.
               (guard (_ [#t (format "~a ~s" msg irr)]) (apply format msg irr))))]
          [else c]))
  ;; Chez 9.5 reports a wrong argument count as "incorrect number of arguments to ~s", though
  ;; its C error path (schsig.c handle_call_error) hands $c-error the count: (4 count proc arg1).
  ;; Chez 10 names it; on 9.x, wrap $c-error once so that condition matches Chez 10's and
  ;; jerror-value gives vm.c's message. Calls themselves cost nothing more.
  (define (install-arity-count-error!)
    (let-values ([(major minor sub) (scheme-version-number)])
      (when (< major 10)
        (let ([old (#%$top-level-value '$c-error)])
          (#%$set-top-level-value! '$c-error
            (lambda (arg . rest)
              (if (and (pair? arg) (eqv? (car arg) 4) (list? arg) (fx>= (length arg) 3)
                       (fixnum? (cadr arg)) (procedure? (caddr arg)))
                  (#%$oops #f "incorrect number of arguments ~s to ~s" (cadr arg) (caddr arg))
                  (apply old arg rest))))))))
  (define arity-count-error-installed (begin (install-arity-count-error!) #t))
  (define (jfail fmt . args) (jerror-raise (apply format fmt args)))
  ;; ---- sandbox (corelib.c janet_core_sandbox, vm.c janet_sandbox_assert) ----------
  ;; The JANET_SANDBOX_* bits of janet.h. Flags only accumulate; a denied capability raises
  ;; "operation forbidden by sandbox" from each function Janet checks.
  (define sb-sandbox 1) (define sb-subprocess 2) (define sb-net-connect 4) (define sb-net-listen 8)
  (define sb-ffi-define 16) (define sb-fs-write 32) (define sb-fs-read 64) (define sb-hrtime 128)
  (define sb-env 256) (define sb-modules 512) (define sb-fs-temp 1024) (define sb-ffi-use 2048)
  (define sb-ffi-jit 4096) (define sb-signal 8192) (define sb-chroot 16384) (define sb-compile 32768)
  (define sb-asm 65536) (define sb-threads 131072) (define sb-unmarshal 262144) (define sb-exit 524288)
  (define sb-locale 1048576)
  (define sb-fs (logor sb-fs-write sb-fs-read sb-fs-temp))
  (define sandbox-options
    `(("all" . #xffffffff) ("asm" . ,sb-asm) ("chroot" . ,sb-chroot) ("compile" . ,sb-compile)
      ("env" . ,sb-env) ("exit" . ,sb-exit) ("ffi" . ,(logor sb-ffi-define sb-ffi-use sb-ffi-jit))
      ("ffi-define" . ,sb-ffi-define) ("ffi-jit" . ,sb-ffi-jit) ("ffi-use" . ,sb-ffi-use)
      ("fs" . ,sb-fs) ("fs-read" . ,sb-fs-read) ("fs-temp" . ,sb-fs-temp) ("fs-write" . ,sb-fs-write)
      ("hrtime" . ,sb-hrtime) ("locale" . ,sb-locale) ("modules" . ,sb-modules)
      ("net" . ,(logor sb-net-connect sb-net-listen)) ("net-connect" . ,sb-net-connect)
      ("net-listen" . ,sb-net-listen) ("sandbox" . ,sb-sandbox) ("signal" . ,sb-signal)
      ("subprocess" . ,sb-subprocess) ("threads" . ,sb-threads) ("unmarshal" . ,sb-unmarshal)))
  (define sandbox-flags 0)
  (define (sandbox-assert bits)
    (unless (fx= 0 (logand bits sandbox-flags)) (jfail "operation forbidden by sandbox")))
  ;; io.c checkflags: the first mode character, then each '+'.
  (define (file-mode-sandbox m)
    (when (> (string-length m) 0)
      (case (string-ref m 0)
        [(#\w) (sandbox-assert sb-fs-write)] [(#\a) (sandbox-assert sb-fs)] [(#\r) (sandbox-assert sb-fs-read)]
        [else (void)])
      (when (memv #\+ (string->list m)) (sandbox-assert sb-fs-write))))

  ;; ---- C functions ----------------------------------------------------------
  ;; Janet's C functions check the argument count first (janet_arity, janet_fixarity), then
  ;; each argument in turn (capi.c's getters), before they do anything. (define-cfun ($name .
  ;; formals) (lo hi type ...) body ...), or (define-cfun $name (lo hi type ...) proc), puts
  ;; those checks around the function: hi is #f when any number of arguments is taken, and a
  ;; type is a getter below, (? type) for an optional argument that may be nil, or (* type)
  ;; for every argument from there on. A slice function, (first lo hi type), reads argument 0
  ;; before janet_getslice counts the arguments.
  (define (slot-fail i what x) (jfail "bad slot #~a, expected ~a, got ~a" i what ($describe x)))
  (define (cfun-arity-fail lo hi n)
    (cond [(eqv? lo hi) (jfail "arity mismatch, expected ~a, got ~a" lo n)]
          [(< n lo) (jfail "arity mismatch, expected at least ~a, got ~a" lo n)]
          [else (jfail "arity mismatch, expected at most ~a, got ~a" hi n)]))
  (meta define (getter-name type)   ; T's getter is arg:T
    (datum->syntax type (string->symbol (string-append "arg:" (symbol->string (syntax->datum type))))))
  (define-syntax define-getter
    (lambda (stx)
      (syntax-case stx ()
        [(_ (type x) what ok?)
         (with-syntax ([name (getter-name #'type)]) #'(define (name i x) (unless ok? (slot-fail i what x))))])))
  (define (byte-seq? x) (or (string? x) (jbuffer? x) (symbol? x) (jkw? x)))
  (define (indexed-seq? x) (or (jarray? x) (vector? x) (pair? x) (null? x)))
  (define-getter (number x) "number" (number? x))
  (define-getter (int x) "32 bit signed integer"
    (let ([x (z0 x)]) (and (fixnum? x) (fx<= -2147483648 x 2147483647))))
  (define-getter (boolean x) "boolean" (boolean? x))
  (define-getter (nat x) "non-negative 32 bit signed integer"
    (let ([x (z0 x)]) (and (fixnum? x) (fx<= 0 x 2147483647))))
  (define-getter (string x) "string" (string? x))
  (define-getter (keyword x) "keyword" (jkw? x))
  (define-getter (bytes x) "string, symbol, keyword or buffer" (byte-seq? x))
  (define-getter (indexed x) "array or tuple" (indexed-seq? x))
  (define-getter (bytes-or-indexed x) "string, symbol, keyword, array, tuple or buffer" (or (byte-seq? x) (indexed-seq? x)))
  (define-getter (array x) "array" (jarray? x))
  (define-getter (tuple x) "tuple" ($tuple? x))
  (define-getter (table x) "table" (table? x))
  (define-getter (keyword-or-table x) "table" (or (jkw? x) (table? x)))
  (define-getter (dictionary x) "table or struct" (jdict? x))
  (define-getter (size x) "size" (let ([x (z0 x)]) (and (fixnum? x) (fx>= x 0))))
  (define-getter (struct x) "struct" (struct? x))
  (define-getter (buffer x) "buffer" (jbuffer? x))
  (define-getter (function x) "function" (and (procedure? x) (not ($cfunction? x))))
  (define-getter (fiber x) "fiber" (jfiber? x))
  (define-getter (file x) "core/file" (jfile? x))
  (define-getter (stream x) "core/stream" (or (jstream? x) (jsock? x)))
  (define-getter (proc x) "core/process" (jproc? x))
  (define-getter (rng x) "core/rng" (jrng? x))
  (define-getter (parser x) "core/parser" (jparser? x))
  (define-syntax check-arg
    (lambda (stx)
      (syntax-case stx ()
        [(_ (opt type) i x) #'(unless (eq? x jnil) (check-arg type i x))]
        [(_ type i x)
         (if (eq? (syntax->datum #'type) 'any) #'(void) (with-syntax ([get (getter-name #'type)]) #'(get i x)))])))
  ;; The function f, a C function that needs what the sandbox bits forbid. In a box, so
  ;; that Chez does not inline it and its code is there once.
  (define sandboxed (box (lambda (bits f) (lambda args (sandbox-assert bits) (apply f args)))))
  (define-syntax define-cfun
    (lambda (stx)
      (define (split types)   ; the types before a (* type), and its type or #f
        (let loop ([ts types] [acc '()])
          (syntax-case ts ()
            [() (values (reverse acc) #f)]
            [((star t)) (and (identifier? #'star) (eq? (syntax->datum #'star) '*)) (values (reverse acc) #'t)]
            [(t . r) (loop #'r (cons #'t acc))])))
      (define (checks types vars i)
        (if (or (null? types) (null? vars)) '()
            (cons #`(check-arg #,(car types) #,i #,(car vars)) (checks (cdr types) (cdr vars) (fx+ i 1)))))
      ;; What f gets for vars: an int or nat as an exact integer.
      (define (values-of types vars)
        (define (int-type? t)
          (syntax-case t () [(o type) (int-type? #'type)] [type (memq (syntax->datum #'type) '(int nat))]))
        (if (or (null? types) (null? vars)) vars
            (cons (if (int-type? (car types)) #`(z0 #,(car vars)) (car vars)) (values-of (cdr types) (cdr vars)))))
      (define (clause types n f)
        (with-syntax ([(v ...) (generate-temporaries (iota n))])
          #`[(v ...) #,@(checks types #'(v ...) 0) (#,f #,@(values-of types #'(v ...)))]))
      (define (upto lo hi types f) (map (lambda (n) (clause types n f)) (map (lambda (k) (fx+ lo k)) (iota (fx- hi lo)))))
      (syntax-case stx ()
        ;; The C functions check the sandbox before their arguments.
        [(_ (name . formals) sig (assert bits) body ...)
         (and (identifier? #'assert) (eq? (syntax->datum #'assert) 'sandbox-assert))
         #'(begin (define-cfun checked sig (lambda formals body ...))
                  (define name ((unbox sandboxed) bits checked)))]
        [(_ (name . formals) sig body ...) #'(define-cfun name sig (lambda formals body ...))]
        [(_ name (first lo hi type) proc)
         (and (identifier? #'first) (eq? (syntax->datum #'first) 'first))
         (with-syntax ([(c ...) (upto (syntax->datum #'lo) (fx+ 1 (syntax->datum #'hi)) (list #'type) #'f)])
           #'(define name
               (let ([f proc])
                 (case-lambda
                   c ...
                   [() (cfun-arity-fail lo hi 0)]
                   [(x . rest) (check-arg type 0 x) (cfun-arity-fail lo hi (fx+ 1 (length rest)))]))))]
        [(_ name (lo hi type ...) proc)
         (syntax->datum #'hi)
         (with-syntax ([(c ...) (upto (syntax->datum #'lo) (fx+ 1 (syntax->datum #'hi)) #'(type ...) #'f)])
           #'(define name
               (let ([f proc]) (case-lambda c ... [rest (cfun-arity-fail lo hi (length rest))]))))]
        [(_ name (lo hi type ...) proc)
         (let-values ([(types star) (split #'(type ...))] [(least) (syntax->datum #'lo)])
           (let ([k (max least (length types))])
             (with-syntax ([(c ...) (upto least k types #'f)]
                           [(v ...) (generate-temporaries (iota k))])
               (with-syntax ([(check ...) (checks types #'(v ...) 0)] [(value ...) (values-of types #'(v ...))]
                             [(starred ...) (if star
                                                (list #`(let loop ([xs rest] [i #,k])
                                                          (unless (null? xs)
                                                            (let ([x (car xs)]) (check-arg #,star i x))
                                                            (loop (cdr xs) (fx+ i 1)))))
                                                '())])
                 #'(define name
                     (let ([f proc])
                       (case-lambda
                         c ...
                         [(v ... . rest) check ... starred ... (apply f value ... rest)]
                         [rest (cfun-arity-fail lo hi (length rest))])))))))])))

  ;; ---- numbers --------------------------------------------------------------
  (define-syntax jnorm
    (syntax-rules ()
      [(_ e) (let ([r e])
               (if (and (fixnum? r) (fx<= -9007199254740992 r 9007199254740992)) r (norm-slow r)))]))
  ;; Exact multiplication, normalized as jnorm, with C's double sign rule: a zero product with
  ;; a negative factor is -0.0. Operands are exact integers.
  (define-syntax jmul
    (syntax-rules ()
      [(_ x y) (let* ([a x] [b y] [r (* a b)])
                 (if (and (fixnum? r) (fx<= -9007199254740992 r 9007199254740992) (not (eq? r 0)))
                     r
                     (if (eq? r 0) (if (or (< a 0) (< b 0)) -0.0 0) (norm-slow r))))]))
  (define (norm-slow r)
    (if (and (exact? r) (integer? r) (> (abs r) 9007199254740992)) (inexact r) r))
  ;; who is an argument slot (janet_getnumber's error) or a function name.
  (define (num-check who x)
    (unless (number? x)
      (if (fixnum? who)
          (jfail "bad slot #~a, expected number, got ~a" who ($describe x))
          (jfail "~a: expected number, got ~a" who ($describe x)))))
  ;; Arithmetic on anything but two numbers dispatches as vm.c janet_binop_call: the left
  ;; operand's method `lname`, else the right operand's `rname` called as (rname rhs lhs).
  (define (method-lookup x name)
    (cond [(jint? x) (int-method x name)]
          [(jdict? x) (let ([m ($get x ($kw name))]) (and (not (eq? m jnil)) m))]
          [else #f]))
  (define (binop-call lname rname a b)
    (cond [(method-lookup a lname) => (lambda (m) ($call m a b))]
          [(method-lookup b rname) => (lambda (m) ($call m b a))]
          [else (jfail "could not find method :~a for ~a or :~a for ~a" lname ($describe a) rname ($describe b))]))
  ;; vm.c vm_binop_immediate on an operand that is no number (janet_mcall).
  (define ($arith-imm name a b)
    (cond [(method-lookup a name) => (lambda (m) ($call m a b))]
          [else (jfail "could not find method :~a for ~a" name ($describe a))]))
  (define (binop lname op)
    (lambda (a b) (if (and (number? a) (number? b)) (op a b) (binop-call lname (string-append "r" lname) a b))))
  (define (fold-num who op id)
    (let ([op (binop (symbol->string who) op)])
      (case-lambda
        [() id]
        [(a) (op id a)]
        [(a b) (op a b)]
        [(a . rest) (fold-left op a rest)])))
  ;; The double operation for a flonum operand. A -0.0 with an exact integer gives an exact
  ;; integer result (or -0.0), which goes back to the exact representation so that one -0.0
  ;; does not turn later integer arithmetic into flonum arithmetic.
  (define-syntax fl-op
    (syntax-rules ()
      [(_ flprim a b) (let ([r (flprim (inexact a) (inexact b))])
                        (if (or (and (eqv? a -0.0) (exact? b)) (and (eqv? b -0.0) (exact? a))) (jnum r) r))]))
  ;; (flprim a b) when one operand is a flonum and the other a flonum or fixnum, neither a zero
  ;; flonum (see fl-op); else e.
  (define-syntax fl-fast
    (syntax-rules ()
      [(_ flprim a b e)
       (cond [(flonum? a)
              (cond [(flonum? b) (flprim a b)]
                    [(and (fixnum? b) (not (fl= a 0.0))) (flprim a (fixnum->flonum b))]
                    [else e])]
             [(and (flonum? b) (fixnum? a) (not (fl= b 0.0))) (flprim (fixnum->flonum a) b)]
             [else e])]))
  ;; Two or three fixnums (the common shapes of (+ a b c)) skip the fold and method dispatch.
  (define-syntax define-fx-fold
    (syntax-rules ()
      [(_ name who prim flprim id)
       (define name
         (let ([f (fold-num 'who (lambda (a b) (if (or (flonum? a) (flonum? b)) (fl-op flprim a b) (jnorm (prim a b)))) id)])
           (case-lambda
             [(a b) (if (and (fixnum? a) (fixnum? b)) (jnorm (prim a b)) (fl-fast flprim a b (f a b)))]
             [(a b c) (if (and (fixnum? a) (fixnum? b) (fixnum? c))
                          (let ([ab (jnorm (prim a b))]) (if (fixnum? ab) (jnorm (prim ab c)) (f ab c)))
                          (name (name a b) c))]
             [args (apply f args)])))]))
  ;; Janet computes in doubles: with a flonum operand both go through the flonum operation,
  ;; so (* 0 inf) is NaN and (+ 0 -0.0) is +0 as in C, where Scheme's exact 0 would absorb.
  (define $+
    (let ([add (let () (define-fx-fold add + + fl+ 0) add)])
      ;; A fixnum plus -0.0 is the fixnum (x + -0.0 is x, and 0 + -0.0 is +0).
      (case-lambda
        [(a b) (cond [(and (fixnum? a) (fixnum? b)) (jnorm (+ a b))]
                     [(and (flonum? a) (flonum? b)) (fl+ a b)]
                     [(and (eqv? b -0.0) (fixnum? a)) a]
                     [(and (eqv? a -0.0) (fixnum? b)) b]
                     [else (add a b)])]
        [(a b c) (add a b c)]
        [args (apply add args)])))
  (define-fx-fold $* * jmul fl* 1)
  ;; The compiler turns (- x) into x times -1 (cfuns.c opreduce), which keeps a NaN's sign.
  (define $-
    (let ([sub (fold-num '- (lambda (a b) (if (or (flonum? a) (flonum? b)) (fl-op fl- a b) (jnorm (- a b)))) 0)])
      ;; MULTIPLY_IMMEDIATE goes to janet_mcall, which names only the operand's :* method.
      (case-lambda [() 0]
                   [(a) (cond [(flonum? a) (fl* a -1.0)] [(eqv? a 0) -0.0] [(number? a) (- a)]
                              [(method-lookup a "*") => (lambda (m) ($call m a -1))]
                              [else (jfail "could not find method :* for ~a" ($describe a))])]
                   [(a b) (if (and (fixnum? a) (fixnum? b)) (jnorm (- a b)) (fl-fast fl- a b (sub a b)))]
                   [(a . rest) (apply sub a rest)])))
  ;; The value of - (corelib.c templatize_varop): (- x) is (- 0 x). Registered as -.
  (define jminus-fn (case-lambda [() 0] [(a) ($- 0 a)] [args (apply $- args)]))
  (define div2
    (binop "/"
      (lambda (a b)
        (cond [(and (fixnum? a) (fixnum? b) (not (fx= b 0)) (not (fx= a 0)))
               ;; Both are doubles exactly, so dividing them as doubles rounds their quotient once.
               (if (fx= (fxremainder a b) 0) (fxquotient a b) (fl/ (fixnum->flonum a) (fixnum->flonum b)))]
              [(or (flonum? a) (flonum? b)) (fl/ (inexact a) (inexact b))]
              [(and (exact? b) (zero? b)) (/ (inexact a) 0.0)]
              [(and (eqv? a 0) (< b 0)) -0.0]
              [else (let ([r (/ a b)]) (if (and (exact? r) (not (integer? r))) (inexact r) r))]))))
  (define $/
    (case-lambda [() 1] [(a) (div2 1 a)] [(a b) (div2 a b)] [(a . rest) (fold-left div2 a rest)]))
  ;; templatize_varop (corelib.c): no arguments give `nullary`, one argument x gives
  ;; (op unary x), more fold op from the left.
  (define (varop nullary unary op)
    (case-lambda [() nullary] [(x) (op unary x)] [(x . rest) (fold-left op x rest)]))
  ;; JOP_REMAINDER is C fmod; JOP_MODULO is x - y*floor(x/y), and x when y is 0.
  (define rem2
    (binop "%"
      (lambda (a b)
        (if (and (exact? a) (exact? b) (not (zero? b))) (rem-sign a (remainder a b))
            (c-fmod* (inexact a) (inexact b))))))
  ;; fmod's zero result takes the dividend's sign.
  (define-syntax rem-sign
    (syntax-rules () [(_ a e) (let ([r e]) (if (and (< a 0) (eq? r 0)) -0.0 r))]))
  ;; C's fmod on x86-64 glibc: a NaN operand is returned, a new NaN (x infinite or y zero) is
  ;; the default -nan, and a finite x is its own remainder by an infinity.
  (define (c-fmod* x y)
    (cond [(flnan? x) x] [(flnan? y) y]
          [(or (flinfinite? x) (fl= y 0.0)) (fl/ 0.0 0.0)]
          [(flinfinite? y) x]
          [else (c-fmod x y)]))
  (define mod2
    (binop "mod"
      (lambda (a b)
        (cond [(zero? b) a]
              [(and (exact? a) (exact? b) (< (abs a) 2251799813685248)) (modulo a b)]
              [else (let ([x (inexact a)] [y (inexact b)]) (jnum (fl- x (fl* y (flfloor (fl/ x y))))))]))))
  ;; vm.c computes floor(x / y) in doubles; below 2^51 that equals the exact floor, but past
  ;; it the rounded quotient can cross an integer, so larger dividends use the doubles too.
  (define div-floor2
    (binop "div"
      (lambda (a b)
        (if (and (exact? a) (exact? b) (not (zero? b)) (< (abs a) 2251799813685248))
            ;; 0 over a negative divisor is floor(-0.0), negative zero.
            (if (and (eqv? a 0) (< b 0)) -0.0 (jnorm (floor (/ a b))))
            (jnum (flfloor (fl/ (inexact a) (inexact b))))))))
  ;; Two fixnums with a nonzero divisor stay fixnums in Janet's integer range; they skip the fold
  ;; and method dispatch.
  (define $%
    (let ([f (varop 0 1 rem2)])
      (case-lambda
        [(a b) (if (and (fixnum? a) (fixnum? b) (not (fx= b 0))) (rem-sign a (fxremainder a b)) (rem2 a b))]
        [args (apply f args)])))
  (define $mod
    (let ([f (varop 0 1 mod2)])
      (case-lambda
        [(a b) (if (and (fixnum? a) (fixnum? b) (not (fx= b 0)) (fx< (fxabs a) 2251799813685248)) (fxmodulo a b) (mod2 a b))]
        [args (apply f args)])))
  ;; 0 over a negative divisor is negative zero (div-floor2).
  (define $div
    (let ([f (varop 1 1 div-floor2)])
      (case-lambda
        [(a b) (if (and (fixnum? a) (fixnum? b) (not (fx= b 0)) (fx< -2251799813685248 a 2251799813685248) (not (fx= a 0)))
                   (let* ([q (fxquotient a b)] [r (fx- a (fx* q b))])
                     (if (or (fx= r 0) (eq? (fx< r 0) (fx< b 0))) q (fx- q 1)))
                   (div-floor2 a b))]
        [args (apply f args)])))
  ;; Bit operations work on 32-bit integers as Janet's VM does (_vm_bitop): the left operand
  ;; must fit the operation's integer type, the right a signed 32-bit integer; results wrap.
  ;; Shift counts are taken modulo 32, as x86 does for C's otherwise undefined large shifts.
  ;; Other operands go to their methods; brushift uses ">>" like the VM's stringified op.
  (define (int-in? x lo hi) (and (number? x) (integer? x) (<= lo x hi)))
  (define (wrap32 n) (let ([m (bitwise-and n #xffffffff)]) (if (>= m #x80000000) (- m #x100000000) m)))
  (define (bitop name f unsigned?)
    (binop name
      (lambda (a b)
        (unless (if unsigned? (int-in? a 0 #xffffffff) (int-in? a -2147483648 2147483647))
          (jfail "value ~a out of range for 32-bit ~a integers" ($describe a) (if unsigned? "unsigned" "signed")))
        (unless (int-in? b -2147483648 2147483647)
          (jfail "rhs must be valid 32-bit signed integer, got ~a" ($describe b)))
        (f (exact a) (exact b)))))
  ;; op is the operation on two fixnums in range; everything else goes through bitop.
  (define-syntax define-bitop
    (syntax-rules ()
      [(_ name method nullary unary lo hi unsigned? op)
       (define name
         (let* ([slow (bitop method op unsigned?)] [f (varop nullary unary slow)])
           (case-lambda
             [(a b) (if (and (fixnum? a) (fixnum? b) (fx<= lo a hi) (fx<= -2147483648 b 2147483647)) (op a b) (slow a b))]
             [args (apply f args)])))]))
  (define-bitop $band "&" -1 -1 -2147483648 2147483647 #f fxlogand)
  (define-bitop $bor "|" 0 0 -2147483648 2147483647 #f fxlogor)
  (define-bitop $bxor "^" 0 0 -2147483648 2147483647 #f fxlogxor)
  ;; The bits that a shift moves out of the low 32 are dropped first, so a fixnum holds the rest.
  (define-bitop $blshift "<<" 1 1 -2147483648 2147483647 #f
    (lambda (a b)
      (let* ([k (fxlogand b 31)] [r (fxsll (fxlogand a (fxsrl #xffffffff k)) k)])
        (if (fx>= r #x80000000) (fx- r #x100000000) r))))
  (define-bitop $brshift ">>" 1 1 -2147483648 2147483647 #f (lambda (a b) (fxsra a (fxlogand b 31))))
  (define-bitop $brushift ">>" 1 1 0 #xffffffff #t (lambda (a b) (fxsra a (fxlogand b 31))))
  ;; janet_unary_call("~", x) for non-numbers.
  (define ($bnot x)
    (cond [(number? x) (wrap32 (bitwise-not (exact (truncate x))))]
          [(method-lookup x "~") => (lambda (m) ($call m x))]
          [else (jfail "could not find method :~~ for ~a" ($describe x))]))

  ;; ---- 64-bit integers: a port of inttypes.c ---------------------------------
  ;; int/s64 and int/u64 box an exact integer, kept in [-2^63, 2^63) or [0, 2^64). Their
  ;; operations compute exactly and wrap to 64 bits, which is the two's complement arithmetic
  ;; inttypes.c performs on uint64_t. The boxes are values: equal? and equal-hash (hence
  ;; table keys) compare type and value, as janet_equals and janet_hash do. C leaves shifts by
  ;; 64 or more undefined; counts here are taken modulo 64, as x86-64 and arm64 do. Between
  ;; the two types, janet_compare orders by type pointer; core/s64 is put first here.
  (define-record-type jint (fields kind v) (sealed #t) (nongenerative janet-int64))
  (define jint-equal-set! (record-type-equal-procedure (record-type-descriptor jint)
    (lambda (a b eql?) (and (eq? (jint-kind a) (jint-kind b)) (= (jint-v a) (jint-v b))))))
  (define jint-hash-set! (record-type-hash-procedure (record-type-descriptor jint)
    (lambda (a hash) (+ (hash (jint-v a)) (if (eq? (jint-kind a) 's64) 0 1)))))
  (define two64 #x10000000000000000)
  (define int64-min (- #x8000000000000000))
  (define (wrap-u64 n) (bitwise-and n #xffffffffffffffff))
  (define (wrap-s64 n) (let ([m (wrap-u64 n)]) (if (>= m #x8000000000000000) (- m two64) m)))
  (define (wrap-int kind n) (if (eq? kind 's64) (wrap-s64 n) (wrap-u64 n)))
  (define (new-int kind n) (make-jint kind (wrap-int kind n)))
  ;; strtod.c scan_uint64: [-+], then 0x, DrR or DDrR, digits with `_` after the first.
  ;; Returns the signed magnitude, or #f.
  (define (scan-int-magnitude s)
    (let ([n (string-length s)])
      (call/cc
        (lambda (k)
          (define (bad) (k #f))
          (when (or (= n 0) (> n 1000)) (bad))
          (let* ([c0 (string-ref s 0)]
                 [neg (char=? c0 #\-)]
                 [i (if (memv c0 '(#\- #\+)) 1 0)]
                 [dig? (lambda (j) (and (< j n) (char<=? #\0 (string-ref s j) #\9)))]
                 [dv (lambda (j) (- (char->integer (string-ref s j)) 48))])
            (let-values ([(base i)
                          (cond [(and (< (+ i 1) n) (char=? (string-ref s i) #\0) (char=? (string-ref s (+ i 1)) #\x)) (values 16 (+ i 2))]
                                [(and (dig? i) (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\r)) (values (dv i) (+ i 2))]
                                [(and (dig? i) (dig? (+ i 1)) (< (+ i 2) n) (char=? (string-ref s (+ i 2)) #\r))
                                 (let ([b (+ (* 10 (dv i)) (dv (+ i 1)))]) (unless (<= 2 b 36) (bad)) (values b (+ i 3)))]
                                [else (values 10 i)])])
              (let loop ([i i] [acc 0] [seen #f])
                (if (= i n)
                    (begin (unless seen (bad)) (if neg (- acc) acc))
                    (let ([c (string-ref s i)])
                      (if (char=? c #\_)
                          (begin (unless seen (bad)) (loop (+ i 1) acc seen))
                          (let ([d (cond [(char<=? #\0 c #\9) (- (char->integer c) 48)]
                                         [(char<=? #\a (char-downcase c) #\z) (+ 10 (- (char->integer (char-downcase c)) 97))]
                                         [else 99])])
                            (when (>= d base) (bad))
                            (let ([acc (+ (* acc base) d)])
                              (when (> acc #xffffffffffffffff) (bad))
                              (loop (+ i 1) acc #t)))))))))))))
  ;; janet_scan_int64 / janet_scan_uint64. Note "-0" is a valid u64 only if it is not negative.
  (define (scan-int kind s)
    (let ([m (scan-int-magnitude s)])
      (and m
           (if (eq? kind 's64)
               (and (<= int64-min m #x7fffffffffffffff) m)
               (and (>= m 0) (not (and (eqv? m 0) (char=? (string-ref s 0) #\-))) m)))))
  ;; janet_unwrap_s64 / janet_unwrap_u64: integral numbers within 2^53, strings, or either box
  ;; (reinterpreting its bits).
  (define (int-unwrap kind x)
    (cond [(and (number? x) (integer? x)
                (if (eq? kind 's64) (<= -9007199254740992 x 9007199254740992) (<= 0 x 9007199254740992)))
           (exact x)]
          [(and (string? x) (scan-int kind x)) => (lambda (v) v)]
          [(jint? x) (wrap-int kind (jint-v x))]
          [else (jfail (if (eq? kind 's64) "can not convert ~a ~a to 64 bit signed integer"
                           "can not convert ~a ~a to a 64 bit unsigned integer")
                       (jkw-name ($type x)) ($string/format "%q" x))]))
  (define ($int/s64 x) (make-jint 's64 (int-unwrap 's64 x)))
  (define ($int/u64 x) (make-jint 'u64 (int-unwrap 'u64 x)))
  (define ($int/to-number x)
    (unless (jint? x) (jfail "expected int/u64 or int/s64, got ~a" ($string/format "%q" x)))
    (unless (<= -9007199254740992 (jint-v x) 9007199254740992)
      (jfail "cannot convert ~a to a number, must be in the range [-9007199254740992, 9007199254740992]" ($string/format "%q" x)))
    (jint-v x))
  (define-cfun ($int/to-bytes x . opt) (1 3)
    (unless (jint? x) (jfail "int/to-bytes: expected an int/s64 or int/u64, got ~a" ($string/format "%q" x)))
    (let* ([e (if (or (null? opt) (eq? (car opt) jnil)) (native-endianness)
                  (let ([k (car opt)])
                    (unless (jkw? k) (jfail "bad slot #1, expected keyword, got ~a" ($describe k)))
                    (cond [(string=? (jkw-name k) "le") (endianness little)]
                          [(string=? (jkw-name k) "be") (endianness big)]
                          [else (jfail "int/to-bytes: expected endianness :le, :be or nil, got ~a" ($describe k))])))]
           [buf (if (or (null? opt) (null? (cdr opt)) (eq? (cadr opt) jnil)) (make-jbuffer (make-bytevector 8 0) 0)
                    (let ([b (cadr opt)])
                      (unless (jbuffer? b) (jfail "int/to-bytes: expected buffer or nil, got ~a" ($string/format "%q" b)))
                      b))]
           [bv (make-bytevector 8)])
      (bytevector-u64-set! bv 0 (wrap-u64 (jint-v x)) e)
      (jbuffer-append! buf bv)
      buf))
  ;; The method tables (it_s64_methods / it_u64_methods).
  (define (int-arity who n lo)
    (when (< n lo) (jfail "arity mismatch, expected at least ~a, got ~a" lo n)))
  (define (int-fold kind f)
    (lambda (a . rest)
      (int-arity 'op (+ 1 (length rest)) 2)
      (let loop ([acc (int-unwrap kind a)] [xs rest])
        (if (null? xs) (make-jint kind acc)
            (loop (wrap-int kind (f acc (int-unwrap kind (car xs)))) (cdr xs))))))
  (define (int-inverted kind f)
    (lambda (a b) (make-jint kind (wrap-int kind (f (int-unwrap kind b) (int-unwrap kind a))))))
  (define (check-divisor kind acc d)
    (when (= d 0) (jfail "division by zero"))
    (when (and (eq? kind 's64) (= d -1) (= acc int64-min)) (jfail "INT64_MIN divided by -1")))
  (define (int-div-step kind f) (lambda (acc d) (check-divisor kind acc d) (f acc d)))
  ;; Floored division and modulo (cfun_it_s64_divf, cfun_it_s64_mod); u64 mod by zero returns
  ;; the value so far.
  (define (floor-div acc d) (check-divisor 's64 acc d) (floor (/ acc d)))
  (define (s64-mod a d) (cond [(= d 0) a] [(= d -1) 0] [else (modulo a d)]))
  (define (u64-mod kind)
    (lambda (a . rest)
      (int-arity 'mod (+ 1 (length rest)) 2)
      (let loop ([acc (int-unwrap kind a)] [xs rest])
        (if (null? xs) (make-jint kind acc)
            (let ([d (int-unwrap kind (car xs))])
              (if (= d 0) (make-jint kind acc) (loop (remainder acc d) (cdr xs))))))))
  (define (int-not kind) (lambda (a) (make-jint kind (wrap-int kind (bitwise-not (int-unwrap kind a))))))
  (define (shl a b) (bitwise-arithmetic-shift-left a (bitwise-and b 63)))
  ;; (T)((uint64_t)x) >> (uint64_t)y converts back to uint64_t: a logical shift for both types.
  ;; Janet 1.43.1 shifts an s64 arithmetically ((brshift -8:s 1) is -4), a u64 logically.
  (define (shr a b) (bitwise-arithmetic-shift-right a (bitwise-and b 63)))
  ;; compare_int64_double / compare_uint64_double and the cross-type cases of the compare methods.
  (define (sign3 x y) (cond [(< x y) -1] [(> x y) 1] [else 0]))
  (define (int-compare-number kind x y)
    (let ([y (inexact y)])
      (cond [(flnan? y) 0]
            [(and (eq? kind 'u64) (fl< y 0.0)) 1]
            [(fl< (if (eq? kind 's64) -9007199254740992.0 -1.0) y 9007199254740992.0) (sign3 (inexact x) y)]
            [(fl> y (if (eq? kind 's64) 9223372036854775807.0 18446744073709551615.0)) -1]
            [(and (eq? kind 's64) (fl< y -9223372036854775808.0)) 1]
            [else (sign3 x (exact (fltruncate y)))])))
  (define (int-compare kind)
    (lambda (x y)
      (unless (and (jint? x) (eq? (jint-kind x) kind))
        (jfail "compare method requires int/~a as first argument" (if (eq? kind 's64) "s64" "u64")))
      (cond [(number? y) (int-compare-number kind (jint-v x) y)]
            [(jint? y) (sign3 (jint-v x) (jint-v y))]
            [else jnil])))
  (define (int-methods kind)
    (let* ([op (lambda (f) (int-fold kind f))]
           [inv (lambda (f) (int-inverted kind f))]
           [quo (int-div-step kind quotient)]
           [rem (int-div-step kind remainder)]
           [s? (eq? kind 's64)]
           [fdiv (if s? floor-div quo)]
           [fmod (if s? s64-mod #f)]
           [add (op +)] [mul (op *)] [and_ (op bitwise-and)] [or_ (op bitwise-ior)] [xor_ (op bitwise-xor)])
      (list (cons "+" add) (cons "r+" add) (cons "-" (op -)) (cons "r-" (inv -))
            (cons "*" mul) (cons "r*" mul) (cons "/" (op quo)) (cons "r/" (inv quo))
            (cons "div" (if s? (lambda (a b) (make-jint kind (wrap-int kind (fdiv (int-unwrap kind a) (int-unwrap kind b))))) (op quo)))
            (cons "rdiv" (inv fdiv))
            (cons "mod" (if s? (lambda (a b) (make-jint kind (fmod (int-unwrap kind a) (int-unwrap kind b)))) (u64-mod kind)))
            (cons "rmod" (if s? (inv fmod) (lambda (a b) ((u64-mod kind) b a))))
            (cons "%" (op rem)) (cons "r%" (inv rem))
            (cons "&" and_) (cons "r&" and_) (cons "|" or_) (cons "r|" or_) (cons "^" xor_) (cons "r^" xor_)
            (cons "~" (int-not kind)) (cons "<<" (op shl)) (cons ">>" (op shr))
            (cons "compare" (int-compare kind)))))
  ;; C functions known only as methods, and the one the prelude defines, getline.
  (define other-cfuns (make-weak-eq-hashtable))
  (define s64-methods (int-methods 's64))
  (define u64-methods (int-methods 'u64))
  (define int-methods-registered
    (for-each (lambda (e) (hashtable-set! other-cfuns (cdr e) #t)) (append s64-methods u64-methods)))
  (define (int-method x name)
    (let ([e (assoc name (if (eq? (jint-kind x) 's64) s64-methods u64-methods))]) (and e (cdr e))))

  ;; janet_compare (value.c): a total order, first by type in JanetType enum order, then by
  ;; value. Tuples compare element-wise then by length, bracket tuples after paren tuples;
  ;; structs by size, then hash, then sorted entries; reference types by identity, for which
  ;; the stand-in address serves. Functions and Janet's cfunctions share one rank here.
  (define (jcompare a b)
    (cond [(and (fixnum? a) (fixnum? b)) (cond [(fx= a b) 0] [(fx< a b) -1] [else 1])]
          [(and (string? a) (string? b)) (str-cmp a b)]
          [(and (jkw? a) (jkw? b)) (if (eq? a b) 0 (str-cmp (jkw-name a) (jkw-name b)))]
          [else (jcompare-any a b)]))
  (define (jcompare-any a b)
    (let ([ra (type-rank a)] [rb (type-rank b)])
      (cond [(not (fx= ra rb)) (if (fx< ra rb) -1 1)]
            [(number? a) (cond [(= a b) 0] [(< a b) -1] [else 1])]
            [(eq? a jnil) 0]
            [(boolean? a) (cond [(eq? a b) 0] [a 1] [else -1])]
            [(symbol? a) (str-cmp (symbol->string a) (symbol->string b))]
            [(fx= ra 8)
             (let ([fa (bracket-tuple? a)] [fb (bracket-tuple? b)])
               (cond
                 [(not (eq? fa fb)) (if fa 1 -1)]
                 [(and (vector? a) (vector? b))
                  (let ([na (vector-length a)] [nb (vector-length b)])
                    (let loop ([i 0])
                      (cond [(fx= i na) (if (fx= i nb) 0 -1)]
                            [(fx= i nb) 1]
                            [else (let ([c (jcompare (vector-ref a i) (vector-ref b i))]) (if (fx= c 0) (loop (fx+ i 1)) c))])))]
                 [else
                   (let loop ([xs ($->list a)] [ys ($->list b)])
                     (cond [(and (null? xs) (null? ys)) 0]
                           [(null? xs) -1]
                           [(null? ys) 1]
                           [else (let ([c (jcompare (car xs) (car ys))]) (if (fx= c 0) (loop (cdr xs) (cdr ys)) c))]))]))]
            [(and (struct? a) (struct? b))
             ;; By capacity, hash, the slots in order, and prototype.
             (let* ([va (dict-data a)] [vb (dict-data b)] [n (vector-length va)]
                    [d (if (fx= n (vector-length vb)) (fx- (struct-hash a) (struct-hash b)) (fx- n (vector-length vb)))])
               (if (not (fx= d 0))
                   (if (fx< d 0) -1 1)
                   (let loop ([i 0])
                     (if (fx= i n)
                         (let ([p (dict-proto a)] [q (dict-proto b)])
                           (cond [(and p q) (jcompare p q)] [p 1] [q -1] [else 0]))
                         (let ([c (jcompare (vector-ref va i) (vector-ref vb i))]) (if (fx= c 0) (loop (fx+ i 1)) c))))))]
            [(eq? a b) 0]
            ;; By the address of the type, which is a matter of the build: GCC puts u64's first.
            [(and (jint? a) (jint? b))
             (if (eq? (jint-kind a) (jint-kind b)) (sign3 (jint-v a) (jint-v b)) (if (eq? (jint-kind a) 's64) 1 -1))]
            [(jint? a) -1]
            [(jint? b) 1]
            ;; janet_compare_abstract: by type, then the type's compare, else by address.
            [(and (jext? a) (jext? b))
             (cond [(not (eqv? (jext-tag a) (jext-tag b))) (if (< (jext-tag a) (jext-tag b)) -1 1)]
                   [(jext-op a 4) => (lambda (f) (f a b))]
                   [else (if (< (object-address a) (object-address b)) -1 1)])]
            [else (if (< (object-address a) (object-address b)) -1 1)])))
  (define (str-cmp a b)
    (let* ([na (string-length a)] [nb (string-length b)] [n (fxmin na nb)])
      (let loop ([i 0])   ; unchecked: i < n
        (if (#3%fx= i n)
            (cond [(fx= na nb) 0] [(fx< na nb) -1] [else 1])
            (let ([x (#3%string-ref a i)] [y (#3%string-ref b i)])
              (cond [(#3%char=? x y) (loop (#3%fx+ i 1))] [(#3%char<? x y) -1] [else 1]))))))
  (define-syntax chain
    (syntax-rules ()
      [(_ ok? fxop flop numop)
       (chain-of (lambda (a b)
                   (cond [(and (fixnum? a) (fixnum? b)) (fxop a b)]
                         [(and (flonum? a) (flonum? b)) (flop a b)]
                         [(and (number? a) (number? b)) (numop a b)]
                         [(and (string? a) (string? b)) (ok? (str-cmp a b))]
                         [else (ok? (jcompare a b))])))]))
  ;; vm_compop: two numbers compare as doubles (NaN is unordered), anything else by
  ;; janet_compare. The comparator checks each adjacent pair the same way.
  (define (chain-of two)
    (case-lambda
      [(a b) (two a b)]
      [() #t]
      [(a . rest) (let loop ([a a] [xs rest])
                    (or (null? xs) (and (two a (car xs)) (loop (car xs) (cdr xs)))))]))
  (define $< (chain (lambda (c) (fx< c 0)) fx< fl< <))
  (define $> (chain (lambda (c) (fx> c 0)) fx> fl> >))
  (define $<= (chain (lambda (c) (fx<= c 0)) fx<= fl<= <=))
  (define $>= (chain (lambda (c) (fx>= c 0)) fx>= fl>= >=))

  ;; Structural for values (numbers, strings, tuples, structs); identity for mutable data.
  (define (jequal? a b)
    ;; value.c compares numbers with ==, so NaN is unequal even to itself.
    (cond [(flonum? a) (and (number? b) (= a b))]
          [(eq? a b) #t]
          [(and (number? a) (number? b)) (= a b)]
          [(string? a) (and (string? b) (str=? a b))]
          [(and (jint? a) (jint? b)) (and (eq? (jint-kind a) (jint-kind b)) (= (jint-v a) (jint-v b)))]
          [(and (jext? a) (jext? b)) (and (eqv? (jext-tag a) (jext-tag b)) (jext-op a 4) (fx= 0 ((jext-op a 4) a b)))]
          [(and (vector? a) (vector? b))
           ;; value.c janet_equals: a bracket tuple never equals a paren tuple.
           (and (fx= (vector-length a) (vector-length b))
                (let loop ([i 0])
                  (or (fx= i (vector-length a))
                      (let ([x (vector-ref a i)] [y (vector-ref b i)])
                        (and (or (and (eq? x y) (not (flonum? x))) (jequal? x y)) (loop (fx+ i 1))))))
                (eq? (bracket-tuple? a) (bracket-tuple? b)))]
          [(and (pair? a) (pair? b)) (and (jequal? (car a) (car b)) (jequal? (cdr a) (cdr b)))]
          ;; A quoted paren form (a list) and a constructed paren tuple (a vector) are one type.
          [(and (pair? a) (vector? b)) (and (not (bracket-tuple? b)) (jequal? a (vector->list b)))]
          [(and (vector? a) (pair? b)) (and (not (bracket-tuple? a)) (jequal? (vector->list a) b))]
          [(and (struct? a) (struct? b))
           ;; Equal structs have the same slots.
           (let* ([va (dict-data a)] [vb (dict-data b)] [n (vector-length va)] [p (dict-proto a)] [q (dict-proto b)])
             (and (fx= n (vector-length vb))
                  (fx= (struct-hash a) (struct-hash b))
                  (let loop ([i 0]) (or (fx= i n) (and (jequal? (vector-ref va i) (vector-ref vb i)) (loop (fx+ i 1)))))
                  (if (and p q) (jequal? p q) (eq? p q))))]
          [else #f]))
  (define $=
    (case-lambda [(a b) (if (string? a) (and (string? b) (or (eq? a b) (str=? a b))) (jequal? a b))]
                 [() #t]
                 [(a . rest) (for-all (lambda (x) (jequal? a x)) rest)]))
  (define ($not= . xs) (not (apply $= xs)))

  ;; ---- collections ----------------------------------------------------------
  ;; Values of abstract types defined outside the runtime (native modules, lib/janet/cmod.sls
  ;; makes a subtype). `tag` identifies the type (values of one type compare with each other),
  ;; and `ops` is a vector of #f or a procedure taking the value first, for each method of a
  ;; JanetAbstractType: 0 get (x k, jnil when missing), 1 put (x k v), 2 call (x args ...),
  ;; 3 tostring (x -> string), 4 compare (x y -> -1/0/1), 5 length (x), 6 next (x k).
  (define-record-type jext (fields name tag ops) (nongenerative janetc-jext))
  (define (jext-op x i) (vector-ref (jext-ops x) i))
  (define ($table/setproto t p)
    (unless (table? t) (jfail "bad slot #0, expected table, got ~a" ($describe t)))
    (unless (or (eq? p jnil) (table? p)) (jfail "bad slot #1, expected table, got ~a" ($describe p)))
    (jdict-proto-set! t (if (eq? p jnil) #f p))
    t)
  (define (proto-or-nil d) (or (jdict-proto d) jnil))
  (define-cfun ($table/getproto t) (1 1 table) (proto-or-nil t))
  ;; An integer argument or index as an exact integer: float arithmetic gives 2.0 and -0.0,
  ;; which are 2 and 0 as C's (int32_t) conversion reads them. Any other value as it is.
  (define-syntax z0 (syntax-rules () [(_ e) (let ([x e]) (if (flonum? x) (jkey x) x))]))
  ;; put gets each key and value of the arguments kvs in turn.
  (define (each-pair kvs put)
    (let loop ([xs kvs])
      (unless (null? xs)
        (when (null? (cdr xs)) (jfail "expected even number of arguments"))
        (put (car xs) (cadr xs))
        (loop (cddr xs)))))
  (define ($make-table . kvs)
    (let ([t (sized-table (fxsrl (length kvs) 1))])
      (each-pair kvs (lambda (k x) (table-put! t k x)))
      t))
  ;; The entry of a definition (specials.c handleattr, defleaf and varleaf): its attributes,
  ;; then :source-map and :value or :ref, put in a table made for two.
  (define ($make-entry . kvs)
    (let ([t (sized-table 2)])
      (each-pair kvs (lambda (k x) (table-put! t k x)))
      t))
  (define ($make-struct . kvs)
    (let ([s (struct-begin (fxsrl (length kvs) 1))])
      (each-pair kvs (lambda (k x) (struct-put! s k x #t)))
      (struct-end s)))
  (define ($make-array . xs) (list->jarray xs))
  ;; vm.c JOP_MAKE_BUFFER: a buffer literal has room for 10 bytes.
  (define ($make-buffer s)
    (let ([buf (make-jbuffer (make-bytevector (fxmax 10 (string-length s)) 0) 0)]) (jbuffer-append-string! buf s) buf))
  (define $table $make-table)
  (define $struct $make-struct)
  (define $array $make-array)
  (define ($tuple . xs) (list->vector xs))

  (define (index-ok? k n) (and (fixnum? k) (fx>= k 0) (fx< k n)))
  ;; ok with k a valid index of n, else dflt; a flonum key is retried off the fast path.
  (define-syntax index-case
    (syntax-rules ()
      [(_ k n ok dflt) (if (index-ok? k n) ok (let ([k (z0 k)]) (if (index-ok? k n) ok dflt)))]))
  (define $get
    (case-lambda
      [(ds k) ($get ds k jnil)]
      [(ds k dflt)
       (cond [(jarray? ds) (index-case k (jarray-count ds) (vector-ref (jarray-data ds) k) dflt)]
             [(vector? ds) (index-case k (vector-length ds) (vector-ref ds k) dflt)]
             [(jdict? ds) (table-lookup ds k dflt)]
             [(string? ds) (index-case k (string-length ds) (char->integer (string-ref ds k)) dflt)]
             [(jbuffer? ds) (index-case k (jbuffer-len ds) (bytevector-u8-ref (jbuffer-bytes ds) k) dflt)]
             [(list? ds) (index-case k (length ds) (list-ref ds k) dflt)]
             [(eq? ds jnil) dflt]
             [(jfiber? ds) (if (eqv? k 0) (jfiber-last ds) dflt)]
             [(abstract-get-able? ds) (let ([v (abstract-get ds k)]) (if (eq? v jnil) dflt v))]
             [(jext? ds) (let ([g (jext-op ds 0)]) (if g (let ([v (g ds k)]) (if (eq? v jnil) dflt v)) dflt))]
             [(symbol? ds) ($get (symbol->string ds) k dflt)]
             [(jkw? ds) ($get (jkw-name ds) k dflt)]
             ;; Like janet_get: any other type has no keys, so the lookup misses.
             [else dflt])]))
  ;; janet_getindex (GET_INDEX, used by bracket destructuring): a non-indexable value is an
  ;; error, where get would quietly miss.
  (define ($getindex ds i)
    (cond [(or (jarray? ds) (vector? ds) (list? ds) (jdict? ds) (string? ds) (jbuffer? ds)
               (abstract-get-able? ds) (and (jext? ds) (jext-op ds 0)))
           ($get ds i)]
          [(or (symbol? ds) (jkw? ds))
           (let ([bv (bytes-of 'in ds)]) (if (fx< i (bytevector-length bv)) (bytevector-u8-ref bv i) jnil))]
          [else (jfail "expected string, symbol, keyword, array, tuple, table, struct or buffer, got ~a" ($describe ds))]))
  ;; A key of a {...} pattern (specials.c destructure, JOP_IN).
  (define ($getkey ds k) (if (jdict? ds) ($get ds k) ($in ds k)))
  ;; janet_in: like get, but an integer key outside an indexed value's range is an error.
  (define $in
    (case-lambda
      [(ds k) ($in ds k jnil)]
      ;; The common cases first; in-slow takes the others and the errors.
      [(ds k dflt)
       (let ([v (cond [(jarray? ds) (if (index-ok? k (jarray-count ds)) (vector-ref (jarray-data ds) k) missing)]
                      [(vector? ds) (if (index-ok? k (vector-length ds)) (vector-ref ds k) missing)]
                      [(jdict? ds) (table-lookup ds k jnil)]
                      [(string? ds) (if (index-ok? k (string-length ds)) (char->integer (string-ref ds k)) missing)]
                      [(jbuffer? ds) (if (index-ok? k (jbuffer-len ds)) (bytevector-u8-ref (jbuffer-bytes ds) k) missing)]
                      [else missing])])
         (cond [(eq? v missing) (in-slow ds k dflt)] [(eq? v jnil) dflt] [else v]))]))
  (define (in-slow ds k dflt)
       (let ([n (cond [(jarray? ds) (jarray-count ds)] [(vector? ds) (vector-length ds)]
                      [(list? ds) (length ds)] [(jbuffer? ds) (jbuffer-len ds)]
                      [(string? ds) (string-length ds)]
                      [(symbol? ds) (bytevector-length (s->bv (symbol->string ds)))]
                      [(jkw? ds) (bytevector-length (s->bv (jkw-name ds)))]
                      [(or (jdict? ds) (jfiber? ds) (abstract? ds)) #f]
                      [else (jfail "expected string, symbol, keyword, array, tuple, table, struct or buffer, got ~a" ($describe ds))])])
         (cond [(and n (not (index-ok? (jkey k) n)))
                (jfail "expected integer key for ~a in range [0, ~a), got ~a" (jkw-name ($type ds)) n ($describe k))]
               [(or (symbol? ds) (jkw? ds)) (bytevector-u8-ref (bytes-of 'in ds) (jkey k))]
               [(string? ds) (char->integer (string-ref ds (jkey k)))]
               ;; value.c janet_in: a fiber has only key 0, and other non-data values fail.
               [(and (jfiber? ds) (not (eqv? (jkey k) 0))) (jfail "expected key 0, got ~a" ($describe k))]
               [(and (abstract? ds) (abstract-in-fails ds k)) => (lambda (text) (jfail text ($describe k) ($describe ds)))]
               [else (let ([v ($get ds (if n (jkey k) k) jnil)]) (if (eq? v jnil) dflt v))])))

  ;; Janet's abstract values.
  (define (abstract? x) (or (abstract-get-able? x) (jext? x) (jlock? x) (jwatcher? x)))
  ;; value.c janet_in on an abstract: the format of its error (of the key and the value), or #f.
  (define (abstract-in-fails ds k)
    (cond [(if (jext? ds) (not (jext-op ds 0)) (not (abstract-methods ds))) "no getter for ~*~a"]
          [(or (not (eq? ($get ds k) jnil)) (and (jproc? ds) (jkw? k) (member (jkw-name k) '("in" "out" "err")))) #f]
          [else "key ~a not found in ~a "]))
  ;; getter_checkint for janet_put.
  (define (put-index ds k)
    (if (and (fixnum? k) (fx<= 0 k 2147483645)) k
        (jfail "expected integer key for ~a in range [0, 2147483646), got ~a" (jkw-name ($type ds)) ($describe k))))
  (define ($put ds k v)
    ;; An element that is there, and a table; put-slow takes the rest and the errors.
    (cond [(and (jarray? ds) (index-ok? k (jarray-count ds))) (vector-set! (jarray-data ds) k v) ds]
          [(table? ds) (table-put! ds k v) ds]
          [(and (jbuffer? ds) (index-ok? v 256) (index-ok? k (jbuffer-len ds)))
           (bytevector-u8-set! (jbuffer-bytes ds) k v) ds]
          [else (put-slow ds k v)]))
  (define (put-slow ds k0 v)
    (cond [(jarray? ds)
           (let ([k (z0 k0)])
             (put-index ds k)
             (jarray-reserve! ds (fx+ k 1))
             (vector-set! (jarray-data ds) k v)
             (when (fx>= k (jarray-count ds)) (jarray-count-set! ds (fx+ k 1))))]
          [(jbuffer? ds)
           (let ([k (z0 k0)])
             (put-index ds k)
             (unless (let ([v (jkey v)]) (and (fixnum? v) (fx<= -2147483648 v 2147483647))) (jfail "can only put integers in buffers, got ~a" ($describe v)))
             ;; Writing past the end grows the buffer, zero-filling the gap (value.c janet_put).
             (let ([n (jbuffer-len ds)])
               (when (fx>= k n) (jbuffer-append! ds (make-bytevector (fx- (fx+ k 1) n) 0))))
             (bytevector-u8-set! (jbuffer-bytes ds) k (fxlogand (jkey v) 255)))]
          [(jext? ds) (let ([f (jext-op ds 1)]) (if f (f ds k0 v) (jfail "no setter for ~a " ($describe ds))))]
          [(abstract? ds) (jfail "no setter for ~a " ($describe ds))]
          [else (jfail "expected array, table or buffer, got ~a" ($describe ds))])
    ds)

  (define ($length ds)
    (cond [(jarray? ds) (jarray-count ds)]
          [(vector? ds) (vector-length ds)]
          [(string? ds) (string-length ds)]
          [(jdict? ds) (dict-size ds)]
          [(jbuffer? ds) (jbuffer-len ds)]
          [(list? ds) (length ds)]
          [(symbol? ds) (bytevector-length (s->bv (symbol->string ds)))]
          [(jkw? ds) (bytevector-length (s->bv (jkw-name ds)))]
          [(and (jext? ds) (jext-op ds 5)) => (lambda (f) (f ds))]
          ;; value.c janet_lengthv: an abstract's :length method.
          [(abstract? ds)
           (let ([m ($get ds ($kw "length"))])
             (if (eq? m jnil) (jfail "could not find method :length for ~a" ($describe ds)) ($call m ds)))]
          [else (jfail "expected string, symbol, keyword, array, tuple, table, struct or buffer, got ~a" ($describe ds))]))

  ;; Values of an indexed or associative collection as a Scheme list.
  (define ($->list ds)
    (cond [(jarray? ds) (let loop ([i (fx- (jarray-count ds) 1)] [acc '()])
                          (if (fx< i 0) acc (loop (fx- i 1) (cons (vector-ref (jarray-data ds) i) acc))))]
          [(vector? ds) (vector->list ds)]
          [(list? ds) ds]
          [(jdict? ds) (dict-values ds)]
          [(string? ds) (bytevector->u8-list (s->bv ds))]
          [(jbuffer? ds) (let loop ([i (fx- (jbuffer-len ds) 1)] [acc '()])
                           (if (fx< i 0) acc (loop (fx- i 1) (cons (bytevector-u8-ref (jbuffer-bytes ds) i) acc))))]
          [(or (symbol? ds) (jkw? ds)) (bytevector->u8-list (bytes-of 'each ds))]
          [(jfiber? ds) (let loop ([acc '()]) (if (fiber-step! ds) (loop (cons (jfiber-last ds) acc)) (reverse acc)))]
          [(abstract? ds) (map (lambda (k) ($in ds k)) (keys-of ds))]
          [else (not-iterable ds)]))
  ;; value.c janet_next_impl.
  (define (not-iterable ds) (jfail "expected iterable type, got ~a" ($describe ds)))
  ;; The elements ;x splices into a call: only an array or tuple has them (vm.c JOP_PUSH_ARRAY).
  (define ($splice-list x)
    (if (or (jarray? x) (vector? x) (list? x)) ($->list x) (jfail "expected array or tuple, got ~a" ($describe x))))
  ;; janet_getindexed's error for argument slot i.
  (define (check-indexed i x)
    (unless (or (jarray? x) (vector? x) (list? x)) (jfail "bad slot #~a, expected array or tuple, got ~a" i ($describe x))))

  (define ($each ds f)
    (cond [(jarray? ds)
           ;; Re-read the count each step so pushes during iteration are visited, as in Janet.
           (let loop ([i 0]) (when (fx< i (jarray-count ds)) (f (vector-ref (jarray-data ds) i)) (loop (fx+ i 1))))]
          [(vector? ds) (vector-for-each f ds)]
          [(jfiber? ds) (let loop () (when (fiber-step! ds) (f (jfiber-last ds)) (loop)))]
          [(jbuffer? ds)
           (let loop ([i 0]) (when (fx< i (jbuffer-len ds)) (f (bytevector-u8-ref (jbuffer-bytes ds) i)) (loop (fx+ i 1))))]
          [(jdict? ds) (each-entry ds (lambda (k v) (f v)))]
          [else (for-each f ($->list ds))])
    jnil)
  ;; $each, $eachk and $eachp for a loop Janet compiles as a function named while: every call of
  ;; it but the first is a tail call there, so the first is made through jwhile-first, whose
  ;; frame tells a stack trace so (tf-frames).
  (define (while-over n x f)   ; n and x give the count and the ith element
    (when (fx< 0 (n))
      (jwhile-first f (x 0))
      (let loop ([i 1]) (when (fx< i (n)) (f (x i)) (loop (fx+ i 1))))))
  (define (while-over-list ls f)
    (when (pair? ls) (jwhile-first f (car ls)) (for-each f (cdr ls))))
  (define (while-over-entries t f)
    (let ([first? #t])
      (each-entry t (lambda (k v) (if first? (begin (set! first? #f) (jwhile-first (lambda (k) (f k v)) k)) (f k v))))))
  (define (jwhile-each ds f)
    (cond [(jarray? ds) (while-over (lambda () (jarray-count ds)) (lambda (i) (vector-ref (jarray-data ds) i)) f)]
          [(vector? ds) (while-over (lambda () (vector-length ds)) (lambda (i) (vector-ref ds i)) f)]
          [(jfiber? ds)
           (when (fiber-step! ds)
             (jwhile-first f (jfiber-last ds))
             (let loop () (when (fiber-step! ds) (f (jfiber-last ds)) (loop))))]
          [(jbuffer? ds) (while-over (lambda () (jbuffer-len ds)) (lambda (i) (bytevector-u8-ref (jbuffer-bytes ds) i)) f)]
          [(jdict? ds) (while-over-entries ds (lambda (k v) (f v)))]
          [else (while-over-list ($->list ds) f)])
    jnil)
  (define (jwhile-eachk ds f)
    (cond [(jarray? ds) (while-over (lambda () (jarray-count ds)) (lambda (i) i) f)]
          [(jbuffer? ds) (while-over (lambda () (jbuffer-len ds)) (lambda (i) i) f)]
          [(jdict? ds) (while-over-entries ds (lambda (k v) (f k)))]
          [else (while-over-list (keys-of ds) f)])
    jnil)
  (define (jwhile-eachp ds f)
    (cond [(or (jarray? ds) (jbuffer? ds)) (jwhile-eachk ds (lambda (i) (f (vector i ($getindex ds i)))))]
          [(jdict? ds) (while-over-entries ds (lambda (k v) (f (vector k v))))]
          [(jfiber? ds) (while-over-list (map (lambda (v) (vector 0 v)) ($->list ds)) f)]
          [else (while-over-list (keys-of ds) (lambda (k) (f (vector k ($get ds k)))))])
    jnil)
  (define ($slice-from ds i)
    ($getindex ds i)   ; fails for what has no elements
    (if (or (jarray? ds) (vector? ds))
        (with-elements (v n) ds (vector-piece v (fxmin i n) n))
        (let ([l ($->list ds)]) (list->vector (if (> (length l) i) (list-tail l i) '())))))
  ;; janet_next on a fiber: resume a new or suspended fiber; #t when it yielded (key 0, value
  ;; in its last value), #f once it has finished or cannot be resumed. A task cannot be; that
  ;; error is taken for the fiber's own, which its mask may stop.
  (define (fiber-step! fb)
    (and ($fiber/can-resume? fb)
         (not (and (task? fb) (logbit? sig-error (jfiber-mask fb))))
         (begin ($resume fb) ($fiber/can-resume? fb))))
  (define (keys-of ds)
    (cond [(jdict? ds) (dict-keys ds)]
          [(jfiber? ds) (map (lambda (v) 0) ($->list ds))]
          [(abstract? ds) (let loop ([k ($next ds jnil)] [acc '()]) (if (eq? k jnil) (reverse acc) (loop ($next ds k) (cons k acc))))]
          [(or (jarray? ds) (vector? ds) (list? ds) (string? ds) (jbuffer? ds) (symbol? ds) (jkw? ds)) (iota ($length ds))]
          [else (not-iterable ds)]))
  ;; Arrays, buffers and tables may change under the loop: each step looks again.
  (define ($eachk ds f)
    (cond [(jarray? ds) (let loop ([i 0]) (when (fx< i (jarray-count ds)) (f i) (loop (fx+ i 1))))]
          [(jbuffer? ds) (let loop ([i 0]) (when (fx< i (jbuffer-len ds)) (f i) (loop (fx+ i 1))))]
          [(jdict? ds) (each-entry ds (lambda (k v) (f k)))]
          [else (for-each f (keys-of ds))])
    jnil)
  (define ($eachp ds f)
    (cond
      [(or (jarray? ds) (jbuffer? ds)) ($eachk ds (lambda (i) (f (vector i ($getindex ds i)))))]
      [(jdict? ds) (each-entry ds (lambda (k v) (f (vector k v))))]
      [else
    (if (jfiber? ds) (for-each (lambda (v) (f (vector 0 v))) ($->list ds)) (for-each (lambda (k) (f (vector k ($get ds k)))) (keys-of ds)))])
    jnil)
  ;; The entries of d put into the table t in d's order, for merge and merge-into.
  (define ($janetc/dict-into t d)
    (if (jdict? d) (each-entry d (lambda (k v) ($put t k v))) ($eachk d (lambda (k) ($put t k ($in d k)))))
    t)
  (define ($keys ds) (list->jarray (keys-of ds)))
  (define ($values ds) (list->jarray ($->list ds)))
  (define ($pairs ds)
    (if (jfiber? ds) (list->jarray (map (lambda (v) (vector 0 v)) ($->list ds))) (list->jarray (map (lambda (k) (vector k ($get ds k))) (keys-of ds)))))

  ;; The one-value shape is a loop's hot path: at optimize-level 2 the general case's checking
  ;; call and rest list cost about a third of bench/collections.
  (define $array/push
    (case-lambda
      [(a x) (if (jarray? a) (begin (jarray-push! a x) a) (begin (array-check 'array/push a) a))]
      [(a . xs) (array-check 'array/push a) (for-each (lambda (x) (jarray-push! a x)) xs) a]))
  (define ($array/pop a)
    (array-check 'array/pop a)
    (let ([n (jarray-count a)])
      (if (fx= n 0) jnil
          (let ([x (vector-ref (jarray-data a) (fx- n 1))])
            (vector-set! (jarray-data a) (fx- n 1) jnil)
            (jarray-count-set! a (fx- n 1))
            x))))
  (define ($array/peek a) (array-check 'array/peek a) (let ([n (jarray-count a)]) (if (fx= n 0) jnil (vector-ref (jarray-data a) (fx- n 1)))))
  (define ($array/concat a . parts)
    (array-check 'array/concat a)
    (for-each (lambda (p) (if (indexed-seq? p) (jarray-append! a p) (jarray-push! a p))) parts)
    a)
  ;; The elements of an array or tuple as a vector (the array's own, not a copy) and their count.
  (define-syntax with-elements
    (syntax-rules ()
      [(_ (v n) x body ...)
       (let* ([ds x] [v (cond [(jarray? ds) (jarray-data ds)] [(vector? ds) ds] [else (list->vector ds)])]
              [n (if (jarray? ds) (jarray-count ds) (vector-length v))])
         body ...)]))
  (define (vector-move! v from to n)   ; n elements of v; the ranges may overlap
    (if (fx< from to)
        (do ([i (fx- n 1) (fx- i 1)]) ((fx< i 0)) (vector-set! v (fx+ to i) (vector-ref v (fx+ from i))))
        (do ([i 0 (fx+ i 1)]) ((fx= i n)) (vector-set! v (fx+ to i) (vector-ref v (fx+ from i))))))
  (define (vector-piece v from to)
    (let* ([n (fx- to from)] [out (make-vector n)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) out) (vector-set! out i (vector-ref v (fx+ from i))))))
  ;; Appends the elements x has now; x may be a itself.
  (define (jarray-append! a x)
    (with-elements (v n) x
      (let ([k (jarray-count a)])
        (jarray-reserve! a (fx+ k n))
        (let ([d (jarray-data a)])
          (do ([i 0 (fx+ i 1)]) ((fx= i n)) (vector-set! d (fx+ k i) (vector-ref v i))))
        (jarray-count-set! a (fx+ k n)))))
  (define-cfun ($buffer/push-string b . ss) (1 #f buffer)
    (let loop ([ss ss] [i 1])
      (unless (null? ss)
        (let ([s (car ss)])
          (if (jbuffer? s) (jbuffer-append-buffer! b s) (jbuffer-append-string! b (string-of i s))))
        (loop (cdr ss) (fx+ i 1))))
    b)
  (define ($first ds) ($get ds 0))
  (define ($last ds) (let ([n ($length ds)]) (if (fx= n 0) jnil ($get ds (fx- n 1)))))
  ;; boot.janet: (= nil (next xs)).
  (define ($empty? ds)
    (cond [(jarray? ds) (fx= (jarray-count ds) 0)]
          [(or (vector? ds) (jdict? ds) (string? ds) (list? ds) (jbuffer? ds)) (fx= ($length ds) 0)]
          [else (eq? ($next ds) jnil)]))

  ;; Callbacks run left to right, as Janet's loops do; Chez's map and filter leave the order open.
  (define (map-in-order f l)
    (let loop ([l l] [acc '()]) (if (null? l) (reverse acc) (loop (cdr l) (cons (f (car l)) acc)))))
  ;; What a boot.janet function calls as (f x ...): a keyword, table or other data there is a
  ;; lookup, as in any call.
  (define (callee f) (if (procedure? f) f (lambda args ($apply-ds f args))))
  ;; f folded over the values of ds from init, each one read when its turn comes: f may change ds.
  (define (fold-values f init ds)
    (cond [(jarray? ds)
           (let loop ([i 0] [acc init])
             (if (fx< i (jarray-count ds)) (let ([x (vector-ref (jarray-data ds) i)]) (loop (fx+ i 1) (f acc x))) acc))]
          [(vector? ds)
           (let loop ([i 0] [acc init]) (if (fx< i (vector-length ds)) (loop (fx+ i 1) (f acc (vector-ref ds i))) acc))]
          [else (let ([acc init]) ($each ds (lambda (x) (set! acc (f acc x)))) acc)]))
  (define $map
    (case-lambda
      [(f ds) (let ([f (callee f)])
                (fold-values (lambda (out x) (jarray-push! out (f x)) out)
                             (make-jarray (make-vector (cond [(jarray? ds) (jarray-count ds)] [(vector? ds) (vector-length ds)] [else 0]) jnil) 0)
                             ds))]
      [(f ds . dss)
       (let ([acc '()])
         ($janetc/map-n f ds dss (lambda (v) (set! acc (cons v acc)) jnil))
         (list->jarray (reverse acc)))]))
  ;; A walk over ds's values: a procedure that gives the next one, or no-more. What ds cannot
  ;; do fails when the first value is asked for, as Janet's next does.
  (define no-more (string #\e))
  (define (cursor ds)
    (define (over ls) (lambda () (if (null? ls) no-more (let ([x (car ls)]) (set! ls (cdr ls)) x))))
    (cond [(or (jarray? ds) (jbuffer? ds) (vector? ds))
           (let ([i -1]) (lambda () (set! i (fx+ i 1)) (if (fx< i ($length ds)) ($get ds i) no-more)))]
          [(jfiber? ds) (lambda () (if (fiber-step! ds) (jfiber-last ds) no-more))]
          [(or (string? ds) (list? ds) (symbol? ds) (jkw? ds)) (over ($->list ds))]
          [else (let ([k jnil]) (lambda () (set! k ($next ds k)) (if (eq? k jnil) no-more ($in ds k))))]))
  ;; boot.janet map-template: k is given (f x & xs) for the values of ds and of each of dss in
  ;; step, until one runs out or k returns a truthy value.
  (define ($janetc/map-n f0 ds dss k)
    (define f (callee f0))
    (define first (cursor ds))
    (define others (map cursor ($->list dss)))
    (let loop ()
      (let ([x (first)])
        (unless (eq? x no-more)
          (let ([xs (let next ([cs others] [acc '()])
                      (if (null? cs) (reverse acc)
                          (let ([y ((car cs))]) (and (not (eq? y no-more)) (next (cdr cs) (cons y acc))))))])
            (when (and xs (not (jtruthy (k (apply f x xs))))) (loop))))))
    jnil)
  (define ($filter p0 ds)
    (define p (callee p0))
    (fold-values (lambda (out x) (when (jtruthy (p x)) (jarray-push! out x)) out) (make-jarray (vector) 0) ds))
  (define ($reduce f init ds) (fold-values (callee f) init ds))
  ;; janet_core_range: the element count is computed up front, so a zero step gives an empty
  ;; array and an oversized range errors before allocating.
  (define $range
    (case-lambda
      [(n) (num-check 0 n) (range-n 0 1 n)]
      [(a b) (num-check 0 a) (num-check 1 b) (range-n a 1 (- b a))]
      [(a b s) (num-check 0 a) (num-check 1 b) (num-check 2 s)
       (range-n a s (if (zero? s) 0 (/ (inexact (- b a)) (inexact s))))]))
  (define (range-n start step count)
    (when (and (flonum? step) (flinfinite? step)) (jfail "infinite step not allowed"))
    (let ([count (if (> count 0) count 0)])
      (when (> count 2147483647) (let ([m (exact (round (* count 1000000)))])
        (jfail "range is too large, ~a.~6,'0d elements" (quotient m 1000000) (remainder m 1000000))))
      (let ([n (exact (ceiling count))])
        (let loop ([i (- n 1)] [acc '()])
          (if (< i 0) (list->jarray acc) (loop (- i 1) (cons (jnorm (+ start (* i step))) acc)))))))
  ;; boot.janet's sort-help, a quicksort with a median-of-three pivot: equal elements end up
  ;; where Janet puts them. Elements are read with `in`, so a comparator that runs off the
  ;; ends fails as Janet's does.
  (define (sort-help! a lo hi less)
    (let ([before? (if (not (eq? less jnil)) (let ([less (callee less)]) (lambda (x y) (jtruthy (less x y)))) $<)])
      (let help ([lo lo] [hi hi])
        (when (< lo hi)
          (let* ([x ($in a lo)] [y ($in a (div (+ lo hi) 2))] [z ($in a hi)]
                 [pivot (if ($<= x y)
                            (if ($<= y z) y (if ($<= z x) x z))
                            (if ($<= z y) y (if ($<= x z) x z)))])
            (let loop ([left lo] [right hi])
              (let* ([left (let l ([i left]) (if (before? ($in a i) pivot) (l (+ i 1)) i))]
                     [right (let r ([i right]) (if (before? pivot ($in a i)) (r (- i 1)) i))])
                (let-values ([(left right)
                              (if (<= left right)
                                  (let ([tmp ($in a left)])
                                    ($put a left ($in a right))
                                    ($put a right tmp)
                                    (values (+ left 1) (- right 1)))
                                  (values left right))])
                  (if (>= left right)
                      (begin (when (< lo right) (help lo right))
                             (when (< left hi) (help left hi)))
                      (loop left right))))))))
      a))
  (define $sorted
    (case-lambda
      [(ds) ($sorted ds jnil)]
      [(ds less)
       (check-indexed 0 ds)
       (let ([a (list->jarray ($->list ds))]) (sort-help! a 0 (- ($length a) 1) less))]))
  ;; Like boot.janet, anything with length, in and put sorts in place: fewer than two elements
  ;; are returned untouched, and a longer immutable value fails at its first put.
  (define $sort
    (case-lambda [(a) ($sort a jnil)] [(a less) (sort-help! a 0 (- ($length a) 1) less)]))
  ;; boot.janet: accum starts at 0 and each value is added on its right, (+ 0 x) included.
  (define ($sum ds) (fold-left (lambda (a x) ($+ a x)) 0 ($->list ds)))
  ;; As Janet's do-extreme: no arguments gives nil.
  ;; do-extreme takes x over ret when (> x ret): numbers compare numerically, so a NaN is never
  ;; taken (nor left once first); other values by janet_compare.
  (define ($max . xs) (if (null? xs) jnil (fold-left (lambda (a b) (if (if (and (number? a) (number? b)) (> b a) (fx> (jcompare b a) 0)) b a)) (car xs) (cdr xs))))
  (define ($min . xs) (if (null? xs) jnil (fold-left (lambda (a b) (if (if (and (number? a) (number? b)) (< b a) (fx< (jcompare b a) 0)) b a)) (car xs) (cdr xs))))
  (define ($inc x) (if (number? x) ($+ x 1) ($arith-imm "+" x 1)))
  (define ($dec x) (if (number? x) ($- x 1) ($arith-imm "-" x 1)))
  (define ($identity x) x)
  (define ($apply f . args)
    (let ([all (let loop ([xs args]) (if (null? xs) '() (if (null? (cdr xs)) ($splice-list (car xs)) (cons (car xs) (loop (cdr xs))))))])
      (when (and (procedure? f) (not (logbit? (length all) (procedure-arity-mask f))))
        ($arity-fail f (length all)))
      ;; A tail call that names apply itself goes on to f, which apply tail-calls.
      (cond [(eq? jtf-ta $apply) (set! jtf-ta f)] [(eq? jtf-tb $apply) (set! jtf-tb f)])
      (apply $call f all)))

  ;; Janet lets data structures and keywords sit in call position.
  (define ($call f . args)
    (cond [(procedure? f) (apply f args)]
          [else ($apply-ds f args)]))
  ;; A keyword callee is a method call (vm.c resolve_method): (:m obj & args) calls
  ;; (get obj :m) with obj and args. Other data called with one argument is looked up as in
  ;; janet_method_invoke: collections index by the argument, anything else is a key into it.
  (define $method
    (case-lambda
      [(name x) (let ([m ($method-of name x)]) (if (procedure? m) (m x) ($apply-ds1 m x)))]
      [(name x a) (let ([m ($method-of name x)]) (if (procedure? m) (m x a) ($call m x a)))]
      [(name x a b) (let ([m ($method-of name x)]) (if (procedure? m) (m x a b) ($call m x a b)))]
      [(name x . args) (apply $call ($method-of name x) x args)]
      [(name) (jfail "method call (~a) takes at least 1 argument, got 0" ($describe name))]))
  ;; $apply-ds of one argument: a lookup in f, for the data that has nothing before it.
  (define ($apply-ds1 f a)
    (if (or (jarray? f) (vector? f) (jdict? f) (string? f) (jbuffer? f)) ($in f a) ($apply-ds f (list a))))
  (define ($apply-ds f args)
    (cond [(jkw? f) (apply $method f args)]
          [(and (jext? f) (jext-op f 2)) => (lambda (c) (apply c f args))]
          [(not (and (pair? args) (null? (cdr args))))
           (jfail "~a called with ~a arguments, possibly expected 1" ($describe f) (length args))]
          [(or (jdict? f) (jarray? f) (vector? f) (pair? f) (null? f) (string? f) (jbuffer? f) (jproc? f) (abstract? f)) ($in f (car args))]
          ;; janet_in on the argument: it must be a data structure.
          [(or (jdict? (car args)) (jarray? (car args)) (vector? (car args)) (pair? (car args)) (null? (car args))
               (string? (car args)) (symbol? (car args)) (jkw? (car args)) (jbuffer? (car args)) (jfiber? (car args)) (abstract? (car args)))
           ($in (car args) f)]
          [else (jfail "expected string, symbol, keyword, array, tuple, table, struct or buffer, got ~a" ($describe (car args)))]))
  (define (abstract-get-able? x) (or (jproc? x) (jstream? x) (jsock? x) (jaddr? x) (jfile? x) (jrng? x) (jpeg? x) (jchan? x) (jtchan? x) (jint? x) (jparser? x)))

  ;; ---- predicates & types ---------------------------------------------------
  (define ($not x) (not (jtruthy x)))
  (define ($nil? x) (eq? x jnil))
  (define ($number? x) (number? x))
  (define ($string? x) (string? x))
  (define ($keyword? x) (jkw? x))
  (define ($symbol? x) (symbol? x))
  (define ($array? x) (jarray? x))
  (define ($tuple? x) (or (vector? x) (pair? x)))
  (define ($table? x) (table? x))
  (define ($struct? x) (struct? x))
  ;; boot.janet: (= (type x) :function), false for the core's C functions.
  (define ($function? x) (and (procedure? x) (not ($cfunction? x))))
  (define ($fiber? x) (jfiber? x))
  (define ($buffer? x) (jbuffer? x))
  ;; boot.janet's do-compare: a :compare method of x, else one of y (negated), else cmp.
  (define (poly-compare x y)
    (let* ([f ($get x ($kw "compare"))] [fr (if (jtruthy f) ($call f x y) jnil)])
      (if (jtruthy fr) fr
          (let* ([g ($get y ($kw "compare"))] [gr (if (jtruthy g) ($- ($call g y x)) jnil)])
            (if (jtruthy gr) gr (jcompare x y))))))
  ;; boot.janet: (= 0 (compare 0 (mod x 2))) and (= 0 (compare 1 (mod x 2))), so any value
  ;; with a mod works and a non-integer is neither.
  (define ($even? x) (if (fixnum? x) (fxeven? x) ($= 0 (poly-compare 0 ($mod x 2)))))
  (define ($odd? x) (if (fixnum? x) (fxodd? x) ($= 0 (poly-compare 1 ($mod x 2)))))
  ;; boot.janet: (= (compare x 0) 0), 1 and -1. cmp puts NaN above 0 and other types by type.
  (define ($zero? x) (if (number? x) (= x 0) ($= 0 (poly-compare x 0))))
  (define ($pos? x) (if (number? x) (not (or (= x 0) (< x 0))) ($= 1 (poly-compare x 0))))
  (define ($neg? x) (if (number? x) (< x 0) ($= -1 (poly-compare x 0))))
  (define ($type x)
    ($kw (cond [(eq? x jnil) "nil"] [(boolean? x) "boolean"] [(number? x) "number"] [(string? x) "string"]
               [(jkw? x) "keyword"] [(symbol? x) "symbol"] [(jarray? x) "array"] [($tuple? x) "tuple"]
               [(table? x) "table"] [(struct? x) "struct"] [(jbuffer? x) "buffer"] [(jfiber? x) "fiber"]
               [(procedure? x) (if ($cfunction? x) "cfunction" "function")] [(jfile? x) "core/file"] [(jpeg? x) "core/peg"] [(or (jchan? x) (jtchan? x)) "core/channel"] [(jproc? x) "core/process"] [(or (jstream? x) (jsock? x)) "core/stream"] [(jaddr? x) "core/socket-address"] [(jrng? x) "core/rng"] [(jparser? x) "core/parser"] [(jwatcher? x) "filewatch/watcher"] [(jlock? x) (jlock-type x)] [(jint? x) (int-type-name x)] [(jext? x) (jext-name x)] [else "abstract"])))
  (define gensym-counter 0)
  (define ($gensym)
    (set! gensym-counter (+ gensym-counter 1))
    (gensym-symbol gensym-counter))
  ;; symcache.c: six digits, 0 to 9, a to z and A to Z.
  (define (gensym-symbol n)
    (let ([digits "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"])
      (let loop ([i 6] [n n] [acc '()])
        (if (fx= i 0)
            (string->symbol (list->string (cons #\_ acc)))
            (loop (fx- i 1) (quotient n 62) (cons (string-ref digits (modulo n 62)) acc))))))

  ;; ---- printing ---------------------------------------------------------------
  ;; Janet's pp.c: zero prints as 0, integral values within +/-2^53 as "%.0f", anything else
  ;; as C "%.15g" (15 significant digits, trailing zeros dropped, exponent of at least two digits).
  ;; The IEEE sign bit, which C's printf shows on a NaN ("-nan"), as on x86 for 0/0.
  ;; macOS's libc prints every NaN as "nan", ignoring the sign bit.
  (define nan-shows-sign? (let ([mt (symbol->string (machine-type))])
                            (not (and (>= (string-length mt) 3)
                                      (string=? "osx" (substring mt (- (string-length mt) 3) (string-length mt)))))))
  (define (flsign-bit? x)
    (let ([bv (make-bytevector 8)])
      (bytevector-ieee-double-native-set! bv 0 x)
      (fx= 1 (fxsrl (bytevector-u8-ref bv (if (eq? (native-endianness) (endianness little)) 7 0)) 7))))
  ;; number->string, without the port Chez prints digits to.
  (define (fixnum->string n)
    (if (or (fx> n 999999999999999999) (fx< n -999999999999999999))
        (number->string n)
        (let* ([a (fxabs n)] [k (let loop ([a a] [k (if (fx< n 0) 2 1)]) (if (fx< a 10) k (loop (fxquotient a 10) (fx+ k 1))))] [s (make-string k #\-)])
          (let loop ([a a] [i (fx- k 1)])
            (let ([q (fxquotient a 10)])
              (string-set! s i (integer->char (fx+ 48 (fx- a (fx* q 10)))))
              (if (fx= q 0) s (loop q (fx- i 1))))))))
  (define (num->string x)
    (cond [(fixnum? x) (fixnum->string x)]
          [(and (exact? x) (integer? x)) (number->string x)]
          [(and (exact? x) (rational? x)) (num->string (inexact x))]
          [(not (flonum? x)) (number->string x)]
          [(flnan? x) (if (and nan-shows-sign? (flsign-bit? x)) "-nan" "nan")]
          [(fl= x +inf.0) "inf"]
          [(fl= x -inf.0) "-inf"]
          [(fl= x 0.0) "0"]
          [(and (flinteger? x) (fl<= (flabs x) 9007199254740992.0)) (fixnum->string (flonum->fixnum x))]
          [else (let-values ([(ds e) (exp-digits (flabs x) 14)])
                  (let ([s (general-digits ds e 15 #f #f)]) (if (fl< x 0.0) (string-append "-" s) s)))]))
  ;; ---- Janet's three renderings (pp.c) ----------------------------------------
  ;; to-string (print, string): nil is empty, no sigils, reference types opaque.
  ;; describe (janet_description): like to-string, but nil, strings and keywords print as source.
  ;; pretty (%q/%p): describe, except arrays, tuples, structs and tables show their contents.

  ;; janet_escape_string_impl: the byte string s in quotes. An escape is a backslash and one
  ;; character, or \xHH.
  (define (escape-string s)
    (define (escape c)   ; the character after the backslash, #f for a plain byte, or #\x
      (case c
        [(34) #\"] [(10) #\n] [(13) #\r] [(0) #\0] [(12) #\f] [(11) #\v] [(7) #\a] [(8) #\b] [(27) #\e] [(92) #\\] [(9) #\t]
        [else (if (or (fx< c 32) (fx> c 126)) #\x #f)]))
    (define (hex d) (string-ref "0123456789ABCDEF" d))
    (let* ([n (string-length s)]
           [extra (let loop ([i 0] [k 0])
                    (if (fx= i n) k
                        (let ([c (char->integer (string-ref s i))])
                          (loop (fx+ i 1)
                                (if (and (fx<= 32 c 126) (not (fx= c 34)) (not (fx= c 92))) k
                                    (fx+ k (if (eq? (escape c) #\x) 3 1)))))))]
           [out (make-string (fx+ n extra 2) #\")])
      (if (fx= extra 0)
          (string-copy! s 0 out 1 n)
          (let loop ([i 0] [k 1])
            (when (fx< i n)
              (let* ([ch (string-ref s i)] [c (char->integer ch)] [e (escape c)])
                (cond [(not e) (string-set! out k ch) (loop (fx+ i 1) (fx+ k 1))]
                      [else
                       (string-set! out k #\\)
                       (string-set! out (fx+ k 1) e)
                       (if (eq? e #\x)
                           (begin (string-set! out (fx+ k 2) (hex (fxsrl c 4)))
                                  (string-set! out (fx+ k 3) (hex (fxlogand c 15)))
                                  (loop (fx+ i 1) (fx+ k 4)))
                           (loop (fx+ i 1) (fx+ k 2)))])))))
      out))
  (define (ref-type-name x)
    (cond [(jarray? x) "array"] [(or (vector? x) (pair? x) (null? x)) "tuple"]
          [(table? x) "table"] [(jdict? x) "struct"] [(jfiber? x) "fiber"]
          [(procedure? x) "function"] [(jfile? x) "core/file"] [(jpeg? x) "core/peg"] [(or (jchan? x) (jtchan? x)) "core/channel"] [(jproc? x) "core/process"] [(or (jstream? x) (jsock? x)) "core/stream"] [(jaddr? x) "core/socket-address"] [(jrng? x) "core/rng"] [(jparser? x) "core/parser"] [(jwatcher? x) "filewatch/watcher"] [(jlock? x) (jlock-type x)] [(jint? x) (int-type-name x)] [(jext? x) (jext-name x)] [else "abstract"]))
  (define (int-type-name x) (if (eq? (jint-kind x) 's64) "core/s64" "core/u64"))
  (define (scalar-string x)
    (cond [(eq? x #t) "true"] [(eq? x #f) "false"]
          [(number? x) (num->string x)]
          [(string? x) x]
          [(jbuffer? x) (jbuffer->string x)]
          [(symbol? x) (symbol->string x)]
          [else #f]))
  (define $describe
    (case-lambda [(x) (describe1 x)] [xs (apply string-append (map describe1 xs))]))
  (define (describe1 x)
    (cond [(eq? x jnil) "nil"]
          [(string? x) (escape-string x)]
          [(jbuffer? x) (string-append "@" (escape-string (jbuffer->string x)))]
          [(jkw? x) (string-append ":" (jkw-name x))]
          [(jint? x) (string-append "<" (int-type-name x) " " (number->string (jint-v x)) ">")]
          [(and (jext? x) (jext-op x 3)) => (lambda (f) (string-append "<" (jext-name x) " " (f x) ">"))]
          [(scalar-string x) => (lambda (s) s)]
          [(procedure? x) (function-text x)]
          [else (opaque-name (ref-type-name x) x)]))
  ;; pp.c janet_to_string_b: a function prints as <function name> and a C function as
  ;; <cfunction name>; only a function without a name shows its address.
  (define (function-text f)
    (let ([n (or (bc-function-name f) (jfn-name f))])
      (cond [(core-cfunction? f) (string-append "<cfunction " (symbol->string (core-function-name f)) ">")]
            [n (string-append "<function " n ">")]
            [(core-function-name f)
             => (lambda (n) (string-append (if (janet-cfunction-name? n) "<cfunction " "<function ") (symbol->string n) ">"))]
            [else (opaque-name (if ($cfunction? f) "cfunction" "function") f)])))
  ;; A builtin that is a C function in Janet, unless it carries another function's name.
  (define (core-cfunction? f)
    (let ([c (core-function-name f)] [n (jfn-name f)])
      (and c (janet-cfunction-name? c) (or (not n) (string=? n (symbol->string c))))))
  (define (bc-function-name f)
    (let ([info (bc-function-info f)]) (and info (let ([n (bcdef-name (car info))]) (and (string? n) n)))))

  ;; janet_compare's total order: by type (JanetType enum order), then by value; reference
  ;; types by identity, for which the stand-in address serves.
  (define (type-rank x)
    (cond [(number? x) 0] [(eq? x jnil) 1] [(boolean? x) 2] [(jfiber? x) 3] [(string? x) 4]
          [(symbol? x) 5] [(jkw? x) 6] [(jarray? x) 7] [(or (vector? x) (pair? x) (null? x)) 8]
          [(table? x) 9] [(jdict? x) 10] [(jbuffer? x) 11] [(procedure? x) (if (core-function? x) 13 12)] [else 14]))
  ;; Janet orders functions before cfunctions; the core registry names the builtins.
  (define (core-function? f)
    (fill-core-registry!)
    (and (table-lookup $make-image-dict f #f) #t))
  (define (core-function-name f)
    (fill-core-registry!)
    (let ([n (table-lookup $make-image-dict f #f)]) (and (symbol? n) n)))
  ;; The Janet name of a compiled function (lowering binds a named fn as $:name), or #f.
  (define (jfn-name f)
    (or (and (procedure? f) (hashtable-ref fn-names f #f))
        (let ([info (bc-function-info f)]) (and info (car info) (string? (bcdef-name (car info))) (bcdef-name (car info))))
        (let* ([n (and (procedure? f) (($primitive $code-name) (($primitive $closure-code) f)))]
               [len (if (string? n) (string-length n) 0)])
          (cond [(and (fx> len 2) (char=? (string-ref n 0) #\$) (char=? (string-ref n 1) #\:)) (shown-name n 2)]
                ;; A closure is "%janet-envs-N name" (see lower.sls, build-lambda).
                [(and (fx> len 12) (string=? (substring n 0 12) "%janet-envs-"))
                 (let ([s (shown-name n 12)]) (and (fx< (string-length s) (fx- len 12)) s))]
                [else #f]))))
  ;; The Janet name in a Scheme name from index i: what follows its first space, if it has one
  ;; (lower.sls, scheme-name).
  (define (shown-name n i)
    (let loop ([j i])
      (cond [(fx= j (string-length n)) (substring n i j)]
            [(char=? (string-ref n j) #\space) (substring n (fx+ j 1) (string-length n))]
            [else (loop (fx+ j 1))])))
  ;; Names given to functions whose code is named otherwise: the ports of boot.janet's macros.
  (define fn-names (make-weak-eq-hashtable))
  (define (jfn-named! f name) (hashtable-set! fn-names f name) f)
  ;; The arity masks of case-lambdas made by Chez's interpreter, whose own accept any count
  ;; above the least (interpreter-marks).
  (define fn-masks (make-weak-eq-hashtable))
  (define (jfn-mask! f mask) (hashtable-set! fn-masks f mask) f)
  (define (jfn-mask f)
    (or (hashtable-ref fn-masks f #f)
        (let ([mask (procedure-arity-mask f)])
          (or (and (eqv? mask -1)
                   (let ([info (bc-function-info f)])
                     (and info (car info)
                          (let ([below (lambda (n) (- (ash 1 n) 1))] [lo (bcdef-min-arity (car info))] [hi (bcdef-max-arity (car info))])
                            (if (= hi 2147483647) (- (ash 1 lo)) (- (below (+ hi 1)) (below lo)))))))
              mask))))
  ;; The error for calling f with n arguments: vm.c's for a function (expected def->arity,
  ;; here the parameters the arity mask shows), janet_arity/janet_fixarity's for a builtin.
  ;; corelib.c builds these with janet_quick_asm: they are functions, reported as vm.c does.
  (define quick-asm-names '(apply cmp next propagate debug error yield cancel resume in get put length bnot))
  (define (arity-error-text f n)
    (let* ([m (jfn-mask f)]
           [lo (let loop ([i 0]) (if (or (logbit? i m) (fx> i 64)) i (loop (fx+ i 1))))]
           [hi (if (< m 0) -1 (fx- (integer-length m) 1))]
           [ki (jkeys-fn-info f)])
      ;; Builtins that boot.janet defines (inc, odd?, ...) are functions in Janet too.
      (if (and (core-cfunction? f) (not (memq (core-function-name f) quick-asm-names)))
          (cond [(fx= lo hi) (format "arity mismatch, expected ~a, got ~a" lo n)]
                [(< n lo) (format "arity mismatch, expected at least ~a, got ~a" lo n)]
                [else (format "arity mismatch, expected at most ~a, got ~a" hi n)])
          (format "~a called with ~a argument~a, expected ~a"
                  (if (and (core-function? f) (not (jfn-name f)))
                      (format "<function ~a>" (core-function-name f))
                      ($describe f))
                  n (if (eqv? n 1) "" "s")
                  (cond [ki (vector-ref ki 0)] [(fx>= hi 0) hi] [else lo])))))
  ;; janet_call (C code calling a function, as peg.c does) reports a wrong argument count of
  ;; a Janet function with its own wording; a core function reports as it always does.
  (define (capi-call f args)
    (let ([n (length args)])
      (if (and (procedure? f) (not (logbit? n (jfn-mask f))) (not (core-function? f)))
          (let* ([m (jfn-mask f)]
                 [lo (let loop ([i 0]) (if (or (logbit? i m) (fx> i 64)) i (loop (fx+ i 1))))]
                 [hi (if (< m 0) -1 (fx- (integer-length m) 1))])
            (cond [(fx= lo hi) (jfail "arity mismatch in ~a, expected ~a, got ~a" ($describe f) lo n)]
                  [(< n lo) (jfail "arity mismatch in ~a, expected at least ~a, got ~a" ($describe f) lo n)]
                  [else (jfail "arity mismatch in ~a, expected at most ~a, got ~a" ($describe f) hi n)]))
          (apply f args))))
  (define $arity-fail
    (case-lambda
      [(f n) (jerror-raise (arity-error-text f n))]
      [(f n expected) (jfail "~a called with ~a argument~a, expected ~a" ($describe f) n (if (eqv? n 1) "" "s") expected)]))
  ;; pp.c prints a dictionary's entries in janet_compare order of the keys (janet_sorted_keys).
  (define (entry<? a b) (fx< (jcompare (car a) (car b)) 0))
  ;; ---- pretty printing: a port of pp.c janet_pretty_one ------------------------
  ;; Works on UTF-8 bytes like Janet. Every separator is first written as a newline plus
  ;; indentation; `backtrack!` then folds a just-closed collection back onto one line when it
  ;; fits in `width` columns. One-line mode writes spaces instead.
  (define array-limit 160)
  (define dict-limit 30)
  (define dict-keysort-limit 2000)
  ;; pp.c janet_pretty_colors, by Janet type, for the colored conversions (%P %Q %M %N).
  (define (pretty-color x)
    (cond [(number? x) "\x1B;[32m"] [(or (string? x) (jbuffer? x)) "\x1B;[35m"]
          [(symbol? x) "\x1B;[34m"] [(jkw? x) "\x1B;[33m"] [else "\x1B;[36m"]))
  ;; self is the buffer the result goes to, if any, and (self-text) how it is shown.
  (define (pretty x trunc? oneline? width depth color? self self-text)
    (let ([buf (make-bytevector 64)] [count 0] [align 0] [leaf-align 0] [depth depth]
          [seen (make-eq-hashtable)])
      (define (push-byte! b)
        (when (fx= count (bytevector-length buf))
          (let ([nb (make-bytevector (fx* 2 count))]) (bytevector-copy! buf 0 nb 0 count) (set! buf nb)))
        (bytevector-u8-set! buf count b)
        (set! count (fx+ count 1)))
      (define (push-string! str)
        (let ([bv (s->bv str)])
          (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv))) (push-byte! (bytevector-u8-ref bv i)))
          (bytevector-length bv)))
      (define (backtrack!)
        (when (and (not oneline?) (fx> count 0) (memv (bytevector-u8-ref buf (fx- count 1)) '(41 125 93)))
          (let loop ([offset (fx- count 1)] [columns width] [removed 0] [al 0])
            (let* ([continue-at
                    (lambda (offset columns removed al)
                      (let ([columns (fx- columns 1)])
                        (and (fx> columns 0) (loop (fx- offset 1) columns removed al))))]
                   [continue (lambda (columns removed al) (continue-at offset columns removed al))])
              (cond
                [(fx< offset 0) (collapse! 0 removed)]
                [(fx= (bytevector-u8-ref buf offset) 10)
                 (if (fx< al leaf-align)
                     (collapse! (fx+ offset 1) removed)
                     (continue (fx+ columns al) (fx+ removed al) 0))]
                [(fx= (bytevector-u8-ref buf offset) 32) (continue columns removed (fx+ al 1))]
                ;; As pp.c, a color sequence (ESC[0m or ESC[3Nm) counts as one column.
                [(and color? (fx= (bytevector-u8-ref buf offset) 109) (fx>= offset 3) (seq-at? (fx- offset 3) "\x1B;[0m"))
                 (set! offset (fx- offset 3)) (continue (fx+ columns 1) removed 0)]
                [(and color? (fx= (bytevector-u8-ref buf offset) 109) (fx>= offset 4) (seq-at? (fx- offset 4) "\x1B;[3"))
                 (set! offset (fx- offset 4)) (continue (fx+ columns 1) removed 0)]
                [else (continue columns removed 0)])))))
      (define (seq-at? at str)
        (let ([n (string-length str)])
          (let loop ([i 0])
            (or (fx= i n)
                (and (fx= (bytevector-u8-ref buf (fx+ at i)) (char->integer (string-ref str i))) (loop (fx+ i 1)))))))
      (define (colored! color thunk)
        (when color? (push-string! color))
        (thunk)
        (when color? (push-string! "\x1B;[0m")))
      ;; Rewrite buf[from..] with each newline and the indentation after it replaced by one space.
      (define (collapse! from removed)
        (let ([old-count count])
          (set! count (fx- count removed))
          (let loop ([i from] [offset from])
            (when (fx< i count)
              (if (fx= (bytevector-u8-ref buf offset) 10)
                  (begin (bytevector-u8-set! buf i 32)
                         (let skip ([o (fx+ offset 1)])
                           (if (and (fx< o old-count) (fx= (bytevector-u8-ref buf o) 32)) (skip (fx+ o 1))
                               (loop (fx+ i 1) o))))
                  (begin (bytevector-u8-set! buf i (bytevector-u8-ref buf offset))
                         (loop (fx+ i 1) (fx+ offset 1))))))))
      (define (newline-to! a)
        (if oneline?
            (push-byte! 32)
            (begin (backtrack!)
                   (push-byte! 10)
                   (set! align a) (set! leaf-align a)
                   (do ([i 0 (fx+ i 1)]) ((fx= i a)) (push-byte! 32)))))
      (define (items! xs a)
        (let loop ([xs xs] [first? #t])
          (unless (null? xs)
            (unless first? (newline-to! a))
            (if (eq? (car xs) 'ellipsis)
                (begin (push-string! "...") (set! align (fx+ align 3)))
                (one (car xs)))
            (loop (cdr xs) #f))))
      (define (one x)
        (cond
          [(and (not (or (eq? x jnil) (number? x) (symbol? x) (boolean? x))) (hashtable-ref seen x #f))
           => (lambda (id)
                (colored! "\x1B;[36m"
                  (lambda ()
                    (push-string! "<cycle ")
                    (set! align (fx+ align 8 (push-string! (number->string id))))
                    (push-byte! 62))))]
          [else
           (let ([track? (not (or (eq? x jnil) (number? x) (symbol? x) (boolean? x)))])
             (when track? (hashtable-set! seen x (hashtable-size seen)))
             (cond
               [(or (jarray? x) (vector? x) (pair? x) (null? x))
                (let* ([xs ($->list x)] [n (length xs)]
                       [start (cond [(jarray? x) "@["] [(bracket-tuple? x) "["] [else "("])])
                  (push-string! start)
                  (set! align (fx+ align (string-length start)))
                  (let ([a align])
                    (set! leaf-align a)
                    (set! depth (fx- depth 1))
                    (if (fx= depth 0)
                        (begin (push-string! "...") (set! align (fx+ align 3)))
                        (items! (if (and trunc? (> n array-limit))
                                    (append (list-head xs 3) '(ellipsis) (list-tail xs (- n 3)))
                                    xs)
                                a))
                    (set! depth (fx+ depth 1)))
                  (push-byte! (if (string=? start "(") 41 93))
                  (set! align (fx+ align 1)))]
               [(jdict? x)
                (when (table? x)
                  (set! align (fx+ align 1))
                  (push-byte! 64))
                (let* ([p (jdict-proto x)]
                       [name (and p (table-lookup p ($kw "_name") #f))]
                       [name (cond [(string? name) name] [(jkw? name) (jkw-name name)]
                                   [(symbol? name) (symbol->string name)] [(jbuffer? name) (jbuffer->string name)]
                                   [else #f])])
                  (when name (colored! "\x1B;[34m" (lambda () (set! align (fx+ align (push-string! name)))))))
                (push-byte! 123)
                (set! align (fx+ align 1))
                (let ([a align] [es (dict-list x cons)])
                  (set! leaf-align a)
                  (set! depth (fx- depth 1))
                  (if (fx= depth 0)
                      (begin (push-string! "...") (set! align (fx+ align 3)))
                      (let* ([es (if (> (length es) dict-keysort-limit) es (list-sort entry<? es))]
                             [cut? (and trunc? (> (length es) dict-limit))]
                             [es (if cut? (list-head es dict-limit) es)])
                        (let loop ([es es] [first? #t])
                          (unless (null? es)
                            (unless first? (newline-to! a))
                            (one (caar es))
                            (push-byte! 32)
                            (set! align (fx+ align 1))
                            (one (cdar es))
                            (loop (cdr es) #f)))
                        (when cut?
                          (newline-to! a)
                          (push-string! "...")
                          (set! align (fx+ align 3)))))
                  (set! depth (fx+ depth 1)))
                (push-byte! 125)
                (set! align (fx+ align 1))]
               [else (colored! (pretty-color x) (lambda () (set! align (fx+ align (push-string! (if (and (jbuffer? x) (eq? x self)) (self-text) ($describe x)))))))])
             (when track? (hashtable-delete! seen x)))]))
      (one x)
      (backtrack!)
      (let ([out (make-bytevector count)]) (bytevector-copy! buf 0 out 0 count) (bv->s out))))
  ;; A tuple built by `[...]` at run time is an ordinary tuple, as in Janet; only a quoted or
  ;; `tuple/brackets` tuple keeps its brackets. Those are the immutable vectors.
  ;; An empty bracket tuple is the canonical empty immutable vector, where Chez keeps it apart
  ;; from the empty vector a paren tuple uses.
  (define empty-brackets-distinct? (not (eq? (vector) (vector->immutable-vector (vector)))))
  (define (bracket-tuple? x)
    (and (vector? x) (not (mutable-vector? x)) (or (fx> (vector-length x) 0) empty-brackets-distinct?)))
  (define ($tuple/brackets . xs) (vector->immutable-vector (list->vector xs)))
  ;; boot.janet: (printf (dyn *pretty-format* "%q") x)
  (define ($pp x) ($printf ($dyn ($kw "pretty-format") "%q") x) ($flush))
  (define (join-strs strs) (if (null? strs) "" (fold-left (lambda (a s) (string-append a " " s)) (car strs) (cdr strs))))
  ;; Janet's string/print conversion (pp.c janet_to_string_b): nil is empty, keywords and symbols
  ;; lose their sigil, and reference types print as `<type 0xADDRESS>`; only describe shows contents.
  (define (to-string x)
    (cond [(string? x) x]
          [(fixnum? x) (fixnum->string x)]
          [(eq? x jnil) ""]
          [(jkw? x) (jkw-name x)]
          [(jint? x) (number->string (jint-v x))]
          [(and (jext? x) (jext-op x 3)) => (lambda (f) (f x))]
          [(procedure? x) (function-text x)]
          [else (or (scalar-string x) (opaque-name (ref-type-name x) x))]))
  ;; An error's value in a stack trace, printed by debug.c as a C string: it ends at a NUL.
  (define (error-text x)
    (let* ([s (to-string x)] [n (string-length s)])
      (let loop ([i 0]) (cond [(fx= i n) s] [(char=? (string-ref s i) #\nul) (substring s 0 i)] [else (loop (fx+ i 1))]))))
  ;; Addresses, as Janet prints them. Janet's objects never move, so an object prints the same
  ;; address for its whole life and no two live objects share one. Chez's collector moves
  ;; objects, so the address is taken from an identity cell bound to the object in a weak table.
  ;; Where the system offers immobile allocation (Chez 10: box-immobile), the cell is an
  ;; immobile box: a real heap address that never moves, is unique among live cells by
  ;; construction, and is reclaimed together with its object. Without it (Chez 9.5), the address
  ;; is the object's own at first print, probed forward past addresses still shown for live
  ;; objects. Neither path pins anything.
  (define shown-address (make-weak-eq-hashtable))
  (define make-anchor
    (and (top-level-bound? 'box-immobile) (top-level-value 'box-immobile)))
  (define address-owner (make-eqv-hashtable))   ; fallback: address -> weak pair holding its object
  (define owner-limit 1024)
  (define (prune-owners!)
    (let-values ([(ks vs) (hashtable-entries address-owner)])
      (vector-for-each (lambda (k w) (when (bwp-object? (car w)) (hashtable-delete! address-owner k))) ks vs))
    (set! owner-limit (max 1024 (* 2 (hashtable-size address-owner)))))
  (define (aligned-address o) (let ([raw (#%$object-address o 0)]) (- raw (logand raw 7))))
  (define (object-address x)
    (let ([v (hashtable-ref shown-address x #f)])
      (cond [(box? v) (aligned-address v)]
            [v v]
            [make-anchor (let ([b (make-anchor #f)]) (hashtable-set! shown-address x b) (aligned-address b))]
            [else
             (let loop ([a (aligned-address x)])
               (let ([w (hashtable-ref address-owner a #f)])
                 (if (and w (not (bwp-object? (car w))))
                     (loop (+ a 16))
                     (begin
                       (when (>= (hashtable-size address-owner) owner-limit) (prune-owners!))
                       (hashtable-set! address-owner a (weak-cons x '()))
                       (hashtable-set! shown-address x a)
                       a))))])))
  (define (opaque-name type x)
    (let ([hex (string-upcase (number->string (object-address x) 16))])
      (string-append "<" type " 0x"
                     (if (< (string-length hex) 12) (string-append (make-string (- 12 (string-length hex)) #\0) hex) hex)
                     ">")))
  (define $string
    (case-lambda
      [(a) (string-copy (to-string a))]
      [(a b) (string-append (to-string a) (to-string b))]
      [(a b c) (string-append (to-string a) (to-string b) (to-string c))]
      [xs (apply string-append (map to-string xs))]))
  ;; cfun_io_print_impl_x (io.c): the destination is a buffer (appended to one item at a
  ;; time, so printing a buffer into itself sees its growth), a function (called with a fresh
  ;; buffer), a core/file, or nil for the default port; other abstract values swallow output.
  ;; items get where to write once the destination is known: a buffer or a procedure (emit!).
  (define (print-to dest dflt items newline?)
    (let* ([items (if newline? (append items (list (lambda (to) (emit! to "\n")))) items)]
           [all (lambda () (pieces->string (lambda (to) (for-each (lambda (w) (w to)) items))))])
      (cond [(jbuffer? dest) (for-each (lambda (w) (w dest)) items)]
            [(and (procedure? dest) (not ($cfunction? dest))) (call-coerced dest (string->jbuffer (all)))]
            [(eq? dest jnil)
             (unless dflt (jfail "cannot print to nil"))
             (dflt (all))]
            [(jfile? dest) ($file/write dest (all))]
            [($abstract? dest) (void)]
            [else (jfail "cannot print to ~a" ($describe dest))])
      jnil))
  (define (stdout-port s) (display s))
  (define (stderr-port s) (to-stderr s))
  (define (lazy-strings xs) (map (lambda (x) (lambda (to) (emit! to (to-string x)))) xs))
  (define (emit! to s) (if (jbuffer? to) (jbuffer-append-string! to s) (to s)))
  ;; The strings that write gives to its argument, as one.
  (define (pieces->string write)
    (let ([pieces '()]) (write (lambda (s) (set! pieces (cons s pieces)))) (apply string-append (reverse pieces))))
  (define ($prin . xs) (print-to ($dyn ($kw "out")) stdout-port (lazy-strings xs) #f))
  (define ($print . xs) (print-to ($dyn ($kw "out")) stdout-port (lazy-strings xs) #t))
  (define-cfun ($xprin to . xs) (1 #f) (print-to to #f (lazy-strings xs) #f))
  (define-cfun ($xprint to . xs) (1 #f) (print-to to #f (lazy-strings xs) #t))
  ;; string.c janet_string_join: every part must be a byte sequence. The length is computed
  ;; first, then each part is copied from where it is.
  (define-cfun ($string/join parts . sep) (1 2 indexed bytes)
    (let* ([sep (if (null? sep) "" (string-of 1 (car sep)))] [sl (string-length sep)])
      (with-elements (v n) parts
        (define (part i)   ; a string, or a buffer
          (let ([x (vector-ref v i)])
            (cond [(or (string? x) (jbuffer? x)) x]
                  [(byte-seq? x) (string-of 0 x)]
                  [else (jfail "item ~a of parts is not a byte sequence, got ~a" i ($describe x))])))
        (define (size x) (if (string? x) (string-length x) (jbuffer-len x)))
        (let ([out (make-string (let loop ([i 0] [total 0])
                                  (if (fx= i n) (if (fx= n 0) 0 (fx+ total (fx* sl (fx- n 1))))
                                      (loop (fx+ i 1) (fx+ total (size (part i)))))))])
          (let loop ([i 0] [at 0])
            (if (fx= i n) out
                (let* ([at (if (fx= i 0) 0 (begin (if (fx= sl 1) (string-set! out at (string-ref sep 0)) (string-copy! sep 0 out at sl)) (fx+ at sl)))] [x (part i)] [k (size x)])
                  (if (string? x) (string-copy! x 0 out at k) (bytes->chars! (jbuffer-bytes x) 0 out at k))
                  (loop (fx+ i 1) (fx+ at k)))))))))
  (define (bytes-of who x)
    (cond [(string? x) (s->bv x)]
          [(jbuffer? x) (let ([out (make-bytevector (jbuffer-len x))])
                          (bytevector-copy! (jbuffer-bytes x) 0 out 0 (jbuffer-len x)) out)]
          [(symbol? x) (s->bv (symbol->string x))]
          [(jkw? x) (s->bv (jkw-name x))]
          ;; who is an argument slot (janet_getbytes's error) or, for callers not yet
          ;; matched to the C source, the function name.
          [(fixnum? who) (jfail "bad slot #~a, expected string, symbol, keyword or buffer, got ~a" who ($describe x))]
          [else (jfail "~a: expected string, got ~a" who ($describe x))]))
  ;; bytes-of as a string: a string itself, not a copy of it.
  (define (string-of who x)
    (cond [(string? x) x]
          [(jbuffer? x) (jbuffer->string x)]
          [(symbol? x) (symbol->string x)]
          [(jkw? x) (jkw-name x)]
          [else (bytes-of who x)]))
  ;; A byte sequence as a text and its length.
  (define-syntax with-text
    (syntax-rules ()
      [(_ (t n) who x body ...)
       (let* ([v x] [t (if (jbuffer? v) (jbuffer-bytes v) (string-of who v))] [n (if (jbuffer? v) (jbuffer-len v) (string-length t))])
         body ...)]))
  ;; capi.c's janet_getinteger.
  (define (int32-arg slot x0)
    (define x (z0 x0))
    (unless (and (fixnum? x) (fx<= -2147483648 x 2147483647))
      (jfail "bad slot #~a, expected 32 bit signed integer, got ~a" slot ($describe x)))
    x)
  (define (bv-sub b from to)
    (let ([out (make-bytevector (fx- to from))]) (bytevector-copy! b from out 0 (fx- to from)) out))
  ;; Janet's slice index rule: negative indices count from the end, -1 being the length.
  ;; capi.c's janet_getstartrange/janet_getendrange: which is "start" or "end", slot the
  ;; argument position for janet_getinteger's error.
  (define (slice-index which slot i0 n dflt)
    (define i (z0 i0))
    (cond [(eq? i jnil) dflt]
          [(not (and (fixnum? i) (fx<= -2147483648 i 2147483647)))
           (jfail "bad slot #~a, expected 32 bit signed integer, got ~a" slot ($describe i))]
          [(or (fx< (fx+ n i 1) 0) (fx> i n)) (jfail "~a index ~a out of range [~a,~a]" which i (fx- -1 n) n)]
          [(fx< i 0) (fx+ n i 1)]
          [else i]))
  (define-cfun ($string/slice s . opt) (first 1 3 bytes)
    (with-text (str n) 0 s
      (let* ([from (slice-index "start" 1 (if (pair? opt) (car opt) jnil) n 0)]
             [to (slice-index "end" 2 (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) jnil) n n)])
        (if (fx< to from) "" (text-piece str from to)))))
  ;; The first match of the non-empty string pat in the text t, from start to its length n, or #f.
  (define (text-find pat t start n)
    (let* ([m (string-length pat)] [end (fx- n m)] [c0 (string-ref pat 0)] [b0 (char->integer c0)])
      (define (here? i)
        (let cmp ([j 1]) (or (fx= j m) (and (fx= (char->integer (string-ref pat j)) (text-byte t (fx+ i j))) (cmp (fx+ j 1))))))
      ;; Unchecked: 0 <= i <= end, so i is below n.
      (if (string? t)
          (let loop ([i start])
            (cond [(#3%fx> i end) #f]
                  [(and (#3%char=? (#3%string-ref t i) c0) (here? i)) i]
                  [else (loop (#3%fx+ i 1))]))
          (let loop ([i start])
            (cond [(#3%fx> i end) #f]
                  [(and (#3%fx= (#3%bytevector-u8-ref t i) b0) (here? i)) i]
                  [else (loop (#3%fx+ i 1))])))))
  ;; string.c's kmp_init check, after both byte arguments have been fetched.
  (define (nonempty-pattern p)
    (when (fx= (string-length p) 0) (jfail "expected non-empty pattern"))
    p)
  ;; findsetup's optional start argument.
  (define (find-start slot opt)
    (if (pair? opt)
        (let ([i (int32-arg slot (car opt))])
          (when (fx< i 0) (jfail "expected non-negative start index"))
          i)
        0))
  (define-cfun ($string/find pat s . start) (2 3 bytes bytes)
    (let ([p (string-of 0 pat)])
      (with-text (t n) 1 s
        (let ([i (find-start 2 start)]) (or (text-find (nonempty-pattern p) t i n) jnil)))))
  (define-cfun ($string/find-all pat s . start) (2 3 bytes bytes)
    (let ([p (string-of 0 pat)])
      (with-text (t n) 1 s
        (let* ([i0 (find-start 2 start)] [p (nonempty-pattern p)])
          (let loop ([i i0] [acc '()])
            (let ([r (text-find p t i n)])
              (if r (loop (fx+ r 1) (cons r acc)) (list->jarray (reverse acc)))))))))
  (define-cfun ($string/has-prefix? pfx s) (2 2 bytes bytes)
    (let ([p (string-of 0 pfx)]) (with-text (t n) 1 s (text-at? p t 0 n))))
  ;; Whether the string p stands at index i of the text t of length n.
  (define (text-at? p t i n)
    (let ([m (string-length p)])
      (and (fx>= i 0) (fx<= (fx+ i m) n)
           (let loop ([j 0]) (or (fx= j m) (and (fx= (char->integer (string-ref p j)) (text-byte t (fx+ i j))) (loop (fx+ j 1))))))))
  (define ($string/has-suffix? sfx s)
    (let ([p (string-of 0 sfx)]) (with-text (t n) 1 s (text-at? p t (fx- n (string-length p)) n))))
  ;; (string/split delim s &opt start limit): limit caps the number of pieces.
  (define-cfun ($string/split delim s . opt) (2 4)
    (let* ([limit (if (and (pair? opt) (pair? (cdr opt))) (int32-arg 3 (cadr opt)) -1)]
           [d (string-of 0 delim)])
      (with-text (t n) 1 s
        (let* ([start (find-start 2 opt)] [d (nonempty-pattern d)] [m (string-length d)])
          ;; string.c: the search begins at start, but the first piece begins at 0.
          (let loop ([from start] [last 0] [count 1] [acc '()])
            (let ([r (and (not (fx= count limit)) (text-find d t from n))])
              (if r
                  (loop (fx+ r m) (fx+ r m) (fx+ count 1) (cons (text-piece t last r) acc))
                  (list->jarray (reverse (cons (text-piece t last n) acc))))))))))
  ;; string.c: the search begins at start; what precedes it is kept. The text is copied when it
  ;; is a buffer, which a replacement function may change.
  (define (replace-bytes pat sub s start all?)
    (let* ([p (string-of 0 pat)] [t (string-of 2 s)] [start (find-start 3 start)] [p (nonempty-pattern p)]
           [m (string-length p)] [n (string-length t)])
      ;; A non-byte replacement is stringified, as janet_to_string does.
      (define (text x) (if (byte-seq? x) (string-of 2 x) ($string x)))
      (define fixed #f)
      (define (replacement) (if (procedure? sub) (text (sub pat)) (or fixed (begin (set! fixed (text sub)) fixed))))
      ;; found: (index . replacement) of each match, the last one first; size: the result's.
      (let loop ([from start] [found '()] [size n])
        (let ([r (and (or all? (null? found)) (text-find p t from n))])
          (if r
              (let ([x (replacement)]) (loop (fx+ r m) (cons (cons r x) found) (fx+ size (fx- (string-length x) m))))
              (let ([out (make-string size)])
                (let fill ([found found] [end n] [at size])   ; from the end: t up to end goes before at
                  (if (null? found)
                      (string-copy! t 0 out 0 end)
                      (let* ([r (caar found)] [x (cdar found)] [k (string-length x)] [at (fx- at (fx- end (fx+ r m)))])
                        (string-copy! t (fx+ r m) out at (fx- end (fx+ r m)))
                        (string-copy! x 0 out (fx- at k) k)
                        (fill (cdr found) r (fx- at k)))))
                out))))))
  (define-cfun ($keyword/slice s . opt) (first 1 3 bytes) ($kw (apply $string/slice s opt)))
  (define-cfun ($symbol/slice s . opt) (first 1 3 bytes) (string->symbol (apply $string/slice s opt)))
  (define-cfun ($string/replace pat sub s . start) (3 4) (replace-bytes pat sub s start #f))
  (define-cfun ($string/replace-all pat sub s . start) (3 4) (replace-bytes pat sub s start #t))
  ;; s with the letters from lo to hi (byte values) moved by `by`.
  (define (shift-letters s lo hi by)
    (let* ([t (string-of 0 s)] [n (string-length t)] [out (make-string n)])
      (do ([i 0 (#3%fx+ i 1)]) ((#3%fx= i n) out)   ; unchecked: i < n, the length of both
        (let ([c (#3%char->integer (#3%string-ref t i))])
          (#3%string-set! out i (#3%integer->char (if (#3%fx<= lo c hi) (#3%fx+ c by) c)))))))
  (define ($string/ascii-upper s) (shift-letters s 97 122 -32))
  (define ($string/ascii-lower s) (shift-letters s 65 90 32))
  ;; Default trim set as in string.c: space, \t, \r, \n, \v, \f.
  (define (trim who s set left? right?)
    (with-text (t n) 0 s
      (let* ([in? (if (pair? set)
                      (let* ([cs (string-of 1 (car set))] [k (string-length cs)])
                        (lambda (i)
                          (let ([c (integer->char (text-byte t i))])
                            (let find ([j 0]) (and (fx< j k) (or (char=? c (string-ref cs j)) (find (fx+ j 1))))))))
                      (lambda (i) (let ([c (text-byte t i)]) (or (fx= c 32) (fx<= 9 c 13)))))]
             [from (if left? (let loop ([i 0]) (if (and (fx< i n) (in? i)) (loop (fx+ i 1)) i)) 0)]
             [to (if right? (let loop ([i n]) (if (and (fx> i from) (in? (fx- i 1))) (loop (fx- i 1)) i)) n)])
        (text-piece t from to))))
  (define-cfun ($string/trim s . set) (1 2 bytes bytes) (trim 'string/trim s set #t #t))
  (define-cfun ($string/triml s . set) (1 2 bytes bytes) (trim 'string/triml s set #t #f))
  (define-cfun ($string/trimr s . set) (1 2 bytes bytes) (trim 'string/trimr s set #f #t))
  (define ($string/repeat s n)
    (let* ([t (string-of 0 s)] [n (int32-arg 1 n)] [m (string-length t)])
      (when (fx< n 0) (jfail "expected non-negative number of repetitions"))
      (let ([out (make-string (fx* n m))])
        (do ([i 0 (fx+ i 1)]) ((fx= i n) out) (string-copy! t 0 out (fx* i m) m)))))
  (define ($string/reverse s)
    (let* ([t (string-of 0 s)] [n (string-length t)] [out (make-string n)])
      (do ([i 0 (#3%fx+ i 1)]) ((#3%fx= i n) out)   ; unchecked: i < n, the length of both
        (#3%string-set! out i (#3%string-ref t (#3%fx- n i 1))))))
  (define ($string/bytes s) (list->vector (bytevector->u8-list (bytes-of 0 s))))
  (define ($string/from-bytes . bs)
    (bv->s (u8-list->bytevector (let loop ([bs bs] [i 0]) (if (null? bs) '() (cons (fxlogand (int32-arg i (car bs)) 255) (loop (cdr bs) (fx+ i 1))))))))
  ;; ---- C printf conversions for string/format (pp.c hands these to snprintf) ------
  ;; flags is a list of chars from "-+ #0"; width and prec are integers or #f.
  ;; What write appends to the buffer it is given.
  (define (written write)
    (let ([buf (make-jbuffer (make-bytevector 64) 0)]) (write buf) (jbuffer->string buf)))
  ;; Appends one item to buf. pp.c has snprintf write it into 256 bytes (MAX_ITEM).
  (define (put-field! buf flags width sign prefix body numeric?)
    (let* ([len (fx+ (string-length sign) (string-length prefix) (string-length body))]
           [gap (if (and width (fx> width len)) (fx- width len) 0)])
      (define (fill! byte) (do ([i 0 (fx+ i 1)]) ((fx= i gap)) (jbuffer-append-byte! buf byte)))
      (define (text! s) (unless (fx= (string-length s) 0) (jbuffer-append-string! buf s)))
      (define left? (memv #\- flags))
      (define zeros? (and (not left?) numeric? (memv #\0 flags)))
      (when (fx>= (fx+ len gap) 256) (jfail "format buffer overflow"))
      (unless (or left? zeros?) (fill! 32))
      (text! sign) (text! prefix)
      (when zeros? (fill! 48))
      (text! body)
      (when left? (fill! 32))))
  (define (sign-of neg? flags)
    (cond [neg? "-"] [(memv #\+ flags) "+"] [(memv #\space flags) " "] [else ""]))
  ;; 10^k, k >= 0.
  (define ten-powers (let ([v (make-vector 40)]) (do ([k 0 (fx+ k 1)]) ((fx= k 40) v) (vector-set! v k (expt 10 k)))))
  (define (ten^ k) (if (fx< k 40) (vector-ref ten-powers k) (expt 10 k)))
  ;; x * 10^k rounded to an integer, ties to even, for a finite x >= 0. Computed on x's integer
  ;; mantissa and power of two, as a ratio of integers it need not reduce.
  (define (round-scaled x k)
    (or (round-scaled-small x k) (round-scaled-any x k)))
  ;; The same in fixnums, or #f: for k from 0 to 18, a result below 10^18 and a fraction of at most
  ;; 90 bits. The fraction is three 30-bit digits, which are multiplied by up to 10^9 at a time.
  (define (round-scaled-small x k)
    (and (fx<= 0 k 18) (fl< x 1e18)
         (let*-values ([(i) (flonum->fixnum x)]
                       [(next) (lambda (f) (let* ([t (fl* f 1073741824.0)] [d (flonum->fixnum t)]) (values d (fl- t (fixnum->flonum d)))))]
                       [(a f) (next (fl- x (fixnum->flonum i)))]
                       [(b f) (next f)]
                       [(c f) (next f)])
           (and (fl= f 0.0) (fx< i (ten^ (fx- 18 k)))
                (let loop ([a a] [b b] [c c] [q i] [k k])
                  (if (fx= k 0)
                      (if (or (fx> a #x20000000) (and (fx= a #x20000000) (or (fx> (fxlogor b c) 0) (fxodd? q)))) (fx+ q 1) q)
                      (let* ([j (fxmin k 9)] [p (ten^ j)] [c (fx* c p)] [b (fx+ (fx* b p) (fxsrl c 30))] [a (fx+ (fx* a p) (fxsrl b 30))])
                        (loop (fxlogand a #x3fffffff) (fxlogand b #x3fffffff) (fxlogand c #x3fffffff)
                              (fx+ (fx* q p) (fxsrl a 30)) (fx- k j)))))))))
  (define (round-scaled-any x k)
    (let* ([d (decode-float x)] [m (vector-ref d 0)] [e (vector-ref d 1)]
           [num (let ([m (if (fx> k 0) (* m (ten^ k)) m)]) (if (fx> e 0) (bitwise-arithmetic-shift-left m e) m))]
           [bits (if (fx< e 0) (fx- e) 0)])
      (if (and (fx>= k 0) (fx= bits 0))
          num
          (let*-values ([(den) (bitwise-arithmetic-shift-left (if (fx< k 0) (ten^ (fx- k)) 1) bits)]
                        [(q r) (if (fx< k 0)
                                   (values (quotient num den) (remainder num den))
                                   (values (bitwise-arithmetic-shift-right num bits) (bitwise-and num (- den 1))))]
                        [(twice) (* 2 r)])
            (if (or (> twice den) (and (= twice den) (odd? q))) (+ q 1) q)))))
  ;; The first n of the decimal digits ds, the last f of them after a point, which is left out
  ;; when f is 0 unless point?.
  (define (point-digits ds n f point?)
    (let* ([whole (fx- n f)] [w (fxmax whole 1)] [p (if (or point? (fx> f 0)) 1 0)] [out (make-string (fx+ w p f) #\0)])
      (when (fx= p 1) (string-set! out w #\.))
      (if (fx> whole 0)
          (begin (string-copy! ds 0 out 0 whole) (string-copy! ds whole out (fx+ w p) f))
          (string-copy! ds 0 out (fx- (fx+ w p f) n) n))
      out))
  ;; How many of the last k of the first n digits of ds are zeros at their end.
  (define (end-zeros ds n k)
    (let loop ([z 0]) (if (and (fx< z k) (char=? (string-ref ds (fx- n z 1)) #\0)) (loop (fx+ z 1)) z)))
  ;; Exact decimal digits, rounding ties to even as glibc printf does on the binary value.
  (define (fmt-f x prec alt?)
    (let ([ds (num->string (round-scaled x prec))]) (point-digits ds (string-length ds) prec alt?)))
  ;; x >= 0 as printf's %e: the digit string (prec+1 digits) and the decimal exponent.
  (define (exp-digits x prec)
    (if (fl= x 0.0) (values (make-string (fx+ prec 1) #\0) 0)
        (let ([low (ten^ prec)] [high (ten^ (fx+ prec 1))])
          (define (at e) (round-scaled x (fx- prec e)))
          ;; The logarithm may be one off. The exponent is right when the digits are in [low, high):
          ;; high means one more, by size or by rounding up, and low itself may come from
          ;; rounding up a number whose exponent is one less.
          (let loop ([e (flonum->fixnum (flfloor (fl/ (fllog x) (fllog 10.0))))])
            (let ([m (at e)])
              (cond [(>= m high) (loop (fx+ e 1))]
                    [(< m low) (loop (fx- e 1))]
                    [(and (= m low) (< (at (fx- e 1)) high)) (loop (fx- e 1))]
                    [else (values (num->string m) e)]))))))
  ;; The first n digits of ds with a point after the first, and the exponent e.
  (define (exponent-digits ds n e alt? upper?)
    (string-append (point-digits ds n (fx- n 1) alt?)
                   (if upper? "E" "e") (if (fx< e 0) "-" "+") (if (fx< -10 e 10) "0" "") (num->string (fxabs e))))
  (define (fmt-e x prec alt? upper?)
    (let-values ([(ds e) (exp-digits x prec)]) (exponent-digits ds (string-length ds) e alt? upper?)))
  ;; %g with p significant digits, given them and the exponent: without #, no zeros at the end
  ;; of the fraction.
  (define (general-digits ds e p alt? upper?)
    (let ([n (string-length ds)])
      (define (zeros k) (if alt? 0 (end-zeros ds n k)))
      (if (and (fx> p e) (fx>= e -4))
          (let* ([f (fx- p 1 e)] [z (zeros f)]) (point-digits ds (fx- n z) (fx- f z) alt?))
          (exponent-digits ds (fx- n (zeros (fx- n 1))) e alt? upper?))))
  (define (fmt-g a prec alt? upper?)
    (let ([p (cond [(not prec) 6] [(fx= prec 0) 1] [else prec])])
      (let-values ([(ds e) (exp-digits a (fx- p 1))]) (general-digits ds e p alt? upper?))))
  (define (put-real! buf conv flags width prec x slot)
    (unless (real? x) (jfail "bad slot #~a, expected number, got ~a" slot ($describe x)))
    (let* ([x (inexact x)] [upper? (char<=? #\A conv #\Z)] [alt? (memv #\# flags)]
           [neg? (or (fl< x 0.0) (and (not (fl> x 0.0)) (flsign-bit? x) (or nan-shows-sign? (not (flnan? x)))))] [sign (sign-of neg? flags)])
      (if (or (flnan? x) (flinfinite? x))
          (put-field! buf flags width sign "" (let ([s (if (flnan? x) "nan" "inf")]) (if upper? (string-upcase s) s)) #f)
          (let* ([a (flabs x)]
                 [body (case (char-downcase conv)
                         [(#\f) (fmt-f a (or prec 6) alt?)]
                         [(#\e) (fmt-e a (or prec 6) alt? upper?)]
                         [(#\a) (fmt-a (exact a) prec alt? upper?)]
                         [else (fmt-g a prec alt? upper?)])])
            (put-field! buf flags width sign (if (memv conv '(#\a #\A)) (if upper? "0X" "0x") "") body #t)))))
  ;; glibc's %a: 0x<lead>.<hex>p<exp>; subnormals keep a leading 0 at p-1022, rounding is
  ;; ties-to-even and a carry may make the leading digit 2 (glibc does not renormalize).
  (define (fmt-a r prec alt? upper?)
    (let* ([sub? (< r (expt 2 -1022))]
           [e (cond [(= r 0) 0] [sub? -1022]
                    [else (let ([e (fx- (integer-length (numerator r)) (integer-length (denominator r)))])
                            (if (< (/ r (expt 2 e)) 1) (fx- e 1) e))])]
           [m (/ r (expt 2 e))]
           [lead (if (or sub? (= r 0)) 0 1)]
           [frac (* (- m lead) (expt 16 13))]
           [frac (if (and prec (fx< prec 13))
                     (let* ([u (expt 16 prec)] [f (round (+ (* lead u) (/ frac (expt 16 (fx- 13 prec)))))])
                       (set! lead (quotient f u))
                       (remainder f u))
                     frac)]
           [nd (if prec prec 13)]
           [hex (let ([h (number->string (if (and prec (fx> prec 13)) (* frac (expt 16 (fx- prec 13))) frac) 16)])
                  (string-append (make-string (fxmax 0 (fx- nd (string-length h))) #\0) h))]
           [hex (if (eqv? prec 0) "" hex)]
           [hex (if prec hex (let trim ([k (string-length hex)])
                               (if (and (fx> k 0) (char=? (string-ref hex (fx- k 1)) #\0)) (trim (fx- k 1)) (substring hex 0 k))))]
           [hex (if upper? (string-upcase hex) (string-downcase hex))])
      (string-append (number->string lead)
                     (if (or alt? (fx> (string-length hex) 0)) "." "")
                     hex (if upper? "P" "p") (if (< e 0) "-" "+") (number->string (abs e)))))
  ;; The digits of a fixnum n >= 0 in base 2^shift.
  (define (fixnum-digits n shift upper?)
    (let* ([k (let loop ([n (fxsrl n shift)] [k 1]) (if (fx= n 0) k (loop (fxsrl n shift) (fx+ k 1))))] [s (make-string k)])
      (let loop ([n n] [i (fx- k 1)])
        (string-set! s i (string-ref (if upper? "0123456789ABCDEF" "0123456789abcdef") (fxlogand n (fx- (fxsll 1 shift) 1))))
        (if (fx= i 0) s (loop (fxsrl n shift) (fx- i 1))))))
  (define (put-integer! buf conv flags width prec x)
    ;; janet_getinteger64 / janet_getuinteger64: janet_unwrap_s64 / janet_unwrap_u64.
    (let* ([unsigned? (memv conv '(#\x #\X #\o #\u))]
           [n (if (and (fixnum? x) (fx<= (if unsigned? 0 -9007199254740992) x 9007199254740992)) x (int-unwrap (if unsigned? 'u64 's64) x))])
      (let* ([digits (if (and (fixnum? n) (fx> n (most-negative-fixnum)))
                         (case conv [(#\x) (fixnum-digits n 4 #f)] [(#\X) (fixnum-digits n 4 #t)] [(#\o) (fixnum-digits n 3 #f)]
                                    [else (fixnum->string (fxabs n))])
                         (let ([s (number->string (abs n) (case conv [(#\x #\X) 16] [(#\o) 8] [else 10]))])
                           (if (eqv? conv #\x) (string-downcase s) (string-upcase s))))]
             [digits (cond [(and (eqv? prec 0) (= n 0)) ""]
                           [(and prec (fx< (string-length digits) prec))
                            (string-append (make-string (fx- prec (string-length digits)) #\0) digits)]
                           [else digits])]
             [alt? (memv #\# flags)]
             [prefix (cond [(and alt? (memv conv '(#\x #\X)) (not (= n 0))) (if (char=? conv #\x) "0x" "0X")]
                           [(and alt? (char=? conv #\o) (not (and (fx> (string-length digits) 0) (char=? (string-ref digits 0) #\0)))) "0"]
                           [else ""])])
        (put-field! buf (if prec (remv #\0 flags) flags) width (if unsigned? "" (sign-of (< n 0) flags)) prefix digits #t))))
  ;; pp.c janet_jdn_: x written to the buffer `to` as text that reads back, dictionaries in the
  ;; order of their slots. What cannot be written is an error, after what came before it.
  (define (put-jdn! to x depth self-text)
    (define (out! s) (jbuffer-append-string! to s))
    (define (fail) (jfail "could not print to jdn format"))
    (define (spaced each open close)   ; (each f) calls f with a procedure for every element
      (let ([first? #t])
        (out! open)
        (each (lambda (write) (if first? (set! first? #f) (out! " ")) (write)))
        (out! close)))
    (let one ([x x] [depth depth])
      (define (sub x) (one x (fx- depth 1)))
      (when (fx= depth 0) (fail))
      (cond [(or (symbol? x) (jkw? x))
             ;; contains_bad_chars: every byte a symbol char, valid UTF-8, a symbol no leading digit.
             (let* ([bv (bytes-of 0 x)] [n (bytevector-length bv)])
               (when (or (and (symbol? x) (fx> n 0) (fx<= 48 (bytevector-u8-ref bv 0) 57))
                         (not (valid-utf8? bv 0 n))
                         (let loop ([i 0]) (and (fx< i n) (or (not (parser-symbol-char? (bytevector-u8-ref bv i))) (loop (fx+ i 1))))))
                 (fail))
               (out! ($describe x)))]
            [(or (eq? x jnil) (boolean? x) (string? x)) (out! ($describe x))]
            [(jbuffer? x) (out! (if (eq? x to) (self-text) ($describe x)))]
            [(jint? x) (out! (number->string (jint-v x))) (out! (if (eq? (jint-kind x) 's64) ":s" ":u"))]
            ;; janet_buffer_dtostr: "%.17g", so numbers read back exactly.
            [(number? x)
             (when (and (flonum? x) (or (flnan? x) (flinfinite? x))) (fail))
             (put-real! to #\g '() #f 17 x 0)]
            [(or (jarray? x) (vector? x) (pair? x) (null? x))
             (spaced (lambda (f) (for-each (lambda (e) (f (lambda () (sub e)))) ($->list x)))
                     (cond [(jarray? x) "@["] [(bracket-tuple? x) "["] [else "("])
                     (if (or (jarray? x) (bracket-tuple? x)) "]" ")"))]
            [(jdict? x)
             (spaced (lambda (f) (dict-each x (lambda (k v) (f (lambda () (sub k) (out! " ") (sub v))))))
                     (if (table? x) "@{" "{") "}")]
            [else (fail)])))
  ;; janet_buffer_format (pp.c): %[flags][width][.precision]conv, flags from "-+ #0", width
  ;; and precision at most two digits. Upper-case pretty directives only add colour in Janet,
  ;; omitted here.
  (define-cfun ($string/format fmt . args) (1 #f string) (format-from 0 fmt args))
  ;; Where the C string that s holds ends.
  (define (nul-index s)
    (let ([n (string-length s)])
      (let loop ([i 0]) (if (or (#3%fx= i n) (#3%char=? (#3%string-ref s i) #\nul)) i (loop (#3%fx+ i 1))))))
  (define (no-nuls s)   ; janet_getcbytes
    (unless (fx= (nul-index s) (string-length s)) (jfail "bytes contain embedded 0s")))
  (define (format-from slot fmt args)
    (written (lambda (buf) (format-to buf slot fmt args))))
  ;; Each piece is written to the buffer `to` before the next argument is read, which may be that buffer.
  ;; fmt is argument number `slot` of the calling function; errors number args after it.
  (define (format-to to slot fmt args)
    (let ()
      (define (out! s) (jbuffer-append-string! to s))
      ;; A buffer described into itself. pretty shows what it had before the call, as pp.c;
      ;; janet_escape_buffer_b shows what it has by then, with the @ just written.
      (define start (jbuffer-len to))
      (define (self-text) ($describe (string->jbuffer (string-append (jbuffer->string to) "@"))))
      (define (start-text) ($describe (string->jbuffer (text-piece (jbuffer-bytes to) 0 start))))
      (define n (nul-index fmt))   ; janet_buffer_format takes fmt as a C string
      (define (digit-char? c) (char<=? #\0 c #\9))
      (define (number-in j e)   ; of the digits from j to e
        (let loop ([j j] [v 0]) (if (fx= j e) v (loop (fx+ j 1) (fx+ (fx* v 10) (fx- (char->integer (string-ref fmt j)) 48))))))
      (define (literal-end i) (if (and (fx< i n) (not (char=? (string-ref fmt i) #\%))) (literal-end (fx+ i 1)) i))
      (define nargs (fx+ slot (length args)))
      (define (digits-at j)
        (let loop ([k j] [c 0])
          (if (and (fx< k n) (fx< c 2) (digit-char? (string-ref fmt k))) (loop (fx+ k 1) (fx+ c 1)) k)))
      (let loop ([i 0] [args args])
        (cond
          [(fx>= i n) (void)]
          [(not (char=? (string-ref fmt i) #\%)) (let ([e (literal-end i)]) (jbuffer-append-piece! to fmt i e) (loop e args))]
          [(and (fx< (fx+ i 1) n) (char=? (string-ref fmt (fx+ i 1)) #\%)) (out! "%") (loop (fx+ i 2) args)]
          [else
           (when (null? args) (jfail "not enough values for format"))
           (let* ([fe (let f ([k (fx+ i 1)]) (if (and (fx< k n) (memv (string-ref fmt k) '(#\- #\+ #\space #\# #\0))) (f (fx+ k 1)) k))]
                  [_ (when (fx>= (fx- fe (fx+ i 1)) 6) (jfail "invalid format (repeated flags)"))]
                  [flags (if (fx= fe (fx+ i 1)) '() (string->list (substring fmt (fx+ i 1) fe)))]
                  [we (digits-at fe)]
                  [width (and (fx> we fe) (number-in fe we))]
                  [dot? (and (fx< we n) (char=? (string-ref fmt we) #\.))]
                  [pe (if dot? (digits-at (fx+ we 1)) we)]
                  [prec (and dot? (if (fx> pe (fx+ we 1)) (number-in (fx+ we 1) pe) 0))]
                  [_ (when (and (fx< pe n) (digit-char? (string-ref fmt pe)))
                       (jfail "invalid format (width or precision too long)"))]
                  [c (if (fx< pe n) (string-ref fmt pe) #\nul)]
                  [x (car args)])
             (case c
               [(#\c) (let ([byte (int32-arg (fx- (fx+ nargs 1) (length args)) x)])
                        (put-field! to flags width "" "" (string (integer->char (fxand byte 255))) #f))]
               [(#\d #\i #\D #\I) (put-integer! to #\d flags width prec x)]
               [(#\x #\X #\o #\u) (put-integer! to c flags width prec x)]
               [(#\a #\A #\e #\E #\f #\g #\G) (put-real! to c flags width prec x (fx- (fx+ nargs 1) (length args)))]
               ;; janet_getcbytes: only byte sequences, and none holding a 0 byte.
               [(#\s) (let* ([s (if (or (string? x) (jbuffer? x) (symbol? x) (jkw? x)) (to-string x)
                                     (jfail "bad slot #~a, expected string, symbol, keyword or buffer, got ~a"
                                            (fx- (fx+ nargs 1) (length args)) ($describe x)))]
                             [_ (no-nuls s)]
                             [s (if (and prec (fx< prec (string-length s))) (substring s 0 prec) s)])
                        (if (fx= pe (fx+ i 1)) (out! s) (put-field! to flags width "" "" s #f)))]
               [(#\V) (out! (to-string x))]
               [(#\v) (out! (if (eq? x to) (self-text) ($describe x)))]
               [(#\t) (out! (jkw-name ($type x)))]
               ;; As pp.c: width = columns (default 80), precision = depth; q/n are one-line,
               ;; m/n lift truncation.
               [(#\q #\Q #\p #\P #\m #\M #\n #\N)
                (let ([lc (char-downcase c)])
                  (out! (pretty x (memv lc '(#\q #\p)) (memv lc '(#\q #\n))
                                   (if (and width (fx> width 0)) width 80) (if (and prec (fx> prec 0)) prec 1024)
                                   (memv c '(#\P #\Q #\M #\N)) to start-text)
                          ))]
               [(#\j) (put-jdn! to x (if (and prec (fx> prec 0)) prec 1024) self-text)]
               [else (jfail "invalid conversion '%~a' to 'format'" (substring fmt (fx+ i 1) (fxmin n (fx+ pe 1))))])
             (loop (fx+ pe 1) (cdr args)))]))))
  (define (lazy-format slot fmt args) (no-nuls fmt) (list (lambda (to) (if (jbuffer? to) (format-to to slot fmt args) (to (format-from slot fmt args))))))
  (define-cfun ($printf fmt . args) (1 #f string) (print-to ($dyn ($kw "out")) stdout-port (lazy-format 0 fmt args) #t))
  (define-cfun ($prinf fmt . args) (1 #f string) (print-to ($dyn ($kw "out")) stdout-port (lazy-format 0 fmt args) #f))
  (define-cfun ($eprintf fmt . args) (1 #f string) (print-to ($dyn ($kw "err")) stderr-port (lazy-format 0 fmt args) #t))
  (define-cfun ($eprinf fmt . args) (1 #f string) (print-to ($dyn ($kw "err")) stderr-port (lazy-format 0 fmt args) #f))
  (define-cfun ($xprintf to fmt . args) (2 #f any string) (print-to to #f (lazy-format 1 fmt args) #t))
  (define-cfun ($xprinf to fmt . args) (2 #f any string) (print-to to #f (lazy-format 1 fmt args) #f))

  ;; ---- fibers -------------------------------------------------------------------
  ;; A fiber runs its function on its own continuation. `resume` records where to return
  ;; (caller) and jumps in; a signal records where to continue (k) and jumps back to the caller.
  ;; Each continuation is entered at most once, so one-shot call/1cc suffices.
  ;; Signals follow Janet: 0 ok, 1 error, 2 debug, 3 yield, 4..13 user0..user9. A signal the
  ;; fiber's mask blocks stops at its resumer; any other is re-raised by the resumer's own
  ;; fiber, and resuming that fiber later resumes the child that signalled.
  (define-record-type jfiber
    (fields fn mask (mutable k) (mutable caller) (mutable status) (mutable error) (mutable last) (mutable sig) (mutable env)
            ;; What a parked task waits on (a request), or #f; ev/cancel uses it to unpark.
            (mutable wait)
            ;; The task's supervisor channel, or #f.
            (mutable sup)
            ;; As ev.c sched_id and JANET_FIBER_EV_GCFLAG_CANCELED: each schedule numbers the
            ;; fiber's newest ready entry, so older entries are skipped, and a cancel already
            ;; scheduled makes later schedules (before it runs) do nothing.
            (mutable sched) (mutable canceled?)
            ;; The continuation of the error the fiber failed with (a tfk), for uncaught-error
            ;; traces and debug/stack.
            (mutable frames))
    (protocol (lambda (new) (lambda (fn mask k caller status error last sig env wait sup)
                              (new fn mask k caller status error last sig env wait sup 0 #f '()))))
    (nongenerative janet-fiber))
  ;; The former per-call frame recording of debug/stack programs (%frame-entry in lower.sls).
  ;; lower-program no longer emits it (debug/stack reads continuations); these
  ;; stay for code compiled by older janetc versions and are never called by new programs.
  (define (jframes-get) (let ([f current-fiber]) (if f (jfiber-frames f) root-frames)))
  (define (jframes-set! v) (let ([f current-fiber]) (if f (jfiber-frames-set! f v) (set! root-frames v))))
  ;; Before each call in a recorded function, the frame's current position becomes the call's
  ;; (as the VM's pc selects a sourcemap entry); %at in lower.sls.
  (define (jframe-pos! line col)
    (let ([fs (jframes-get)])
      (when (pair? fs) (let ([fr (car fs)]) (vector-set! fr 3 line) (vector-set! fr 4 col)))))
  ;; Stack frames, for uncaught errors, debug/stack and debug/stacktrace.
  ;; Nothing is recorded on the call path: when an error leaves a fiber, fiber-failed! keeps
  ;; the continuation at the error (a tfk), and the frames are read from it only to print
  ;; them. Calls carry source annotations whose position indexes a table of sites, so the
  ;; inspector gives each return point's entry: #(kind fn line column [waiting]), fn being
  ;; #(name source tail? id ...) (lower.sls, mark-frames). Kinds: 0 a call in fn's body, 1 fn's
  ;; own lambda (its code), 2 the tail-call marker, 3 a tail call of a top-level form (the thunk
  ;; frame, which the callee replaces when it is a Janet function), 4 a top-level tail call of a
  ;; boot.janet function, 5 a call standing for the resume of a fiber (jtry), 6 the first
  ;; iteration of a loop that is a function in Janet, 8 an activation of a bytecode function
  ;; (#(8 bcact)). A Janet function entered by
  ;; a tail call from a function not so entered runs below a marker frame (%jtf-mark, the
  ;; program's), the "(tail call)" of Janet's trace; deeper tail calls of that chain reuse it
  ;; (jtf-ta / jtf-tb, %tf-fn in lower.sls).
  ;; Prelude (boot.janet) functions have no source (#f) and are not printed; one compiled at run
  ;; time without a source name has 'none.
  ;; The program has one table (jtf-sites!), named janetc-sites. Code compiled while the program
  ;; runs, and macros while one is built, have a table each, found through the source file
  ;; descriptor of their annotations (jtf-eval-sites!). Chez's interpreter, which runs evaluated
  ;; code in an executable, keeps no annotations: there a call that is not a tail call is made
  ;; through japp, whose frame holds the call's entry (a jtf-mark).
  (define tf-sites #f)
  (define (jtf-sites! v) (set! tf-sites v))
  (define tf-eval-sites (make-weak-eq-hashtable))
  (define (jtf-eval-sites! sfd v)
    (unless tf-sites (set! tf-sites '#()))
    (with-mutex tf-eval-lock (hashtable-set! tf-eval-sites sfd v)))
  (define tf-eval-lock (make-mutex))
  ;; own?: whether the call is in the function's own lambda (see tf-items).
  (define-record-type (jtf-mark make-jtf-mark jtf-mark?) (fields entry own?) (sealed #t))
  ;; (f arg ...), below a frame that holds the mark m until f returns.
  (define mark-dropped (list #f))
  (define japp
    (let-syntax ([call (syntax-rules () [(_ m e) (let ([r e]) (if (eq? m mark-dropped) jnil r))])])
      (case-lambda
        [(m f) (call m (f))]
        [(m f a) (call m (f a))]
        [(m f a b) (call m (f a b))]
        [(m f a b c) (call m (f a b c))]
        [(m f . args) (call m (apply f args))])))
  ;; What %jtf-mark is in the program, for code compiled while it runs.
  ;; In a box, so that Chez does not inline the call, which would leave no such frame.
  (define marked (box japp))
  (define tail-mark (make-jtf-mark '#(2 #f 0 0) #f))
  (define (jtf-tail-mark s t th) (set! jtf-tb s) (let ([r ((unbox marked) tail-mark th t)]) (set! jtf-tb #f) r))
  (define first-mark (make-jtf-mark '#(6 #f 0 0) #f))
  (define jwhile-first
    (case-lambda [(f) ((unbox marked) first-mark f)] [(f x) ((unbox marked) first-mark f x)]))
  ;; A continuation whose frames can be read. The outermost base frames are not the fiber's
  ;; (a macro's caller). use: current for the running fiber's, waiting for those of a fiber that
  ;; waits for a child it resumed, or #f.
  (define-record-type tfk (fields k base use) (sealed #t))
  (define (tfk-waiting? tk) (eq? (tfk-use tk) 'waiting))
  (define (tf-entry so)
    (and so
         (let* ([sfd (source-object-sfd so)] [i (source-object-bfp so)]
                [sites (and tf-sites (equal? (source-file-descriptor-path sfd) "janetc-sites")
                            (or (with-mutex tf-eval-lock (hashtable-ref tf-eval-sites sfd #f)) tf-sites))])
           (and sites (fixnum? i) (fx< -1 i (vector-length sites)) (vector-ref sites i)))))
  ;; Annotated return points of k, innermost first: a marker's index, or #(entry own? insp index),
  ;; index counting k's frames, own? when the
  ;; frame is the function's own lambda (not a lambda of janetc's or Chez's inside it), insp
  ;; the frame's inspector object (debug/stack reads its variables). Between a call made through
  ;; japp and the next marked call the frames of Chez's interpreter running the function, which
  ;; have no name or are named t, are not counted.
  (define (tf-items tk)
    (define (frame-mark i ci)   ; the mark a frame of japp holds, or the activation one of bc-run-at does
      (and ci (member (ci 'name) '("japp" "bc-run-at"))
           (let loop ([j 0])
             (and (fx< j (i 'length))
                  (let ([x (((i 'ref j) 'ref) 'value)]) (if (or (jtf-mark? x) (bcact? x)) x (loop (fx+ j 1))))))))
    (let ([k (inspect/object (tfk-k tk))])
      (let loop ([i k] [left (if (eq? (k 'type) 'continuation) (fx- (fxmin 1000000 (k 'depth)) (tfk-base tk)) 0)]
                 [n 0] [in-japp? #f] [acc '()])
        (if (and (fx> left 0) (eq? (i 'type) 'continuation))
            (let* ([ci (i 'code)] [m (frame-mark i ci)]
                   [e (cond [(bcact? m) (vector 8 m)] [m (jtf-mark-entry m)] [else (tf-entry (i 'source-object))])]
                   [c (and ci (not m) (tf-entry (ci 'source-object)))])
              (define (next in-japp? item) (loop (i 'link) (fx- left 1) (fx+ n 1) in-japp? (cons item acc)))
              (cond [(bcact? m) (next #f (vector e #f i n))]
                    [(and e (fx= (vector-ref e 0) 2)) (next #f n)]
                    [m (next #t (vector e (jtf-mark-own? m) i n))]
                    [e (next #f (vector e (and c (fx= (vector-ref c 0) 1)
                                               (eqv? (vector-ref (vector-ref c 1) 3) (vector-ref (vector-ref e 1) 3)))
                                        i n))]
                    ;; A call of a construct's own (guard, parameterize) in a function: the
                    ;; function's frame, at no position.
                    [(and c (fx= (vector-ref c 0) 1)) (next #f (vector (vector 0 (vector-ref c 1) 0 0) #t i n))]
                    [else (loop (i 'link) (fx- left 1) (if (and in-japp? ci (member (ci 'name) '(#f "t"))) n (fx+ n 1)) in-japp? acc)]))
            (reverse acc)))))
  ;; The frames of tk, innermost first, as display-frames takes them. One Janet call is the
  ;; frames of its function's inner lambdas, then its own frame. With make, each frame is
  ;; (make entry tail? insps) instead, insps the inspector objects of the call's frames,
  ;; innermost first.
  (define tf-frames
    (case-lambda
      [(tk) (tf-frames tk #f)]
      [(tk make)
       (define (frame e tail? insps)
         (if make
             (make e tail? insps)
             (let ([d (vector-ref e 1)])
               (vector #f (vector-ref d 0) #f (vector-ref e 2) (vector-ref e 3) (vector-ref d 1) (or tail? (vector-ref d 2))))))
       ;; Below a module's thunk are the thunks of the forms that imported it (lower.sls,
       ;; module-thunk), which its code, spliced into the program, does not run in.
       (define (importers e out)
         (let ([d (vector-ref e 1)])
           (if (and (not make) (vector-ref d 6))
               (let ([i (vector-ref d 6)]) (importers i (cons (frame i (vector-ref (vector-ref i 1) 2) '()) out)))
               out)))
       ;; The frame of e, and below the frame of a loop function (lower.sls, while-desc)
       ;; those of the function it is in. firsts: the loops in their first iteration; the
       ;; function tail calls itself for the others.
       (define (frames e tail? firsts insps out)
         (let* ([d (vector-ref e 1)] [up (vector-ref d 7)])
           (if up
               (frames up tail? firsts insps (cons (frame e (not (memq d firsts)) insps) out))
               (importers e (cons (frame e tail? insps) out)))))
       ;; The call a waiting fiber made last, where Janet's frame still is (lower.sls, note-waits).
       (define (waiting e)
         (if (fx> (vector-length e) 4)
             (vector (vector-ref e 0) (vector-ref e 1) (car (vector-ref e 4)) (cdr (vector-ref e 4)))
             e))
       (define (entry it) (vector-ref it 0))
       (define (kind it) (vector-ref (entry it) 0))
       (define (own? it) (vector-ref it 1))
       (define (fn-id e) (vector-ref (vector-ref e 1) 3))
       (define current? (eq? (tfk-use tk) 'current))
       ;; What a try runs is a fiber of its own in Janet: the running fiber is that of the
       ;; innermost try, and debug/stack of another fiber starts below its last one.
       (define (below-tries items)
         (let loop ([is items] [out items])
           (cond [(null? is) out]
                 [(and (vector? (car is)) (fx= (kind (car is)) 5)) (loop (cdr is) is)]
                 [else (loop (cdr is) out)])))
       (let loop ([items (let ([items (tf-items tk)]) (if (and make (not current?)) (below-tries items) items))] [after-mark? #f] [out '()])
         (cond [(null? items) (reverse out)]
               [(fixnum? (car items)) (loop (cdr items) #t out)]
               [(and current? (fx= (kind (car items)) 5)) (reverse out)]
               [else
                (let ([e (let ([e (entry (car items))]) (if (and (tfk-waiting? tk) (null? out)) (waiting e) e))])
                  (case (vector-ref e 0)
                    [(3 7) (loop (cdr items) #f (importers e (if after-mark? out (cons (frame e #t (list (vector-ref (car items) 2))) out))))]
                    ;; The frame around a form's code (kind 7) is part of the form's, which is gone.
                    [(4) (loop (let ([r (cdr items)]) (if (and (pair? r) (vector? (car r)) (fx= (kind (car r)) 7)) (cdr r) r)) #f (importers e out))]
                    [(6) (loop (cdr items) after-mark? out)]
                    [(8) (let* ([a (vector-ref e 1)] [pc (bcact-at a (and (tfk-waiting? tk) (null? out)))])
                           ;; It has no marker frame: it tells itself whether a tail call made it.
                           (loop (cdr items) (vector-ref (bcact-fr a) 8) (cons (if make (make (vector 8 a pc) #f '()) (bc-frame-line a pc)) out)))]
                    [else
                     ;; A marker right below the call's frame is the call's; one farther is that of
                     ;; a boot.janet function (map, update...) tail-called there, which called it.
                     ;; d: the function, or the loop function, of the call absorbed last.
                     (let absorb ([rest (cdr items)] [own (own? (car items))] [insps (list (vector-ref (car items) 2))] [at (vector-ref (car items) 3)]
                                  [d (vector-ref e 1)] [firsts '()])
                       (cond [(and (not own) (pair? rest) (vector? (car rest)) (fx= (kind (car rest)) 6))
                              ;; The next call is the loop's.
                              (absorb (cdr rest) #f insps (vector-ref (car rest) 3) d (cons (vector-ref (entry (cadr rest)) 1) firsts))]
                             [(and (not own) (pair? rest) (vector? (car rest)) (memv (kind (car rest)) (if current? '(0 7) '(0 5 7)))
                                   (eqv? (fn-id (entry (car rest))) (fn-id e)))
                              (absorb (cdr rest) (own? (car rest)) (cons (vector-ref (car rest) 2) insps) (vector-ref (car rest) 3)
                                      (vector-ref (entry (car rest)) 1) firsts)]
                             [else
                              (loop rest #f (frames e (and (pair? rest) (eqv? (car rest) (fx+ at 1))) firsts (reverse insps) out))]))]))]))]))
  ;; In a program that uses debug/stack: jlive's arguments stay in the frame until the call, and
  ;; jself's result, the running function, is a value Chez does not know (lower.sls, mark-frames).
  (define jlive
    (case-lambda [(a) (void)] [(a b) (void)] [(a b c) (void)] [(a b c d) (void)] [(a b c d e) (void)] [(a . more) (void)]))
  (define (jself f) f)
  ;; Whether the program, or code it evaluated, refers to debug/stack, so that code evaluated from
  ;; now on needs those calls too.
  (define keep-locals? #f)
  (define (jkeep-locals!) (set! keep-locals? #t))
  (define (jkeep-locals?) keep-locals?)
  ;; Whether a tail call of the procedure f replaces the caller's frame, as it does for a
  ;; function, or f runs in that frame, as a C function.
  (define-syntax jtail-callee?
    (syntax-rules () [(_ f) (or (eq? (($primitive 3 $closure-code) f) tail-code) (find-tail-callee f))]))
  (define (find-tail-callee f)
    (and (not (eq? f tail-cfun))
         (cond [($cfunction? f) (set! tail-cfun f) #f]
               [else (when (compiled-janet? f) (set! tail-code (($primitive $closure-code) f))) #t])))
  ;; Whether f is a function compiled from Janet, by the name lower.sls gives its code. No look into
  ;; the registry of the runtime's functions, which would give each closure asked about a hash.
  (define (compiled-janet? f)
    (let ([n (($primitive $code-name) (($primitive $closure-code) f))])
      (and (string? n) (fx> (string-length n) 1)
           (or (and (char=? (string-ref n 0) #\$) (char=? (string-ref n 1) #\:)) (char=? (string-ref n 0) #\%)))))
  ;; The method a method call in tail position calls ($method without the call).
  (define ($method-of name x)
    (let ([m ($get x name)])
      (when (eq? m jnil) (jfail "unknown method ~a invoked on ~a" ($describe name) ($describe x)))
      m))
  ;; Stack trace lines as debug.c janet_stacktrace_ext prints them, for the recorded frames.
  ;; Rebuilding frames from a continuation leans on Chez's inspector (inspect/object, return
  ;; point and code source objects), so the lines are built into a string first under a guard:
  ;; if anything in it fails, no frame line is printed and the error message stands alone, as
  ;; it was already printed. JANETC_TRACE_DEBUG=1 reports the failure on stderr;
  ;; JANETC_TRACE_FORCE_FAIL=1 makes the frame walk fail (tests of this fallback).
  (define (trace-env-on? name)
    (let ([v (guard (c [#t #f]) (getenv name))]) (and v (not (string=? v "")) (not (string=? v "0")))))
  (define (frame-lines frames)
    (let-values ([(o get) (open-string-output-port)])
      (for-each (lambda (fr)
                 (for-each (lambda (fr)
                 (unless (or (not (vector? fr)) (and (fx>= (vector-length fr) 7) (not (vector-ref fr 5))))
                  (display "  in " o)
                  (display (or (vector-ref fr 1) "<anonymous>") o)
                  (when (string? (vector-ref fr 5)) (display " [" o) (display (vector-ref fr 5) o) (display "]" o))
                  (when (and (fx>= (vector-length fr) 7) (vector-ref fr 6)) (display " (tail call)" o))
                  ;; A function without a source name has no source map either.
                  (unless (or (eq? (vector-ref fr 3) 0) (eq? (vector-ref fr 5) 'none))
                    (display " on line " o) (display (vector-ref fr 3) o)
                    (display ", column " o) (display (vector-ref fr 4) o))
                  (when (fx= (vector-length fr) 8) (display " pc=" o) (display (vector-ref fr 7) o))
                  (newline o)))
                   (if (tfk? fr)
                       (begin (when (trace-env-on? "JANETC_TRACE_FORCE_FAIL")
                                (error 'tf-frames "forced failure (JANETC_TRACE_FORCE_FAIL)"))
                              (tf-frames fr))
                       (list fr))))
                frames)
      (get)))
  (define (display-frames frames e)
    (let ([s (guard (c [#t (when (trace-env-on? "JANETC_TRACE_DEBUG")
                             (guard (c2 [#t #f])
                               (display "janetc: stack trace unavailable: " e)
                               (if (condition? c) (display-condition c e) (write c e))
                               (newline e)))
                           ""])
               (frame-lines frames))])
      (display s e)))
  ;; (debug/stack fiber) frames, innermost first, shaped as debug.c doframe. Nothing is
  ;; recorded on the call path: the frames are read from a continuation, as uncaught-error
  ;; traces are (tf-frames): the current one (call/cc) for the running fiber, the one a
  ;; suspended fiber is parked in, or the one kept at the error for a failed fiber. Each frame
  ;; has :name, :source, :source-line and :source-column (the position of the call the frame
  ;; is making, from the program's site table; prelude functions have no source), :tail when
  ;; Janet would have made the frame by a tail call, :locals (the frame's Janet variables, its
  ;; parameters, locals and the captured ones, which jlive keeps live), and :function when the
  ;; closure can be found (the frame's own closure, a live variable holding it, or a binding of the
  ;; environment for a function with no captures). The cost is paid only by a debug/stack
  ;; call: one continuation capture and an inspector walk of its frames.
  (define dbg-code-closures (make-weak-eq-hashtable))
  (define dbg-env-size -1)
  (define (dbg-code-of p) (guard (c [#t #f]) (let ([ci ((inspect/object p) 'code)]) (and ci (ci 'value)))))
  (define (dbg-scan-env!)
    (let ([env (current-env)])
      (when env
        (let ([n (let loop ([t env] [n 0] [d 0])
                   (if (and t (fx< d 64))
                       (loop (jdict-proto t) (fx+ n (dict-count t)) (fx+ d 1))
                       n))])
          (unless (eqv? n dbg-env-size)
            (set! dbg-env-size n)
            (let ([vk ($kw "value")])
              (let loop ([t env] [d 0])
                (when (and t (fx< d 64))
                  (made-each t
                    (lambda (k b)
                      (let ([f (if (jdict? b) (tref b vk #f) b)])
                        (when (procedure? f)
                          (let ([c (dbg-code-of f)]) (when c (hashtable-set! dbg-code-closures c f)))))))
                  (loop (jdict-proto t) (fx+ d 1))))))))))
  (define (dbg-name->symbol n)
    (and (symbol? n)
         (let ([s (symbol->string n)])
           (and (fx> (string-length s) 2) (char=? (string-ref s 0) #\$) (char=? (string-ref s 1) #\:)
                (string->symbol (shown-name s 2))))))
  (define (dbg-frame-table e tail? insps)
    (let* ([d (vector-ref e 1)] [t (sized-table 3)] [loc (new-table)]
           [own (car (last-pair insps))]
           [code (guard (c [#t #f]) (let ([ci (own 'code)]) (and ci (ci 'value))))]
           [fn #f])
      (define (absent? n) (not (thas? loc n)))
      (define (cand! f) (when (and (not fn) (procedure? f) code (eq? (dbg-code-of f) code)) (set! fn f)))
      ;; The locals the function has (lower.sls, read-locals), as far as they are bound here.
      (define (local! v)
        (let* ([v (v)] [x ((v 'ref) 'value)] [n (dbg-name->symbol (v 'name))])
          (cand! x)
          (when (and n (memq n (vector-ref d 4))) ($put loc n (if (jcell? x) (jcell-ref x) x)))))
      (define (locals-of! i)
        (guard (c [#t (void)])
          (let loop ([j (fx- (i 'length) 1)])
            (when (fx>= j 0) (local! (lambda () (i 'ref j))) (loop (fx- j 1))))))
      (guard (c [#t (void)]) (let ([ci (own 'closure)]) (when ci (cand! (ci 'value)))))
      ;; Outer frames first, so an inner lambda's binding of a name wins.
      (for-each locals-of! (reverse insps))
      (when (and (not fn) code)
        (set! fn (hashtable-ref dbg-code-closures code #f))
        (unless fn (dbg-scan-env!) (set! fn (hashtable-ref dbg-code-closures code #f))))
      (when fn
        ($put t ($kw "function") fn)
        ;; Its own name, and what it captured.
        (when (vector-ref d 0)
          (let ([n (string->symbol (vector-ref d 0))])
            (when (and (memq n (vector-ref d 4)) (absent? n)) ($put loc n fn))))
        (let ([before (dict-clone loc)])
          (locals-of! (inspect/object fn))
          (dict-each before (lambda (k v) ($put loc k v)))))
      (when (vector-ref d 0) ($put t ($kw "name") (vector-ref d 0)))
      (when (string? (vector-ref d 1)) ($put t ($kw "source") (vector-ref d 1)))
      (cond [(eq? (vector-ref d 1) 'none) (void)]
            [(not (fx= (vector-ref e 2) 0))
             ($put t ($kw "source-line") (vector-ref e 2))
             ($put t ($kw "source-column") (vector-ref e 3))]
            ;; Before its first call a frame is at its function form (mark-frames, fn-form-pos).
            [(pair? (vector-ref d 5))
             ($put t ($kw "source-line") (car (vector-ref d 5)))
             ($put t ($kw "source-column") (cdr (vector-ref d 5)))])
      (when (or tail? (vector-ref d 2)) ($put t ($kw "tail") #t))
      ;; The thunk of a form without local names has none (its funcdef has no symbolmap).
      (unless (and (vector-ref d 2) (null? (vector-ref d 4))) ($put t ($kw "locals") loc))
      t))
  ;; The tfk of the continuation holding fb's frames, or #f. k is that of the caller, the
  ;; running fiber's.
  (define (fiber-frames-k fb k)
    (cond [(not tf-sites) #f]
          [(or (eq? fb current-fiber) (and (eq? fb jnil) (not current-fiber))) (make-tfk k (if (jfiber? fb) (fiber-base fb) 0) 'current)]
          [(jfiber? fb)
           (let ([fs (jfiber-frames fb)] [k (jfiber-k fb)])
             (cond [(eq? (jfiber-status fb) 'error) (and (pair? fs) (tfk? (car fs)) (car fs))]
                   [(and k (memq (jfiber-status fb) '(debug pending user0 user1 user2 user3 user4 user5 user6 user7 interrupted suspended))
                         (guard (c [#t #f]) (eq? ((inspect/object k) 'type) 'continuation)))
                    (make-tfk k (fiber-base fb) #f)]
                   ;; A fiber waiting for a child it resumed: its frames are in the
                   ;; continuation the child returns to.
                   [(and (eq? (jfiber-status fb) 'alive) (resumed-child fb))
                    => (lambda (child) (make-tfk (jfiber-caller child) (fiber-base fb) 'waiting))]
                   [else #f]))]
          [else #f]))
  (define-cfun ($debug/stack fb) (1 1 any)
    (define (frames tk)
      (guard (c [#t (when (trace-env-on? "JANETC_TRACE_DEBUG")
                      (guard (c2 [#t #f])
                        (let ([e (current-error-port)])
                          (display "janetc: debug/stack frames unavailable: " e)
                          (if (condition? c) (display-condition c e) (write c e))
                          (newline e))))
                    '()])
        (map (lambda (fr)
               (let ([e (vector-ref fr 0)])
                 (if (eq? (vector-ref e 0) 8)
                     (bc-frame-table (vector-ref e 1) (vector-ref e 2))
                     (dbg-frame-table e (vector-ref fr 1) (vector-ref fr 2)))))
             (tf-frames tk vector))))
    ;; A macro that runs as a program is built is in no fiber: fiber/current is nil there.
    (unless (or (jfiber? fb) (and (eq? fb jnil) (not current-fiber))) (jfail "bad slot #0, expected fiber, got ~a" ($describe fb)))
    (let ([tk (fiber-frames-k fb (call/cc (lambda (k) k)))]) (list->jarray
        (append
          ;; Its own frame, on the running fiber, as Janet's C functions have one.
          (if (eq? fb current-fiber)
              (list ($table ($kw "c") #t ($kw "name") "debug/stack" ($kw "source") "src/core/debug.c"
                            ($kw "source-line") 376 ($kw "source-column") 1))
              '())
          (cond [(unresumed-frames fb) => (lambda (as) (map (lambda (a) (bc-frame-table a (bcact-at a #f))) as))]
                [tk (frames tk)]
                [else '()])))))
  ;; debug/stacktrace: debug.c janet_stacktrace_ext, to (dyn :err). A failed fiber's trace
  ;; starts with those of the child fibers the error came through. The error line, printed when
  ;; a prefix is given, goes before the first frame, so a finished fiber has none.
  (define-cfun $debug/stacktrace (1 3 fiber any (? string))
    (case-lambda
      [(fb) ($debug/stacktrace fb jnil jnil)]
      [(fb err) ($debug/stacktrace fb err jnil)]
      [(fb err prefix)
       (let* ([k (call/cc (lambda (k) k))]
              [tk (fiber-frames-k fb k)]
              [frames (cond [(unresumed-frames fb) => (lambda (as) (map (lambda (a) (bc-frame-line a (bcact-at a #f))) as))]
                            [(left? fb) (chain-frames fb)]
                            [(not tk) '()]
                            [(eq? (jfiber-status fb) 'error) (chain-frames fb)]
                            [(tfk-waiting? tk) (waiting-frames fb k)]
                            [else (signal-frames fb tk)])]
              [color? (jtruthy ($dyn ($kw "err-color")))]
              [lines (let-values ([(o get) (open-string-output-port)]) (display-frames frames o) (get))])
         ($eprin (if color? "\x1b;[31m" "")
                 (if (or (eq? prefix jnil) (and (eq? (jfiber-status fb) 'dead) (not (left? fb))))
                     ""
                     ($string prefix (jkw-name ($fiber/status fb)) ": " (error-text err) "\n"))
                 lines
                 (if color? "\x1b;[0m" ""))
         fb)]))
  ;; The fiber fb has resumed and is waiting for, or #f. The root task is entered by the event
  ;; loop, not by resume, so it is not in fiber-chain; its child is the outermost entry.
  (define (resumed-child fb)
    (let loop ([chain fiber-chain])
      (cond [(null? chain) #f]
            [(null? (cdr chain)) (and (eq? fb root-fiber) (not (eq? fb (car chain))) (car chain))]
            [(eq? (cadr chain) fb) (car chain)]
            [else (loop (cdr chain))])))
  (define sig-error 1) (define sig-debug 2) (define sig-yield 3)
  (define (sig-user n) (fx+ 4 n))
  (define sig-statuses '#(dead error debug pending user0 user1 user2 user3 user4 user5 user6 user7 interrupted suspended))
  (define (sig-status sig) (vector-ref sig-statuses sig))
  (define (bits . sigs) (fold-left (lambda (m s) (logor m (ash 1 s))) 0 sigs))
  (define (mask-of flags)
    (fold-left
      (lambda (m c)
        (logor m
          (case c
            [(#\a) (- (ash 1 14) 1)]
            [(#\d) (bits sig-debug)]
            [(#\e) (bits sig-error)]
            [(#\t) (apply bits sig-error (map sig-user '(0 1 2 3 4)))]
            [(#\u) (apply bits sig-error (map sig-user '(0 1 2 3 4 5 6 7 8 9)))]
            [(#\y) (bits sig-yield)]
            [(#\w) (bits (sig-user 9))]
            [(#\r) (bits (sig-user 8))]
            [(#\i #\p) 0]   ; environment flags, handled by fiber/new
            [else (if (char-numeric? c) (bits (sig-user (fx- (char->integer c) 48)))
                      (jfail "invalid flag ~a, expected a, t, d, e, u, y, w, r, i, or p" c))])))
      0 (string->list flags)))
  (define-cfun $fiber/new (1 3 function)
    (case-lambda
      [(f) (new-fiber f "y" jnil)]
      [(f flags) (new-fiber f flags jnil)]
      [(f flags env) (new-fiber f flags env)]))
  (define (new-fiber f flags env)
       ;; fiber.c checks min_arity at fiber/new time, not at the first resume.
       (unless (fxlogtest (jfn-mask f) 3) (jfail "fiber function must accept 0 or 1 arguments"))
       (check-arg (? table) 2 env)
       (arg:bytes 1 flags)
       (let ([f (if interpret-fibers? (interp-closure f) f)] [fl (to-string flags)])
         ;; :i shares the creator's environment table, :p gets a new one whose prototype is the
         ;; creator's; otherwise the fiber has none and dyn sees nothing (fiber.c).
         (make-jfiber f (mask-of fl) #f #f 'new #f jnil #f
                      (cond [(memv #\i (string->list fl)) (ensure-env!)]
                            [(memv #\p (string->list fl)) (let ([t (new-table)]) ($table/setproto t (ensure-env!)) t)]
                            [(eq? env jnil) #f]
                            [else env])
                      #f #f)))
  ;; The interpreted-fiber switch ((setdyn :janetc-interpret-fibers true) at a program's top
  ;; level; janetc then emits (jinterpret-fibers!)): fiber/new of a native closure with a
  ;; recorded source form runs its bytecode copy on the interpreter, so the fiber can be
  ;; marshalled while suspended (LB_FIBER). The funcenvs are built from the closure's captures:
  ;; a var is the jcell native code also uses, so sharing holds; closures of one activation
  ;; get one funcenv object (by activation token), as Janet's do.
  (define interpret-fibers? #f)
  (define (jinterpret-fibers!) (set! interpret-fibers? #t))
  (define (jinterpret-fibers?) interpret-fibers?)
  (define interp-envs (make-weak-eq-hashtable))
  (define unset-slot (list 'unset))   ; an environment's slot no captured name covers
  ;; A program that uses debug/step, breakpoints, debug/stack or the debugger: its functions run
  ;; as Janet's bytecode, so these have the instructions, slots and locals Janet's have.
  (define vm-functions? #f)
  (define (jvm-functions!) (set! vm-functions? #t))
  (define (jvm-functions?) vm-functions?)
  (define debugging-names
    '(debug/stack debug/step debug/break debug/unbreak debug/fbreak debug/unfbreak debugger debugger-on-status debugger-env))
  (define (interp-closure f)
    (if (bc-function-info f)
        f
        (let-values ([(def specs) (guard (c [#t (values #f #f)]) (closure-parts f))])
          (if (not def)
              f
              (bc-make-function def
                (vector-map
                  (lambda (spec)
                    (let* ([token (car spec)] [size (cadr spec)] [slots (cddr spec)]
                           [old (and token (with-mutex bc-functions-lock (hashtable-ref interp-envs token #f)))]
                           ;; One activation has an environment for each turn of a loop.
                           [v (if (and old (fx= (vector-length old) size)
                                       (for-all (lambda (s) (memq (vector-ref old (car s)) (list unset-slot (cdr s)))) slots))
                                  old
                                  (make-vector size unset-slot))])
                      (for-each (lambda (s) (vector-set! v (car s) (cdr s))) slots)
                      (when (and token (not (eq? v old)))
                        (with-mutex bc-functions-lock (hashtable-set! interp-envs token v)))
                      v))
                  specs))))))
  ;; The program's own environment plays the part of the root fiber's.
  (define top-env (new-table))
  (define (current-env) (if current-fiber (jfiber-env current-fiber) top-env))
  ;; Calls f with env for the fiber's environment.
  (define (jwith-env env f)
    (let* ([fb current-fiber] [old (current-env)]
           [set-env! (lambda (e) (if fb (jfiber-env-set! fb e) (set! top-env e)))])
      (if (eq? env old)
          (f)
          (dynamic-wind (lambda () (set-env! env)) f (lambda () (set-env! old))))))
  (define (ensure-env!)
    (or (current-env) (let ([t (new-table)]) (jfiber-env-set! current-fiber t) t)))
  ;; Core macros, when the program uses macex/macex1: symbol -> the binding table Janet keeps
  ;; in its root environment, @{:macro true :value f}, which `dyn` returns for that symbol
  ;; unless it is rebound.
  (define macro-table (make-eq-hashtable))
  (define (jmacro-table) macro-table)
  (define (jmacro-table! t) (set! macro-table t))
  ;; boot.janet's macros as functions (the prelude's boot-macros), with their names: what
  ;; (dyn 'when) gives and macex1 expands, and what a core macro's name evaluates to.
  ;; Installed once, by the first program or eval code that needs them; a macro the program
  ;; has defined under the same name keeps its entry.
  (define boot-macro-values (make-eq-hashtable))
  (define boot-macro-names (make-weak-eq-hashtable))
  (define (jboot-macros! table)
    (when (fx= (hashtable-size boot-macro-values) 0)
      (dict-each table
        (lambda (k f)
          (hashtable-set! fn-names f (symbol->string k))
          (hashtable-set! boot-macro-names f k)
          (hashtable-set! boot-macro-values k f)
          (unless (hashtable-contains? macro-table k) (jmacro-register! k f))))))
  ;; Forgets them, for a program lowered again: theirs are functions of the first time's prelude.
  (define (jboot-macros-clear!)
    (vector-for-each (lambda (k) (hashtable-delete! macro-table k)) (hashtable-keys boot-macro-values))
    (hashtable-clear! boot-macro-values))
  (define (jboot-macro name) (hashtable-ref boot-macro-values name #f))
  (define (jboot-macro-name f) (hashtable-ref boot-macro-names f #f))
  (define (jmacro-register! name f) (hashtable-set! macro-table name (macro-entry f '())))
  (define (macro-entry f attrs)
    (apply $make-entry ($kw "macro") #t (append attrs (list ($kw "value") f))))
  ;; The program's own macros are in its environment, as Janet's defmacro puts them.
  (define (jmacro-entry! env name f . attrs)
    (let ([e (macro-entry f attrs)])
      (hashtable-set! program-macros e f)
      (jput-entry! env name e)))
  (define program-macros (make-weak-eq-hashtable))   ; those entries -> their functions
  ;; Functions with &keys or &named parameters -> #(arity named-keys), named-keys a list of
  ;; keywords (&named) or #f (&keys), for the compiler's call lints (compile.c janetc_call).
  (define keys-fns (make-weak-eq-hashtable))
  (define (jkeys-fn! f arity named) (hashtable-set! keys-fns f (vector arity named)) f)
  (define (jkeys-fn-info f)
    (or (hashtable-ref keys-fns f #f)
        (let* ([info (bc-function-info f)] [def (and info (car info))])
          (and def (bcdef-structarg def)
               (vector (bcdef-arity def)
                       (and (bcdef-namedargs def)
                            (map (lambda (i) (vector-ref (bcdef-constants def) i)) (iota (bcdef-namedargs def)))))))))
  (define $dyn
    (case-lambda
      [(k) ($dyn k jnil)]
      [(k dflt) (let* ([e (current-env)] [v (if e (table-lookup e k jnil) jnil)])
                  ;; A macro of the program's own comes before the core one.
                  (cond [(and (symbol? k) (or (eq? v jnil) (and (eq? v (tref $root-env k #f)) (not (jboot-macro k))))
                              (hashtable-ref macro-table k #f))]
                        [(eq? v jnil) dflt]
                        [else v]))]))
  ;; What macex1 looks a form's head up with: dyn, but for lower.sls's init-ct-dyn!.
  (define ($janetc/macro-entry k) ($dyn k))
  ;; root-env's kind: the entries of core names are made when first asked for, and all of them when
  ;; something walks the table, which a program seldom does. lower.sls knows the core names that
  ;; are not the runtime's (its macros and the prelude's definitions): other-entry gives the entry
  ;; of one, or #f, and other-names their list.
  (define other-entry (lambda (k) #f))
  (define other-names (lambda () '()))
  (define (set-core-entries! entry names) (set! other-entry entry) (set! other-names names))
  ;; The core names of data.
  (define (core-data)
    (list
      (cons 'math/pi $math/pi) (cons 'math/e $math/e) (cons 'math/inf $math/inf) (cons 'math/-inf $math/-inf)
      (cons 'math/nan $math/nan) (cons 'math/int-min $math/int-min) (cons 'math/int-max $math/int-max)
      (cons 'math/int32-min $math/int32-min) (cons 'math/int32-max $math/int32-max) (cons 'stdout $stdout)
      (cons 'stderr $stderr) (cons 'stdin $stdin) (cons 'module/cache $module/cache)
      (cons 'module/loading $module/loading) (cons 'janet/config-bits $janet/config-bits)
      (cons 'default-peg-grammar $default-peg-grammar) (cons 'make-image-dict $make-image-dict)
      (cons 'load-image-dict $load-image-dict)))
  (define made-entries (make-weak-eq-hashtable))   ; the entries it made -> their values
  (define root-entries
    (case-lambda
      [(k dflt)
       (if (symbol? k)
           (begin
             (fill-core-registry!)
             (let* ([v (tref $load-image-dict k (cond [(assq k (core-data)) => cdr] [else jnil]))]
                    [e (if (eq? v jnil) (other-entry k) ($make-entry ($kw "value") v))])
               ;; defdyn's, which are named *out* and the like.
               (when (and e (let* ([s (symbol->string k)] [n (string-length s)])
                              (and (fx> n 2) (char=? (string-ref s 0) #\*) (char=? (string-ref s (fx- n 1)) #\*))))
                 ($put e ($kw "dyn") #t))
               (if e (begin (hashtable-set! made-entries e ($get e ($kw "value"))) (tset! $root-env k e) e) dflt)))
           dflt)]
      [()
       (jdict-kind-set! $root-env #t)
       (fill-core-registry!)
       (for-each
         (lambda (k)
           (unless (or (thas? $root-env k) (own-name? k)) (root-entries k #f)))
         (append (map car (core-data)) (dict-keys $load-image-dict) (other-names)))]))
  ;; The program's root environment table. Compiled code resolves names statically, so writing to
  ;; it does not define anything there.
  (define $root-env (new-table))
  ;; Whether a name is janetc's, not Janet's.
  (define (own-name? k)
    (let ([s (symbol->string k)]) (and (fx> (string-length s) 7) (string=? (substring s 0 7) "janetc/"))))
  (define ($setdyn k v)
    (unless (ignored-key? k)
      (if (eq? v jnil) (tdelete! (ensure-env!) k) (tset! (ensure-env!) k v)))
    v)
  ;; A program top-level var under runtime eval: its entry @{:ref @[v]} (with the var's
  ;; attributes) goes in the environment, and the program keeps the ref array as its storage.
  (define (jvar-entry! env name v . kvs)
    (let ([r (make-jarray (vector v) 1)])
      (jput-entry! env name (apply $make-entry (append kvs (list ($kw "ref") r))))
      r))
  ;; Puts the entry of a definition in the environment its form is compiled in: a module's, or
  ;; with #f the program's. The fiber that runs it may have another by then (fiber/setenv).
  (define (jput-entry! env name e) (tset! (or env top-env) name e) e)
  ;; The same for a definition of the prelude's. Unlike $root-env in a program's code, it does not
  ;; mean that the program reads the table (lower.sls, compiler-users).
  (define (jput-core-entry! name e) ($put $root-env name e))
  ;; The same for a definition under (dyn :redef), whose array is that of an earlier one under it
  ;; (specials.c defleaf and varleaf), so code compiled against that one sees the new value.
  (define (jredef-entry! env name v . kvs)
    (let* ([old (env-entry env name)]
           [r (redef-ref v (and (jtable? old) (jtruthy ($get old ($kw "redef"))) ($get old ($kw "ref"))))])
      (jput-entry! env name (apply $make-entry (append kvs (list ($kw "redef") #t ($kw "ref") r))))
      r))
  (define (jredef-var-entry! env name v . kvs)
    (let* ([old (env-entry env name)]
           [r (redef-ref v (and (jtable? old) (not (jtruthy ($get old ($kw "redef")))) ($get old ($kw "ref"))))])
      (jput-entry! env name (apply $make-entry (append kvs (list ($kw "ref") r))))
      r))
  (define (redef-ref v old)
    (if (jarray? old) (begin ($put old 0 v) old) (make-jarray (vector v) 1)))
  ;; As boot.janet's require, which runs a module's forms in a fiber whose environment is a new
  ;; one: that environment, now the running fiber's.
  (define (jmodule-env! file)
    (let ([env ($table/setproto (new-table) $root-env)])
      (tset! env ($kw "source") file)
      (tset! env ($kw "current-file") file)
      (jmodule-loading! file #t)
      (jfiber-env-set! current-fiber env)
      env))
  ;; The end of that module's forms: env is file's module, and outer the environment again.
  (define (jmodule-loaded! file env outer)
    (jmodule-loading! file #f)
    ($put $module/cache file env)
    (unless (hashtable-contains? compiled-modules file) (hashtable-set! compiled-modules file '(#f . #f)))
    ($fiber/setenv current-fiber outer))
  ;; boot.janet's module/cache and module/loading: the environments of the modules loaded, by
  ;; file, and the files being loaded. An import compiled into the program uses them as
  ;; require does.
  (define $module/cache (new-table))
  (define $module/loading (new-table))
  (define (jmodule-loading! file on?) ($put $module/loading file (if on? #t jnil)))
  ;; ---- where modules are ----
  ;; The directories of bare module names: (dyn :syspath), which starts as the first entry of
  ;; JANET_PATH or Janet's default (put-cli-dyns!), then the other entries, which cli-main adds
  ;; with module/add-syspath.
  (define (janet-path)
    (let split ([cs (string->list (or (native-getenv "JANET_PATH") ""))] [dir '()])
      (cond [(null? cs) (list (list->string (reverse dir)))]
            [(char=? (car cs) (if windows? #\; #\:)) (cons (list->string (reverse dir)) (split (cdr cs) '()))]
            [else (split (cdr cs) (cons (car cs) dir))])))
  (define (default-syspath) (let ([dir (car (janet-path))]) (if (string=? dir "") "/usr/local/lib/janet" dir)))
  (define ($janetc/more-syspaths) (list->jarray (cdr (janet-path))))
  ;; The files boot.janet's module/find tries for path p with the module/paths a program starts
  ;; with, in order, each with the loader it names: ((file . kind) ...). cur and sys stand for
  ;; (dyn :current-file) and (dyn :syspath).
  (define (default-module-files p cur sys)
    (define (has? s) (and (fx>= (string-length p) (string-length s)) (string=? s (substring p 0 (string-length s)))))
    (define (ends? s) (let ([n (string-length p)] [k (string-length s)]) (and (fx>= n k) (string=? s (substring p (fx- n k) n)))))
    (let ([bases (cond [(has? "@") '(":@all:")] [(has? ".") '(":cur:/:all:")] [(has? "/") '(".:all:")]
                       [else (map (lambda (d) (string-append d "/:all:")) (cons ":sys:" (cdr (janet-path))))])])
      (map (lambda (t) (cons (expand-module-path p (car t) cur sys) (cdr t)))
           (append
             (cond [(or (ends? ".dll") (ends? ".so")) '((":all:" . native))]
                   [(or (ends? ".jimage") (ends? ".janet")) '((":all:" . source))]
                   [else '()])
             (apply append
                    (map (lambda (b) (map (lambda (x) (cons (string-append b (car x)) (cdr x)))
                                          '((".jimage" . image) (".janet" . source) ("/init.janet" . source) (":native:" . native))))
                         bases))))))
  (define (module-file? f) (let ([f (jnative f)]) (and (file-exists? f) (not (file-directory? f)))))
  ;; The first of them that exists, as (file . kind), or #f, for an import of path p that is
  ;; compiled in the file cur.
  (define (module-file-for p cur) (find (lambda (f) (module-file? (car f))) (default-module-files p cur (default-syspath))))
  ;; module/find's error for path p.
  (define (jmodule-missing p)
    ($error ($string "could not find module " p ":"
                     (apply string-append (map (lambda (f) (string-append "\n    " (car f))) (default-module-files p (dynstr "current-file") (dynstr "syspath")))))))
  ;; ---- modules compiled into the program that an import loads when it runs ----
  ;; (lower.sls, hoist-module!). thunk runs the module's forms and gives its environment, or a
  ;; module-error when Janet would not have compiled one of them. head is its place, text
  ;; its message; sig and frames are those of the macro's fiber when a macro failed
  ;; (macro-fiber-frames), or #f.
  (define-record-type jmodule (fields file fresh? thunk) (sealed #t))
  (define-record-type module-error (fields head text sig frames) (sealed #t))
  ;; Runs the module's forms as boot.janet's dofile does by run-context: a signal of a form
  ;; other than an error does not stop the form, but no form runs after it, and the last one's
  ;; value, unless false or nil, stands for the environment: dofile propagates it from the form's
  ;; fiber, dead by then, which ends the fiber of the :source loader's defer with it.
  ;; exit?: the import has :exit true, so a failure ends the program.
  (define (load-jmodule m exit?)
    (define (loaded r f)
      (cond [(not (module-error? r)) r]
            [exit?   ; boot.janet bad-compile
             ($eprin (module-error-head r))
             (let ([f (macro-error-fiber r)])
               (if f ($debug/stacktrace f (module-error-text r) "") ($eprint (module-error-text r))))
             ($eflush)
             ($os/exit 1)]
            [else
             (let ([f (macro-error-fiber r)] [text (string-append (module-error-head r) (module-error-text r))])
               (if f ($propagate text f) ($error text)))]))
    (let ([file (jmodule-file m)] [f ($fiber/new (jmodule-thunk m) ($kw "ydt"))])
      (jmodule-loading! file #t)
      (let run ([v jnil] [stop #f])
        (let ([r ($resume f v)])
          (cond [(eq? (jfiber-status f) 'dead)
                 (jmodule-loading! file #f)
                 (if (and stop (jtruthy (car stop))) (car stop) (loaded r f))]
                [exit? ($debug/stacktrace f r "") ($eflush) ($os/exit 1)]
                [($fiber/can-resume? f)
                 ;; The module's forms look for :exit in its environment (jexit?).
                 ($put (jfiber-env f) ($kw "exit") #t)
                 (run f (list r))]
                [else (jmodule-loading! file #f) ($propagate r f)])))))
  ;; Whether a form of the program or module whose environment is env has asked to stop there
  ;; (quit), as run-context finds after each form.
  (define (jexit? env)
    (let ([env (or env top-env)])
      (and (jtruthy ($get env ($kw "exit")))
           (begin ($put env ($kw "exit") jnil) #t))))
  ;; What run-context returns for env.
  (define (jexit-value env) (let ([v ($get env ($kw "exit-value"))]) (if (eq? v jnil) env v)))
  ;; The fiber of the macro that failed, or #f.
  (define (macro-error-fiber e)
    (and (module-error-sig e)
         (let ([fb (make-jfiber void 0 #f #f (sig-status (module-error-sig e)) jnil jnil (module-error-sig e) jnil #f #f)])
           (jfiber-frames-set! fb (cons #f (module-error-frames e)))
           fb)))
  ;; The modules of the program whose imports ask the module system (lower.sls, import-mode),
  ;; by file, each with the hash of its source: module/find finds them and the :source loader
  ;; runs them, unless the file has another text by now. One lowered in place, which is loaded
  ;; once, has neither.
  (define compiled-modules (make-hashtable string-hash string=?))
  (define (jmodule-register! m hash) (hashtable-set! compiled-modules (jmodule-file m) (cons hash m)))
  (define (source-hash bv)
    (let ([n (bytevector-length bv)])
      (let loop ([i 0] [h1 #x811c9dc5] [h2 5381])
        (if (fx= i n)
            (list n h1 h2)
            (let ([b (bytevector-u8-ref bv i)])
              (loop (fx+ i 1) (fxlogand (fx* (fxlogxor h1 b) 16777619) #xffffffff) (fxlogand (fx+ (fx* h2 4093) b 1) #xffffffffffff)))))))
  (define (file-hash file)
    (source-hash (call-with-port (open-file-input-port (jnative file)) get-bytevector-all*)))
  (define ($janetc/compiled-module? file)
    (let ([c (and (string? file) (hashtable-ref compiled-modules file #f))])
      (and c (or (not (module-file? file)) (equal? (file-hash file) (car c))))))
  ;; dofile runs the functions of a file that names one of debugging-names as bytecode, those
  ;; before the name too.
  (define ($janetc/debugged-file! file)
    (when (and (not vm-functions?) (string? file) (module-file? file))
      (let* ([text (utf8->string (call-with-port (open-file-input-port (jnative file)) get-bytevector-all*))] [n (string-length text)])
        (define (delimiter? c) (or (char<=? c #\space) (memv c '(#\( #\) #\[ #\] #\{ #\} #\" #\` #\' #\~ #\, #\; #\| #\@ #\#))))
        (let loop ([i 0] [start 0])
          (cond [(or (fx= i n) (delimiter? (string-ref text i)))
                 (cond [(and (fx>= (fx- i start) 8) (char=? (string-ref text start) #\d)
                             (exists (lambda (name) (string=? (symbol->string name) (substring text start i))) debugging-names))
                        (jvm-functions!)]
                       [(fx< i n) (loop (fx+ i 1) (fx+ i 1))])]
                [else (loop (fx+ i 1) start)]))))
    jnil)
  (define (get-bytevector-all* p) (let ([bv (get-bytevector-all p)]) (if (eof-object? bv) (bytevector) bv)))
  ;; args: the options of the import. Those of dofile that change what runs, and an environment
  ;; made otherwise, take the source.
  (define ($janetc/loads-compiled? file args)
    (and ($janetc/compiled-module? file)
         (cdr (hashtable-ref compiled-modules file #f))
         (eq? ($dyn ($kw "module-make-env")) jnil)
         (let loop ([a ($->list args)])
           (or (null? a) (and (jkw? (car a)) (member (jkw-name (car a)) '("as" "prefix" "only" "export" "fresh" "exit")) (pair? (cdr a)) (loop (cddr a)))))))
  (define ($janetc/load-compiled file args)
    (load-jmodule (cdr (hashtable-ref compiled-modules file #f))
                  (let loop ([a ($->list args)])
                    (cond [(null? a) #f] [(string=? (jkw-name (car a)) "exit") (jtruthy (cadr a))] [else (loop (cddr a))]))))
  ;; A relative path is relative to (dyn :current-file) as the import runs, which is not the
  ;; file the import is in when a function of a module is called later. from: (path . that
  ;; file). The module that path then means, by its file; file when it is the same.
  (define (module-file-now file from)
    (define (dir f) (let ([d (path-parent f)]) (if (string=? d "") "." d)))
    (define (cur) (let ([f ($dyn ($kw "current-file"))]) (if (string? f) f "")))
    (if (string=? (dir (cur)) (dir (cdr from)))
        file
        (let ([files (map car (filter (lambda (f) (eq? (cdr f) 'source)) (default-module-files (car from) (dynstr "current-file") (dynstr "syspath"))))])
          (cond [(member file files) file]
                [(find (lambda (f) (not (eq? ($get $module/cache f) jnil))) files)]
                [(exists module-file? files) file]
                [else (jmodule-missing (car from))]))))
  ;; boot.janet's import* of such a module, or of the file of one whose forms are among the
  ;; program's own. macros: the names of its macros, as compiled code keeps no entries for them
  ;; unless it may look one up. from: see module-file-now, #f for a path that is not relative.
  (define ($import-module m prefix export? only macros from exit?)
    (let* ([file (if (string? m) m (jmodule-file m))] [target (or (current-env) jnil)]
           [now (if from (module-file-now file from) file)]
           [m (if (string=? now file) m now)] [file now]
           [cached (if (or (string? m) (not (jmodule-fresh? m))) ($get $module/cache file) jnil)]
           [env (cond [(jtruthy cached) cached]
                      [(or (string? m) (jtruthy ($get $module/loading file)))
                       ($error ($string "circular dependency " file " detected"))]
                      [else (let ([env (load-jmodule m exit?)]) ($put $module/cache file env) env)])])
      (jmodule-macros! env macros)
      (jmerge-module! target env prefix export? only)
      target))
  (define (jmodule-macros! env macros)
    (when (table? env)
      (for-each (lambda (n)
                  (unless (thas? env n)
                    (tset! env n ($make-table ($kw "macro") #t))))
                macros)))
  (define (jimport! module prefix export? only) (jmerge-module! (or (current-env) jnil) module prefix export? only))
  ;; boot.janet merge-module. only: a list of names, or #f. target is nil in a fiber without an
  ;; environment, whose import then fails as in Janet.
  (define (jmerge-module! target module prefix export? only)
    ;; Another value has no symbol for a key, if it has keys at all.
    (if (not (jdict? module))
        ($next module)
        (each-entry module (lambda (k e)
          (when (and (symbol? k) (table? e) (not (jtruthy ($get e ($kw "private")))) (or (not only) (memq k only)))
            ($put target (string->symbol (string-append prefix (symbol->string k)))
                  ($table/setproto ($make-table ($kw "private") (not export?)) e))))))
    jnil)
  ;; The entry of a name in the environment of its module, or in the program's (env #f): compiled
  ;; code refers to its own scope's bindings wherever it runs.
  (define (env-entry env name) (jenv-ref (or env top-env) name))
  ;; The array holding a var that varfn made, for the forms after it (lower.sls, after-varfns).
  (define (jvar-ref env name)
    (let ([e (env-entry env name)]) (if (table? e) ($get e ($kw "ref")) jnil)))
  (define (jbound? env name) (table? (env-entry env name)))
  ;; The entry of a name that an import may have bound again, as code compiled now refers to
  ;; it: a constant's value, or a var's :ref array. core gives the core definition of a name that
  ;; has no entry.
  (define-record-type jentry-record (fields ref value var? macro?) (sealed #t))
  (define (jentry env name core)
    (let ([e (env-entry env name)])
      (if (table? e)
          (let ([r ($get e ($kw "ref"))]) (make-jentry-record (and (jarray? r) r) ($get e ($kw "value")) (entry-var? e r) (jtruthy ($get e ($kw "macro")))))
          (make-jentry-record #f (core) #f #f))))
  (define (jentry-value e) (let ([r (jentry-record-ref e)]) (if r ($get r 0) (jentry-record-value e))))
  (define (jentry-var? e) (jentry-record-var? e))
  (define (entry-var? e r) (and (jarray? r) (not (jtruthy ($get e ($kw "redef"))))))
  (define (jentry-set! e v) ($put (jentry-record-ref e) 0 v))
  ;; ---- definitions made by code the program evaluates (lower.sls, form-guard) ----
  ;; The entry of name where it is another definition than the one compiled code has, else #f.
  ;; static: that one's value, or with ref? its :ref array.
  (define (jentry-changed env name static ref?)
    (let ([e (env-entry env name)])
      (and (table? e)
           (let* ([r ($get e ($kw "ref"))] [v ($get e ($kw "value"))] [macro? (jtruthy ($get e ($kw "macro")))])
             (cond [(jarray? r) (if (and ref? (eq? r static)) #f (make-jentry-record r jnil (entry-var? e r) macro?))]
                   [(and (not ref?) (eqv? v static)) #f]
                   [else (make-jentry-record #f v #f macro?)])))))
  ;; What a form uses for a name with entry record e (or #f): static's like.
  (define (jentry-use e static) (cond [(not e) static] [(jentry-record-ref e)] [else (jentry-record-value e)]))
  ;; The binding of source-globals (lower.sls) for a name that entry record e has.
  (define (jentry-binding e)
    (let ([r (jentry-record-ref e)])
      (cond [(jentry-record-macro? e) (cons 'macro (jentry-value e))]
            [r (cons 'var r)]
            [else (cons 'def (jentry-value e))])))
  ;; An environment's entry as (def . value), (var . ref array) or (macro . function): util.c
  ;; janet_binding_from_entry.
  (define (entry-binding e)
    (let ([ref ($get e ($kw "ref"))] [value ($get e ($kw "value"))])
      (cond [(jtruthy ($get e ($kw "macro")))
             (cons 'macro (if (and (jarray? ref) (jtruthy ($get e ($kw "redef")))) ($get ref 0) value))]
            [(jarray? ref) (cons 'var ref)]
            [else (cons 'def value)])))
  ;; Whether a form compiled for these names has the same code now. names: a list of core, names
  ;; of Janet's core that nothing defines; macros, those of the program as it defined them;
  ;; others, which are no macros; needs, names that have an entry. tests: the results of more tests.
  (define (jform-ok? env names . tests)
    (define-values (core macros others needs) (apply values names))
    ;; varfn puts Janet's own entry of a core name in the environment.
    (define (core-entry? n e)
      (let ([c ($get $root-env n)])
        (and (table? c) (for-all (lambda (k) (eqv? ($get e ($kw k)) ($get c ($kw k)))) '("value" "macro")) (not (jarray? ($get e ($kw "ref")))))))
    (define (entry n) (let ([e (env-entry env n)]) (and (table? e) (not (core-entry? n e)) e)))
    (define (macro? e) (jtruthy ($get e ($kw "macro"))))
    (and (for-all values tests)
         (for-all (lambda (n) (not (entry n))) core)
         (for-all (lambda (n) (let ([e (entry n)]) (or (not e) (eq? ($get e ($kw "value")) (hashtable-ref program-macros e #f))
                                                       (table? ($table/getproto e))))) macros)
         (for-all (lambda (n) (let ([e (entry n)]) (not (and e (macro? e))))) others)
         (for-all (lambda (n) (and (jbound? env n) (undeprecated? env n))) needs)))
  (define (undeprecated? env n) (not (jtruthy ($get (env-entry env n) ($kw "deprecated")))))
  ;; Whether name is bound, and where entry record e tells of another definition than the
  ;; compiled one that is of the same kind, and its use needs no warning.
  (define (jentry-ok? env name e ref?)
    (and (jbound? env name)
         (or (not e) (and (eq? (and (jentry-record-ref e) #t) ref?) (undeprecated? env name)))))
  ;; Whether Janet compiles a call with n arguments, and some it splices, of the definition of
  ;; entry record e, which is #f for the one compiled code has (compile.c janetc_call).
  (define (jcall-ok? e n splice?)
    (or (not e) (jentry-record-ref e)
        (let ([v (jentry-record-value e)])
          (cond [($cfunction? v) #t]
                [(procedure? v)
                 (let ([m (jfn-mask v)])
                   (and (or (< m 0) (< n (integer-length m)))
                        (or splice? (>= n (- (integer-length (logand m (- m))) 1)))))]
                [(or (eq? v jnil) ($abstract? v)) #t]
                [(jkw? v) (or splice? (> n 0))]
                [else (if splice? (<= n 1) (= n 1))]))))
  ;; What a macro did to a container of the program's as it was built (lower.sls, sync-containers!).
  (define (jreplay-array! a keep . added)
    (let loop () (when (> ($length a) keep) ($array/pop a) (loop)))
    (for-each (lambda (x) ($array/push a x)) added))
  (define (jreplay-buffer! b s) ($buffer/clear b) ($buffer/push-string b s))
  (define (jreplay-table! t . kvs)
    (let loop ([l kvs]) (unless (null? l) ($put t (car l) (cadr l)) (loop (cddr l)))))
  ;; cli-main's run-main, where the program's main is known only now.
  (define (jset-main-entry!)
    (let ([e (env-entry #f 'main)])
      (when (table? e)
        (let ([m (jentry-value (jentry #f 'main void))])
          (when (jtruthy m) (set! main-call (lambda () (set! jtf-ta m) ($apply m ($->list ($dyn ($kw "args")))))))))))
  ;; The compile warnings the program's build has shown.
  (define shown-warnings '())
  (define (jwarnings! l) (set! shown-warnings l))
  (define ($janetc/warned? msg level where line col)
    (and (member (string-append ($string where ":" line ":" col ": compile warning (" level "): ") ($string msg "\n")) shown-warnings) #t))
  ;; Runs a part of a program's or a module's text, by the prelude's run-source. env: the
  ;; module's environment, or #f for the program's. Returns env.
  (define (jrun-source run text env part)
    (let-values ([(start end line col file main? rest?) (apply values part)])
      (run (substring text start end) line col (or env ($fiber/getenv ($fiber/current))) file main?)
      (when (and main? rest?) (jset-main-entry!))
      env))
  ;; A name some varfn, or an import of a module that is not lowered here, may have bound by the
  ;; time it is used.
  (define (jlate-ref env name)
    (let ([e (env-entry env name)])
      (cond [(not (table? e)) (jfail "unknown symbol ~a" name)]
            [(jarray? ($get e ($kw "ref"))) ($get ($get e ($kw "ref")) 0)]
            [else ($get e ($kw "value"))])))
  (define (jlate-set! env name v)
    (let ([e (env-entry env name)])
      (if (and (table? e) (jarray? ($get e ($kw "ref"))))
          ($put ($get e ($kw "ref")) 0 v)
          (if (table? e) (jfail "cannot set constant") (jfail "unknown symbol ~a" name)))))
  (define-cfun ($fiber/getenv f) (1 1 fiber) (or (jfiber-env f) jnil))
  (define-cfun ($fiber/setenv f t) (2 2 fiber (? table)) (jfiber-env-set! f (if (eq? t jnil) #f t)) f)
  (define-cfun ($fiber/last-value f) (1 1 fiber) (jfiber-last f))
  ;; dead, error and user0-user4 are terminal (Janet's "termination" signals); a fiber stopped
  ;; by debug, yield or user5-user9 (the last two named interrupted and suspended) may be resumed.
  (define terminal-statuses '(dead error alive user0 user1 user2 user3 user4))
  (define-cfun ($fiber/can-resume? f) (1 1 fiber) (not (memq (jfiber-status f) terminal-statuses)))
  ;; The status keywords, looked up once rather than through the keyword table on every call.
  (define fiber-status-kws
    (map (lambda (s) (cons s ($kw (symbol->string s))))
         '(dead alive pending new error debug user0 user1 user2 user3 user4 user5 user6 user7 interrupted suspended)))
  (define ($fiber/status f)
    (unless (jfiber? f) (jfail "bad slot #0, expected fiber, got ~a" ($describe f)))
    (let ([s (jfiber-status f)])
      (cond [(assq s fiber-status-kws) => cdr] [else ($kw (symbol->string s))])))
  (define ($fiber/current) (or current-fiber jnil))
  (define ($fiber/root) (or root-fiber jnil))
  ;; janetc fibers have no Janet value stack: maxstack is recorded and reported only.
  (define fiber-maxstacks (make-weak-eq-hashtable))
  (define ($fiber/maxstack f)
    (unless (jfiber? f) (jfail "bad slot #0, expected fiber, got ~a" ($describe f)))
    (hashtable-ref fiber-maxstacks f 2147483647))
  (define-cfun ($fiber/setmaxstack f n) (2 2 fiber int)
    (when (< n 0) (jfail "expected positive integer"))
    (hashtable-set! fiber-maxstacks f n)
    f)
  ;; `cancel` resumes a fiber with this token; the fiber raises the error where it is suspended.
  (define-record-type cancel-token (fields error) (sealed #t))
  ;; A fiber's body carries no exception handler of its own: a handler in a fiber's dynamic
  ;; extent is unwound and rewound on every switch, which made each task switch several times
  ;; dearer. Instead a fiber starts on `base-launch`, a continuation captured once inside
  ;; jmain's handler, so its errors reach `fiber-error-handler` and never a handler of
  ;; whichever code happened to resume it first.
  (define (fiber-body fb val)
    (let ([f (jfiber-fn fb)])
      (when (cancel-token? val) ($error (cancel-token-error val)))
      (let ([r (if (if (eq? val jnil) (fiber-fn-needs-one? f) (let ([m (procedure-arity-mask f)]) (logbit? 1 (if (eqv? m -1) (jfn-mask f) m)))) (f val) (f))])
        (jfiber-sig-set! fb 0)
        (jfiber-status-set! fb 'dead)
        r)))
  ;; fiber/new gives a function its least number of arguments, nils, and a first resume with nil
  ;; leaves them (vm.c). An asm closure takes any count of arguments and checks it itself.
  (define (fiber-fn-needs-one? f)
    (let ([info (bc-function-info f)])
      (if info (fx> (bcdef-min-arity (car info)) 0) (not (logbit? 0 (procedure-arity-mask f))))))
  ;; The error a fiber with recorded frames last failed with, and those frames, for the uncaught
  ;; error report once the root task's error leaves it. An error a child fiber passed on to its
  ;; resumer keeps the child's frames first, as debug.c prints the fiber chain.
  ;; A fiber's own frames come first in jfiber-frames, then the frames of the children it passed
  ;; the error on from (chain-frames gives them as printed).
  (define failed-frames #f)
  (define (chain-frames fb)
    (let ([fs (jfiber-frames fb)]) (if (pair? fs) (append (cdr fs) (list (car fs))) '())))
  ;; The same for a fiber that a signal suspended: the children the signal passed through, then
  ;; its own, from the continuation k.
  (define (signal-frames fb tk)
    (let ([fs (jfiber-frames fb)])
      (append (if (pair? fs) (cdr fs) '()) (if tk (list tk) '()))))
  ;; The same for a fiber waiting for the child it resumed, whose own children come first, down
  ;; to the running fiber; k is its continuation.
  (define (waiting-frames fb k)
    (let loop ([fb fb] [out '()])
      (let ([tk (fiber-frames-k fb k)])
        (cond [(not tk) out]
              [(tfk-waiting? tk) (loop (resumed-child fb) (cons tk out))]
              [else (cons (make-tfk (tfk-k tk) (tfk-base tk) #f) out)]))))
  ;; The stack trace of a failed fiber, as text.
  (define (jfiber-trace fb)
    (call-with-string-output-port (lambda (o) (display-frames (chain-frames fb) o))))
  ;; The fiber of a macro that raised c, as compile gives it (compile.c, macrofiber): failed, its
  ;; frames read from k down to the caller of the macro, whose continuation is below.
  ;; With a signal and its value, that of one that made this signal.
  (define (macro-fiber c k below . signal)
    (let ([fb (if (null? signal)
                  (make-jfiber void 0 #f #f 'error c jnil sig-error jnil #f #f)
                  (make-jfiber void 0 #f #f (sig-status (car signal)) jnil (cadr signal) (car signal) jnil #f #f))])
      (jfiber-frames-set! fb
        (cons (make-tfk k (frame-depth below) #f)
              (if (and failed-frames (eq? (car failed-frames) c)) (cdr failed-frames) '())))
      fb))
  ;; The signal of such a fiber, and its frames as data (tf-frames), for a program to hold.
  (define (macro-fiber-frames fb)
    (values (jfiber-sig fb)
            (guard (c [#t '()])
              (apply append (map (lambda (tk) (if (tfk? tk) (tf-frames tk) (list tk))) (chain-frames fb))))))
  (define (fiber-failed! fb c)
    (when tf-sites
      (jfiber-frames-set! fb (cons (make-tfk (call/cc (lambda (k) k)) (fiber-base fb) #f)
                                   (if (and failed-frames (eq? (car failed-frames) c)) (cdr failed-frames) '())))
      (set! failed-frames (cons c (chain-frames fb))))
    (jfiber-error-set! fb c) (jfiber-sig-set! fb sig-error) (jfiber-status-set! fb 'error)
    (jerror-value c))
  ;; try without a fiber binding, whose body Janet runs in a fiber (lower.sls, try-call):
  ;; (jtry f) is (f)'s value, or a jcaught for the error it raised.
  (define-record-type jcaught (fields c) (sealed #t))
  ;; In the program's own fiber, f is what a propagated ok signal ends (see leave-fiber).
  (define (jtry f)
    (let* ([own? (eq? current-fiber program-fiber)] [outer form-end]
           [r (call/1cc
                (lambda (esc)
                  (when own? (set! form-end (lambda (v) (esc (lambda () v)))))
                  (with-exception-handler
                    (lambda (c) (esc (lambda () (make-jcaught c))))
                    (lambda () (let ([v (f)]) (lambda () v))))))])
      (when own? (set! form-end outer))
      (r)))
  (define (jcaught-value x) (jerror-value (jcaught-c x)))
  (define (fiber-start fb val)
    (if base-launch
        (base-launch (cons fb val))
        ;; Outside jmain (macros at compile time): a handler per fiber, whose frames end where it
        ;; starts.
        ((jfiber-caller fb)
         ((call/cc
            (lambda (below)
              (hashtable-set! fiber-bases fb (frame-depth below))
              (with-exception-handler
                (lambda (c) (let ([v (fiber-failed! fb c)]) (below (lambda () v))))
                (lambda () (let ([v (fiber-body fb val)]) (lambda () v))))))))))
  (define (frame-depth k) ((inspect/object k) 'depth))
  ;; The base (tfk) of the frames of a fiber started so; a fiber of a program has only its own.
  (define fiber-bases (make-weak-eq-hashtable))
  (define (fiber-base fb) (hashtable-ref fiber-bases fb 0))
  (define (fiber-error-handler c)
    (let ([fb current-fiber])
      (if fb
          ((jfiber-caller fb) (fiber-failed! fb c))
          (begin (report-root-error c) (exit 1)))))
  (define (report-root-error c)
    (flush-output-port (current-output-port))
    (let ([e (current-error-port)])
      (display "error: " e) (display (error-text (jerror-value c)) e) (newline e)
      (display-frames (cond [(pair? root-frames) root-frames]
                            [(and failed-frames (eq? (car failed-frames) c)) (cdr failed-frames)]
                            [else '()])
                      e)
      (flush-output-port e)))
  ;; janet_call (vm.c): a function the runtime calls back (a *out* function) runs with
  ;; coerce_error set, so an await anywhere, or another signal from the calling fiber, is
  ;; raised as an error instead of suspending.
  (define coerce-fiber #f)
  (define signal-names '#("ok" "error" "debug" "yield" "user0" "user1" "user2" "user3" "user4" "user5" "user6" "user7"
                          "interrupt" "await"))
  (define (call-coerced f . args)
    (let ([old coerce-fiber])
      (dynamic-wind
        (lambda () (set! coerce-fiber (or current-fiber 'top)))
        (lambda () (apply f args))
        (lambda () (set! coerce-fiber old)))))
  (define (coerce-check sig val)
    (when (and coerce-fiber (or (fx= sig (sig-user 9)) (eq? current-fiber coerce-fiber)))
      ($error (string-append ($describe (if (fx= sig (sig-user 9)) jnil val)) " coerced from "
                             (vector-ref signal-names sig)
                             " to error"))))
  (define (coerce-fail who)
    (when coerce-fiber (jfail "cannot ~a inside janet_call" who)))
  ;; Janet runs a macro in a fiber of its own; here it runs in the fiber that compiles, which a
  ;; signal of the macro must not suspend: it goes to on-signal, a procedure of the signal and its
  ;; value that does not return.
  (define macro-signals #f)   ; (fiber . on-signal) of the innermost macro that runs
  (define (call-as-macro thunk on-signal)
    (let ([outer macro-signals] [own (cons current-fiber on-signal)])
      (dynamic-wind (lambda () (set! macro-signals own)) thunk (lambda () (set! macro-signals outer)))))
  ;; Suspends the current fiber with a signal; returns the value it is resumed with.
  (define (emit sig val)
    (let ([fb current-fiber])
      (when (and macro-signals (eq? fb (car macro-signals))) ((cdr macro-signals) sig val))
      (unless (fx= sig sig-error) (coerce-check sig val))
      (unless fb
        (jfail "~a: not inside a fiber" (if (fx= sig sig-yield) "yield" "signal")))
      (call/1cc (lambda (k)
                  (jfiber-k-set! fb k)
                  (jfiber-sig-set! fb sig)
                  (jfiber-status-set! fb (sig-status sig))
                  ((jfiber-caller fb) val)))))
  (define (emit-checked sig val) (uncancelled (emit sig val)))
  ;; What a fiber is resumed with, unless cancel resumes it.
  (define (uncancelled v) (if (cancel-token? v) ($error (cancel-token-error v)) v))
  ;; The fibers resume has entered and not yet left, innermost first: the child links
  ;; (fiber->child) that debug/lineage follows.
  (define ($debug/lineage fb)
    (unless (jfiber? fb) (jfail "bad slot #0, expected fiber, got ~a" ($describe fb)))
    ;; Outermost first. The root task is entered by the event loop, not by resume.
    (let* ([chain (reverse fiber-chain)]
           [chain (if (and root-fiber (not (memq root-fiber chain))) (cons root-fiber chain) chain)]
           [tail (or (memq fb chain) (list fb))]
           [a ($make-array)])
      (for-each (lambda (f) ($array/push a f)) tail)
      a))
  ;; janetc fibers keep no Janet value stack, so no arguments are ever pending on one.
  (define ($debug/arg-stack fb)
    (unless (jfiber? fb) (jfail "bad slot #0, expected fiber, got ~a" ($describe fb)))
    ($make-array))
  (define (resume-raw fb val)
    (let ([st (jfiber-status fb)] [prev current-fiber] [chain fiber-chain])
      (when (memq st terminal-statuses) (jfail "cannot resume fiber with status :~a" st))
      (set! current-fiber fb)
      (set! fiber-chain (cons fb chain))
      (unless root-fiber (set! root-fiber fb))
      (let ([r (call/1cc
                 (lambda (ret)
                   (jfiber-caller-set! fb ret)
                   (jfiber-status-set! fb 'alive)
                   (if (eq? st 'new) (fiber-start fb val) ((jfiber-k fb) val))))])
        (set! current-fiber prev)
        (set! fiber-chain chain)
        (when (eq? root-fiber fb) (unless prev (set! root-fiber #f)))
        r)))
  (define program-fiber #f)
  (define (resume-with fb val)
    (unless (jfiber? fb) (jfail "expected fiber, got ~a" ($describe fb)))
    ;; vm.c janet_check_can_resume: a task is the event loop's to run. The program's own code is
    ;; no task in Janet, but a fiber that run-context resumes in one.
    (when (and current-fiber (task? fb)
               (not (and (eq? fb program-fiber) (eq? (jfiber-status fb) 'alive))))
      (jfail (if (cancel-token? val) "cannot cancel root fiber, use ev/cancel" "cannot resume root fiber, use ev/go")))
    (let loop ([val val])
      (let* ([r (resume-raw fb val)] [sig (jfiber-sig fb)])
        (cond [(or (fx= sig 0) (logbit? sig (jfiber-mask fb)))
               (jfiber-last-set! fb r)
               r]
              [(fx= sig sig-error) (raise (jfiber-error fb))]
              ;; Not ours to catch: the resumer's fiber signals in turn, and the value it is
              ;; resumed with goes on to the child.
              [current-fiber (loop (signal-through fb sig r))]
              [else (jfiber-last-set! fb r) r]))))
  (define (task? fb) (fx> (jfiber-sched fb) 0))
  (define $resume
    (case-lambda [(fb) (resume-with fb jnil)] [(fb val) (resume-with fb val)]))
  (define (cancel fb err)
    (unless (jfiber? fb) (jfail "expected fiber, got ~a" ($describe fb)))
    (resume-with fb (make-cancel-token err)))
  (define ($cancel fb err) (cancel fb err))
  (define $yield
    (case-lambda [() (emit-checked sig-yield jnil)] [(val) (emit-checked sig-yield val)]))
  (define (signal-code what0)
    (define what (z0 what0))
    ;; An integer names a user signal (corelib.c): (signal 0 x) is user0.
    (cond [(fixnum? what)
           (unless (fx<= 0 what 9) (jfail "expected user signal between 0 and 9, got ~a" what))
           (sig-user what)]
          [(jkw? what)
           (let ([n (jkw-name what)])
             (let loop ([names (vector->list signal-names)] [i 0])
               (cond [(null? names) (jfail "unknown signal ~a" ($describe what))]
                     [(string=? n (car names)) i]
                     [else (loop (cdr names) (fx+ i 1))])))]
          [else (slot-fail 0 "keyword" what)]))
  (define-cfun $signal (1 2)
    (case-lambda
      [(what) ($signal what jnil)]
      [(what x) (let ([sig (signal-code what)])
                  (cond [(fx= sig sig-error) ($error x)]
                        [(fx= sig 0) x]
                        [else (emit-checked sig x)]))]))

  ;; (debug &opt x) (corelib.c): a debug signal to the parent fiber, which leaves this fiber
  ;; with status :debug and resumable; returns the value it is resumed with.
  (define $debug
    (case-lambda [() (emit-checked sig-debug jnil)] [(x) (emit-checked sig-debug x)]))
  ;; trace/untrace (corelib.c) set a flag on a function that makes every call print
  ;; "trace (name arg...)" to (dyn :err). Here the flag is membership in a weak table; compiled
  ;; named functions (defn, (fn name ...)) test the box `jtrace-on` (the number of traced
  ;; functions) on entry and report through jtrace-call, so untraced programs pay one test per
  ;; such call.
  (define traced (make-weak-eq-hashtable))
  (define jtrace-on (box 0))
  (define-cfun ($trace f) (1 1 function)
    (unless (hashtable-contains? traced f)
      (hashtable-set! traced f #t) (set-box! jtrace-on (fx+ (unbox jtrace-on) 1)))
    f)
  (define-cfun ($untrace f) (1 1 function)
    (when (hashtable-contains? traced f)
      (hashtable-delete! traced f) (set-box! jtrace-on (fx- (unbox jtrace-on) 1)))
    f)
  ;; vm.c vm_do_trace: the function's name, then each argument printed with %p.
  ;; debug/fbreak and debug/unfbreak (debug.c): a breakpoint is the high bit of an instruction's
  ;; opcode. A program that names the functions here runs its own functions as bytecode (see
  ;; jvm-functions!). A native function, one of janetc's core, has no instructions: any pc
  ;; breaks on entry, by the hook of trace, which has the functions with a name.
  (define fbreaks (make-weak-eq-hashtable))
  (define (set-break! def pc on?)
    (let ([code (bcdef-bytecode def)])
      (unless (and (fx>= pc 0) (fx< pc (vector-length code))) (jfail "invalid bytecode offset"))
      (let ([w (vector-ref code pc)])
        (vector-set! code pc (if on? (fxior w #x80) (fxand w (fxnot #x80)))))))
  (define (function-break! f pc on?)
    (let ([info (bc-function-info f)])
      (cond [info (set-break! (car info) pc on?)]
            [(fx< pc 0) (jfail "invalid bytecode offset")]
            [(eq? on? (hashtable-contains? fbreaks f)) (void)]
            [on? (hashtable-set! fbreaks f #t) (set-box! jtrace-on (fx+ (unbox jtrace-on) 1))]
            [else (hashtable-delete! fbreaks f) (set-box! jtrace-on (fx- (unbox jtrace-on) 1))])
      jnil))
  (define-cfun $debug/fbreak (1 2 function int)
    (case-lambda [(f) (function-break! f 0 #t)] [(f pc) (function-break! f pc #t)]))
  (define-cfun $debug/unfbreak (1 2 function int)
    (case-lambda [(f) (function-break! f 0 #f)] [(f pc) (function-break! f pc #f)]))
  ;; janet_debug_find: the instruction of a function of the source nearest to the position,
  ;; but not after it.
  (define (source-break! source line column on?)
    (let ([best #f] [pc 0] [best-line -1] [best-column -1] [seen (make-eq-hashtable)])
      (define (scan def)
        (unless (hashtable-contains? seen def)
          (hashtable-set! seen def #t)
          (let ([m (bcdef-sourcemap def)])
            (when (and m (equal? (bcdef-source def) source))
              (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length m)))
                (let ([l (car (vector-ref m i))] [c (cdr (vector-ref m i))])
                  (when (and (<= l line) (>= l best-line) (<= c column) (or (> l best-line) (> c best-column)))
                    (set! best-line l) (set! best-column c) (set! pc i) (set! best def))))))
          (vector-for-each scan (bcdef-defs def))))
      (vector-for-each (lambda (info) (when (car info) (scan (car info))))
        (with-mutex bc-functions-lock (let-values ([(fs infos) (hashtable-entries bc-functions)]) infos)))
      (unless best (jfail "could not find breakpoint"))
      (set-break! best pc on?)
      jnil))
  (define-cfun ($debug/break source line column) (3 3 string int int) (source-break! source line column #t))
  (define-cfun ($debug/unbreak source line column) (3 3 string int int) (source-break! source line column #f))
  ;; vm.c janet_step: runs a fiber to its next instruction, by breakpoints set where that may be.
  (define-cfun $debug/step (1 2 fiber)
    (case-lambda
      [(fb) ($debug/step fb jnil)]
      [(fb x)
       (when (memq (jfiber-status fb) '(alive dead error))
         (jfail "cannot step fiber with status :~a" (jfiber-status fb)))
       (let*-values ([(def pc)
                      (if (eq? (jfiber-status fb) 'new)
                          (let ([info (bc-function-info (jfiber-fn fb))]) (if info (values (car info) 0) (values #f 0)))
                          (let ([l (bc-stack-ref fb)])
                            (if (pair? l)
                                (values (vector-ref (car l) 0) (or (vector-ref (car l) 7) (vector-ref (car l) 6)))
                                (values #f 0))))]
                     [(code) (if def (bcdef-bytecode def) '#())]
                     [(nexts) (if def
                                  (let ([w (vector-ref code pc)])
                                    (case (bc-op w)
                                      [(1 3 4 54) '()]
                                      [(28) (list (fx+ pc (bc-ds w)))]
                                      [(29 30) (list (fx+ pc 1) (fx+ pc (bc-es w)))]
                                      [else (list (fx+ pc 1))]))
                                  '())])
         (let ([old (map (lambda (i) (vector-ref code i)) nexts)])
           (for-each (lambda (i) (set-break! def i #t)) nexts)
           (let ([r (resume-raw fb x)])
             (for-each (lambda (i w) (vector-set! code i w)) nexts old)
             (jfiber-last-set! fb r)
             r)))]))
  ;; ---- Janet bytecode (asm.c, bytecode.c, vm.c) --------------------------------
  ;; janetc compiles Janet to native code, so its own functions have no bytecode. asm
  ;; assembles Janet's assembly format into a funcdef (32-bit instruction words, as asm.c
  ;; encodes them) and wraps it in a closure that runs those words with a port of vm.c's
  ;; interpreter. disasm gives the full description of such a function. A native closure
  ;; registered with jfn-source! is compiled from its source form on first disasm by the
  ;; compiler (janetc bytecode) installs; otherwise disasm reports only the arity its arity
  ;; mask shows (see bc-native-disasm).
  (define-record-type bcdef
    (fields (mutable name) (mutable source) (mutable arity) (mutable min-arity) (mutable max-arity)
            (mutable vararg) (mutable structarg) (mutable namedargs) (mutable slotcount)
            (mutable bytecode) (mutable constants) (mutable defs) (mutable environments)
            (mutable sourcemap) (mutable symbolmap) (mutable closure-bitset) (mutable envsizes)
            upnames)
    (sealed #t))
  (define bc-op-names
    '#("noop" "err" "tchck" "ret" "retn" "addim" "add" "subim" "sub" "mulim" "mul" "divim" "div"
       "divf" "mod" "rem" "band" "bor" "bxor" "bnot" "sl" "slim" "sr" "srim" "sru" "sruim" "movf"
       "movn" "jmp" "jmpif" "jmpno" "jmpni" "jmpnn" "gt" "gtim" "lt" "ltim" "eq" "eqim" "cmp" "ldn"
       "ldt" "ldf" "ldi" "ldc" "ldu" "lds" "setu" "clo" "push" "push2" "push3" "pusha" "call"
       "tcall" "res" "sig" "prop" "in" "get" "put" "geti" "puti" "len" "mkarr" "mkbuf" "mkstr"
       "mkstu" "mktab" "mktup" "mkbtp" "gte" "lte" "next" "neq" "neqim" "cncl"))
  ;; janet_instructions: the operand layout of each opcode.
  (define bc-op-types
    '#(0 S ST S 0 SSI SSS SSI SSS SSI SSS SSI SSS SSS SSS SSS SSS SSS SSS SS SSS SSI SSS SSI SSS
       SSU SS SS L SL SL SL SL SSS SSI SSS SSI SSS SSI SSS S S S SI SC SES S SES SD S SS SSS S SS
       S SSS SSU SSS SSS SSS SSS SSU SSU SS S S S S S S S SSS SSS SSS SSS SSI SSS))
  (define bc-op-count (vector-length bc-op-names))
  (define bc-op-table
    (let ([h (make-hashtable string-hash string=?)])
      (do ([i 0 (fx+ i 1)]) ((fx= i bc-op-count) h) (hashtable-set! h (vector-ref bc-op-names i) i))))
  ;; Type flags (1 << JanetType) for tchck.
  (define bc-type-aliases
    (let* ([b (lambda (i) (fxsll 1 i))]
           [bytes (fxior (b 4) (b 5) (b 6) (b 11))] [indexed (fxior (b 7) (b 8))] [dict (fxior (b 9) (b 10))])
      `(("abstract" . ,(b 14)) ("array" . ,(b 7)) ("boolean" . ,(b 2)) ("buffer" . ,(b 11))
        ("callable" . ,(fxior (b 12) (b 13) bytes indexed dict (b 14))) ("cfunction" . ,(b 13))
        ("dictionary" . ,dict) ("fiber" . ,(b 3)) ("function" . ,(b 12)) ("indexed" . ,indexed)
        ("keyword" . ,(b 6)) ("nil" . ,(b 1)) ("number" . ,(b 0)) ("pointer" . ,(b 15))
        ("string" . ,(b 4)) ("struct" . ,(b 10)) ("symbol" . ,(b 5)) ("table" . ,(b 9)) ("tuple" . ,(b 8)))))
  (define (bc-type-index x)
    (cond [(number? x) 0] [(eq? x jnil) 1] [(boolean? x) 2] [(jfiber? x) 3] [(string? x) 4]
          [(symbol? x) 5] [(jkw? x) 6] [(jarray? x) 7] [($tuple? x) 8] [(table? x) 9] [(struct? x) 10]
          [(jbuffer? x) 11] [(procedure? x) 12] [else 14]))
  (define (bc-int? x)
    (or (and (fixnum? x) (<= -2147483648 x 2147483647))
        (and (flonum? x) (flinteger? x) (fl<= -2147483648.0 x 2147483647.0))))
  (define (bc-indexed x)
    (cond [(vector? x) (vector->list x)] [(jarray? x) ($->list x)] [(list? x) x] [else #f]))
  (define (bc-get ds k) (if (jdict? ds) ($get ds ($kw k)) jnil))
  (define (bc-signed w) (if (fx>= w #x80000000) (fx- w #x100000000) w))
  (define (bc-op w) (fxand w #x7f))
  (define (bc-a w) (fxand (fxsrl w 8) #xff))
  (define (bc-b w) (fxand (fxsrl w 16) #xff))
  (define (bc-c w) (fxsrl w 24))
  (define (bc-d w) (fxsrl w 8))
  (define (bc-e w) (fxsrl w 16))
  (define (bc-ds w) (fxsra (bc-signed w) 8))
  (define (bc-es w) (fxsra (bc-signed w) 16))
  (define (bc-cs w) (fxsra (bc-signed w) 24))

  ;; -- assembler (asm.c janet_asm1) --
  (define-record-type bcasm
    (fields parent def (mutable errindex) (mutable count) name labels slots envs defs)
    (sealed #t))
  (define (bc-asm-error a msg)
    (if (fx< (bcasm-errindex a) 0)
        (jfail "~a" msg)
        (jfail "~a, instruction ~a" msg (bcasm-errindex a))))
  (define (bc-addenv a envname)
    (cond [(jequal? (bcasm-name a) envname) -1]
          [(tref (bcasm-envs a) envname #f) => values]
          [(not (bcasm-parent a)) -2]
          [else
           (let ([res (bc-addenv (bcasm-parent a) envname)])
             (if (< res -1)
                 res
                 (let* ([def (bcasm-def a)] [envs (bcdef-environments def)] [idx (vector-length envs)])
                   (tset! (bcasm-envs a) envname idx)
                   (bcdef-environments-set! def (list->vector (append (vector->list envs) (list res))))
                   idx)))]))
  (define (bc-doarg1 a argtype x)
    (define (bad) (jfail "error parsing instruction argument ~a" ($describe x)))
    (let ([ret
           (cond
             [(number? x) (if (bc-int? x) (exact x) (bad))]
             [($tuple? x)
              (if (eq? argtype 'type)
                  (fold-left (lambda (acc t) (fxior acc (bc-doarg1 a 'simpletype t))) 0 (bc-indexed x))
                  (bad))]
             [(jkw? x)
              (cond [(eq? argtype 'label)
                     (let ([r (tref (bcasm-labels a) x #f)])
                       (if r (- r (bcasm-count a)) (bad)))]
                    [(memq argtype '(type simpletype))
                     (let ([p (assoc (jkw-name x) bc-type-aliases)])
                       (if p (cdr p) (jfail "unknown type ~a" ($describe x))))]
                    [else (bad)])]
             [(symbol? x)
              (let ([tbl (case argtype
                           [(slot) (bcasm-slots a)] [(env) (bcasm-envs a)]
                           [(label) (bcasm-labels a)] [(funcdef) (bcasm-defs a)] [else #f])])
                (unless tbl (bad))
                (let ([r (tref tbl x #f)])
                  (unless r (jfail "unknown name ~a" ($describe x)))
                  (if (and (eq? argtype 'env) (eqv? r -1))
                      (let ([e (bc-addenv a x)])
                        (when (< e -1) (jfail "unknown environment ~a" ($describe x)))
                        e)
                      r)))]
             [else (bad)])])
      (when (and (eq? argtype 'slot) (>= ret (bcdef-slotcount (bcasm-def a))))
        (bcdef-slotcount-set! (bcasm-def a) (+ ret 1)))
      ret))
  (define (bc-doarg a argtype nth nbytes signed? x)
    (let* ([arg (bc-doarg1 a argtype x)]
           [mx (- (expt 2 (- (* nbytes 8) (if signed? 1 0))) 1)]
           [mn (if signed? (- (- mx) 1) 0)]
           [s (if (> nbytes 1) "s" "")])
      (when (< arg mn) (jfail "instruction argument ~a is too small, must be ~a byte~a" ($describe x) nbytes s))
      (when (> arg mx) (jfail "instruction argument ~a is too large, must be ~a byte~a" ($describe x) nbytes s))
      (bitwise-and (bitwise-arithmetic-shift-left (bitwise-and arg #xffffffff) (* 8 nth)) #xffffffff)))
  (define (bc-read-instruction a op args)
    (let ([n (length args)] [type (vector-ref bc-op-types op)])
      (define (need k msg) (unless (= n (+ k 1)) (bc-asm-error a msg)))
      (define (arg i) (list-ref args i))
      (fxior op
        (case type
          [(0) (need 0 "expected 0 arguments: (op)") 0]
          [(S) (need 1 "expected 1 argument: (op, slot)") (bc-doarg a 'slot 1 2 #f (arg 1))]
          [(L) (need 1 "expected 1 argument: (op, label)") (bc-doarg a 'label 1 3 #t (arg 1))]
          [(SS) (need 2 "expected 2 arguments: (op, slot, slot)")
                (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'slot 2 2 #f (arg 2)))]
          [(SL) (need 2 "expected 2 arguments: (op, slot, label)")
                (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'label 2 2 #t (arg 2)))]
          [(ST) (need 2 "expected 2 arguments: (op, slot, type)")
                (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'type 2 2 #f (arg 2)))]
          [(SI SU) (need 2 "expected 2 arguments: (op, slot, integer)")
                   (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'integer 2 2 (eq? type 'SI) (arg 2)))]
          [(SD) (need 2 "expected 2 arguments: (op, slot, funcdef)")
                (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'funcdef 2 2 #f (arg 2)))]
          [(SSS) (need 3 "expected 3 arguments: (op, slot, slot, slot)")
                 (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'slot 2 1 #f (arg 2)) (bc-doarg a 'slot 3 1 #f (arg 3)))]
          [(SSI SSU) (need 3 "expected 3 arguments: (op, slot, slot, integer)")
                     (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'slot 2 1 #f (arg 2))
                            (bc-doarg a 'integer 3 1 (eq? type 'SSI) (arg 3)))]
          [(SES) (need 3 "expected 3 arguments: (op, slot, environment, envslot)")
                 (let* ([s (bc-doarg a 'slot 1 1 #f (arg 1))]
                        [env (bc-doarg a 'env 0 1 #f (arg 2))]
                        [b (let loop ([b a] [k (+ env 1)])
                             (if (= k 0) b
                                 (let ([p (bcasm-parent b)])
                                   (unless p (bc-asm-error a "invalid environment index"))
                                   (loop p (- k 1)))))])
                   (fxior s (fxsll env 16) (bc-doarg b 'slot 3 1 #f (arg 3))))]
          [(SC) (need 2 "expected 2 arguments: (op, slot, constant)")
                (fxior (bc-doarg a 'slot 1 1 #f (arg 1)) (bc-doarg a 'constant 2 2 #f (arg 2)))]))))
  (define (bc-asm1 parent s flags)
    (let* ([def (make-bcdef jnil jnil 0 0 0 #f #f #f 0 '#() '#() '#() '#() #f #f #f #f '())]
           [a (make-bcasm parent def 0 0 (bc-get s "name") (new-table)
                          (new-table) (new-table)
                          (new-table))])
      (define (assert! c msg) (unless c (bc-asm-error a msg)))
      (define (int-or k d) (let ([x (bc-get s k)]) (if (bc-int? x) (exact x) d)))
      (assert! (jdict? s) "expected struct or table for assembly source")
      (unless (eq? (bcasm-name a) jnil) (bcdef-name-set! def (to-string (bcasm-name a))))
      (bcdef-arity-set! def (int-or "arity" 0))
      (assert! (>= (bcdef-arity def) 0) "arity must be non-negative")
      (bcdef-max-arity-set! def (int-or "max-arity" (bcdef-arity def)))
      (assert! (>= (bcdef-max-arity def) (bcdef-arity def)) "max-arity must be greater than or equal to arity")
      (bcdef-min-arity-set! def (int-or "min-arity" (bcdef-arity def)))
      (assert! (<= (bcdef-min-arity def) (bcdef-arity def)) "min-arity must be less than or equal to arity")
      (bcdef-vararg-set! def (jtruthy (bc-get s "vararg")))
      (bcdef-slotcount-set! def (+ (if (bcdef-vararg def) 1 0) (bcdef-arity def)))
      (bcdef-structarg-set! def (jtruthy (bc-get s "structarg")))
      (let ([x (bc-get s "namedargs")]) (when (bc-int? x) (bcdef-namedargs-set! def (exact x))))
      (let ([x (bc-get s "source")]) (when (string? x) (bcdef-source-set! def x)))
      (let ([xs (bc-indexed (bc-get s "slots"))])
        (when xs
          (let loop ([xs xs] [i 0])
            (unless (null? xs)
              (let ([v (car xs)])
                (cond [($tuple? v)
                       (for-each (lambda (t)
                                   (unless (symbol? t) (bc-asm-error a "slot names must be symbols"))
                                   (tset! (bcasm-slots a) t i))
                                 (bc-indexed v))]
                      [(symbol? v) (tset! (bcasm-slots a) v i)]
                      [else (bc-asm-error a "slot names must be symbols or tuple of symbols")]))
              (loop (cdr xs) (+ i 1))))))
      (let ([xs (bc-indexed (bc-get s "constants"))])
        (when xs (bcdef-constants-set! def (list->vector xs))))
      (let ([xs (bc-indexed (let ([c (bc-get s "closures")]) (if (eq? c jnil) (bc-get s "defs") c)))])
        (when xs
          (for-each (lambda (src)
                      (let ([sub (bc-asm1 a src flags)] [subname (bc-get src "name")])
                        (unless (eq? subname jnil)
                          (tset! (bcasm-defs a) subname (vector-length (bcdef-defs def))))
                        (bcdef-defs-set! def (list->vector (append (vector->list (bcdef-defs def)) (list sub))))))
                    xs)))
      (let ([xs (bc-indexed (bc-get s "bytecode"))])
        (unless xs (bc-asm-error a "bytecode expected"))
        (let loop ([xs xs] [i 0] [n 0])
          (unless (null? xs)
            (let ([x (car xs)])
              (cond [(jkw? x) (tset! (bcasm-labels a) x n) (loop (cdr xs) (+ i 1) n)]
                    [($tuple? x) (loop (cdr xs) (+ i 1) (+ n 1))]
                    [else (bcasm-errindex-set! a i) (bc-asm-error a "expected assembly instruction")]))))
        (let loop ([xs xs] [i 0] [acc '()])
          (if (null? xs)
              (bcdef-bytecode-set! def (list->vector (reverse acc)))
              (let ([x (car xs)])
                (if (jkw? x)
                    (loop (cdr xs) (+ i 1) acc)
                    (let ([t (bc-indexed x)])
                      (bcasm-errindex-set! a i)
                      (let ([w (if (null? t)
                                   0
                                   (begin
                                     (assert! (symbol? (car t)) "expected symbol in assembly instruction")
                                     (let ([op (hashtable-ref bc-op-table (symbol->string (car t)) #f)])
                                       (unless op (jfail "unknown instruction ~a" ($describe (car t))))
                                       (bc-read-instruction a op t))))])
                        (bcasm-count-set! a (+ (bcasm-count a) 1))
                        (loop (cdr xs) (+ i 1) (cons w acc)))))))))
      (bcasm-errindex-set! a -1)
      (let ([xs (bc-indexed (bc-get s "sourcemap"))])
        (when xs
          (assert! (= (length xs) (vector-length (bcdef-bytecode def))) "sourcemap must have the same length as the bytecode")
          (bcdef-sourcemap-set! def
            (list->vector
              (map (lambda (e)
                     (unless ($tuple? e) (bc-asm-error a "expected tuple"))
                     (let ([t (bc-indexed e)])
                       (when (< (length t) 2) (bc-asm-error a "sourcemap entry must have 2 elements"))
                       (unless (bc-int? (car t)) (bc-asm-error a "expected integer"))
                       (unless (bc-int? (cadr t)) (bc-asm-error a "expected integer"))
                       (cons (exact (car t)) (exact (cadr t)))))
                   xs)))))
      (let ([xs (bc-indexed (bc-get s "symbolmap"))])
        (when xs
          (bcdef-symbolmap-set! def
            (list->vector
              (map (lambda (e)
                     (unless ($tuple? e) (bc-asm-error a "expected tuple"))
                     (let ([t (bc-indexed e)])
                       (when (< (length t) 4) (bc-asm-error a "symbolmap entry must have 4 elements"))
                       (let ([birth (cond [(eq? (car t) ($kw "upvalue")) 'upvalue]
                                          [(bc-int? (car t)) (exact (car t))]
                                          [else (bc-asm-error a "expected integer")])])
                         (unless (bc-int? (list-ref t 1)) (bc-asm-error a "expected integer"))
                         (unless (bc-int? (list-ref t 2)) (bc-asm-error a "expected integer"))
                         (unless (symbol? (list-ref t 3)) (bc-asm-error a "expected symbol"))
                         (vector birth (exact (list-ref t 1)) (exact (list-ref t 2)) (list-ref t 3)))))
                   xs)))
          (when (null? xs) (bcdef-symbolmap-set! def #f))))
      (let ([xs (bc-indexed (bc-get s "environments"))])
        (when xs
          (for-each (lambda (e) (unless (bc-int? e) (bc-asm-error a "expected integer"))) xs)
          (bcdef-environments-set! def (list->vector (map exact xs)))))
      (let ([st (bc-verify def)])
        (unless (= st 0) (jfail "invalid assembly (~a)" st)))
      (when flags
        (bc-optimize! def)
        (let ([st (bc-verify def)])
          (unless (= st 0) (jfail "invalid assembly after optimization (~a)" st))))
      def))

  ;; bytecode.c janet_verify: 0 when the funcdef is safe to run, else an error code.
  (define (bc-verify def)
    (let* ([sc (bcdef-slotcount def)] [code (bcdef-bytecode def)] [n (vector-length code)]
           [envs (bcdef-environments def)] [na (bcdef-namedargs def)]
           [vargs (if (or (bcdef-vararg def) (bcdef-structarg def) na) 1 0)])
      (call/cc
        (lambda (k)
          (when (> (vector-length envs) 256) (k 15))
          (when (= n 0) (k 1))
          (when (and na (or (< na 0) (> na (vector-length (bcdef-constants def))))) (k 17))
          (vector-for-each (lambda (e) (when (< e -1) (k 16))) envs)
          (when (> (+ (bcdef-arity def) vargs) sc) (k 2))
          (do ([i 0 (+ i 1)]) ((= i n))
            (let* ([w (vector-ref code i)] [op (bc-op w)])
              (when (>= op bc-op-count) (k 3))
              (let ([slot (lambda (s) (when (>= s sc) (k 4)))]
                    [jump (lambda (d) (let ([t (+ i d)]) (when (or (< t 0) (>= t n)) (k 5))))])
                (case (vector-ref bc-op-types op)
                  [(0) (void)]
                  [(S) (slot (bc-d w))]
                  [(SI SU ST) (slot (bc-a w))]
                  [(L) (jump (bc-ds w))]
                  [(SS) (slot (bc-a w)) (slot (bc-e w))]
                  [(SSI SSU) (slot (bc-a w)) (slot (bc-b w))]
                  [(SL) (slot (bc-a w)) (jump (bc-es w))]
                  [(SSS) (slot (bc-a w)) (slot (bc-b w)) (slot (bc-c w))]
                  [(SD) (slot (bc-a w)) (when (>= (bc-e w) (vector-length (bcdef-defs def))) (k 6))]
                  [(SC) (slot (bc-a w)) (when (>= (bc-e w) (vector-length (bcdef-constants def))) (k 7))]
                  [(SES) (slot (bc-a w)) (when (>= (bc-b w) (vector-length envs)) (k 8))]))))
          (unless (memv (fxand (vector-ref code (- n 1)) #xff) '(3 4 28 1 54)) (k 9))
          (let ([sm (bcdef-symbolmap def)])
            (when sm
              (vector-for-each
                (lambda (e)
                  (if (eq? (vector-ref e 0) 'upvalue)
                      (when (>= (vector-ref e 1) (vector-length envs)) (k 10))
                      (begin
                        (when (>= (vector-ref e 2) sc) (k 11))
                        (when (>= (vector-ref e 0) n) (k 12))
                        (when (> (vector-ref e 1) n) (k 13)))))
                sm)))
          0))))

  ;; -- optimizer for (asm src :o) --
  ;; A smaller pass set than bytecode.c's janet_bytecode_optimize, with the same aim: per
  ;; basic block, integer constants are propagated through movn and folded through
  ;; add/sub/mul (and their immediate forms) into ldi; loads whose result is never read are
  ;; removed; then the non-argument slots are renumbered densely. Functions that create
  ;; closures keep their slots as they are (a closure captures the whole frame).
  (define (bc-word op . args) (fold-left fxior op args))
  (define (bc-writes w)            ; the slot an instruction writes, or #f
    (let ([op (bc-op w)])
      (case (vector-ref bc-op-types op)
        [(S) (and (memv op '(40 41 42 46 64 65 66 67 68 69 70)) (bc-d w))]
        [(SI SC SD SSI) (bc-a w)]
        [(SES) (and (= op 45) (bc-a w))]
        [(SSU) (and (not (= op 62)) (bc-a w))]
        [(SS) (and (memv op '(27 19 63 53)) (bc-a w))]
        [(SSS) (and (not (memv op '(60 51))) (bc-a w))]
        [else #f])))
  (define (bc-slot-operands w)     ; every slot operand of an instruction
    (case (vector-ref bc-op-types (bc-op w))
      [(S) (list (bc-d w))]
      [(SI SU ST SC SD SL SES) (list (bc-a w))]
      [(SS) (list (bc-a w) (bc-e w))]
      [(SSI SSU) (list (bc-a w) (bc-b w))]
      [(SSS) (list (bc-a w) (bc-b w) (bc-c w))]
      [else '()]))
  (define (bc-reads w)
    (let ([d (bc-writes w)] [ops (bc-slot-operands w)])
      (if d
          (case (vector-ref bc-op-types (bc-op w))
            [(S SI SC SD SES) '()]
            [(SS) (list (bc-e w))]
            [(SSI SSU) (list (bc-b w))]
            [(SSS) (list (bc-b w) (bc-c w))]
            [else ops])
          ops)))
  (define (bc-rename-slots w f)
    (let ([op (bc-op w)] [hi (fxand w #x80)])
      (fxior hi
        (case (vector-ref bc-op-types op)
          [(S) (bc-word op (fxsll (f (bc-d w)) 8))]
          [(SI SU ST SC SD SL SES) (bc-word op (fxsll (f (bc-a w)) 8) (fxsll (bc-e w) 16))]
          [(SS) (bc-word op (fxsll (f (bc-a w)) 8) (fxsll (f (bc-e w)) 16))]
          [(SSI SSU) (bc-word op (fxsll (f (bc-a w)) 8) (fxsll (f (bc-b w)) 16) (fxsll (bc-c w) 24))]
          [(SSS) (bc-word op (fxsll (f (bc-a w)) 8) (fxsll (f (bc-b w)) 16) (fxsll (f (bc-c w)) 24))]
          [else (fxand w (fxnot #x80))]))))
  (define (bc-jump-offset w)
    (case (vector-ref bc-op-types (bc-op w)) [(L) (bc-ds w)] [(SL) (bc-es w)] [else #f]))
  (define (bc-ldi a v) (bc-word 43 (fxsll a 8) (fxsll (fxand v #xffff) 16)))
  (define (bc-optimize! def)
    (let loop ()
      (let ([before (vector-length (bcdef-bytecode def))])
        (bc-fold-constants! def)
        (bc-remove-dead! def)
        (when (< (vector-length (bcdef-bytecode def)) before) (loop))))
    (bc-compact-slots! def))
  (define (bc-leaders code)
    (let* ([n (vector-length code)] [v (make-vector (+ n 1) #f)])
      (vector-set! v 0 #t)
      (do ([i 0 (+ i 1)]) ((= i n) v)
        (let* ([w (vector-ref code i)] [off (bc-jump-offset w)])
          (when off (vector-set! v (+ i off) #t))
          (when (or off (memv (bc-op w) '(1 3 4 54))) (vector-set! v (+ i 1) #t))))))
  (define (bc-fold-constants! def)
    (let* ([code (vector-copy (bcdef-bytecode def))] [n (vector-length code)] [lead (bc-leaders code)]
           [known (make-eqv-hashtable)])
      (define (fits? r) (and (integer? r) (exact? r) (<= -32768 r 32767)))
      (define (kn s) (hashtable-ref known s #f))
      (do ([i 0 (+ i 1)]) ((= i n))
        (when (vector-ref lead i) (hashtable-clear! known))
        (let* ([w (vector-ref code i)] [op (bc-op w)] [a (bc-a w)]
               [fold (lambda (r)
                       (if (and r (fits? r))
                           (begin (vector-set! code i (bc-ldi a r)) (hashtable-set! known a r))
                           (hashtable-delete! known a)))])
          (cond [(= op 43) (hashtable-set! known a (bc-es w))]
                [(= op 27) (fold (kn (bc-e w)))]
                [(memv op '(6 8 10))
                 (let ([x (kn (bc-b w))] [y (kn (bc-c w))])
                   (fold (and x y (case op [(6) (+ x y)] [(8) (- x y)] [else (* x y)]))))]
                [(memv op '(5 7 9))
                 (let ([x (kn (bc-b w))] [y (bc-cs w)])
                   (fold (and x (case op [(5) (+ x y)] [(7) (- x y)] [else (* x y)]))))]
                [(= op 26) (hashtable-delete! known (bc-e w))]
                [(bc-writes w) => (lambda (d) (hashtable-delete! known d))])))
      (bcdef-bytecode-set! def code)))
  (define (bc-has-closure? def)
    (exists (lambda (w) (= (bc-op w) 48)) (vector->list (bcdef-bytecode def))))
  (define (bc-remove-dead! def)
    (unless (bc-has-closure? def)
      (let* ([code (bcdef-bytecode def)] [n (vector-length code)]
             [live-in (make-vector (+ n 1) '())])
        ;; Backward liveness to a fixpoint over the control flow graph.
        (define (succs i)
          (let* ([w (vector-ref code i)] [op (bc-op w)] [off (bc-jump-offset w)])
            (cond [(memv op '(1 3 4 54)) '()]
                  [(= op 28) (list (+ i off))]
                  [off (list (+ i 1) (+ i off))]
                  [else (list (+ i 1))])))
        (define (union a b) (fold-left (lambda (acc x) (if (memv x acc) acc (cons x acc))) a b))
        (let fix ()
          (let ([changed #f])
            (do ([i (- n 1) (- i 1)]) ((< i 0))
              (let* ([w (vector-ref code i)]
                     [out (fold-left (lambda (acc s) (union acc (vector-ref live-in s))) '() (succs i))]
                     [d (bc-writes w)]
                     [in (union (bc-reads w) (if d (remv d out) out))])
                (unless (= (length in) (length (vector-ref live-in i)))
                  (vector-set! live-in i in) (set! changed #t))))
            (when changed (fix))))
        (let ([keep (make-vector n #t)])
          (do ([i 0 (+ i 1)]) ((= i n))
            (let* ([w (vector-ref code i)] [d (bc-writes w)])
              (when (and d (memv (bc-op w) '(27 40 41 42 43 44 46))
                         (not (exists (lambda (s) (memv d (vector-ref live-in s))) (succs i))))
                (vector-set! keep i #f))))
          (bc-drop-instructions! def keep)))))
  (define (bc-drop-instructions! def keep)
    (let* ([code (bcdef-bytecode def)] [n (vector-length code)] [newidx (make-vector (+ n 1) 0)])
      ;; A removed instruction's position maps to the next kept one.
      (let loop ([i 0] [k 0])
        (when (<= i n)
          (vector-set! newidx i k)
          (loop (+ i 1) (if (and (< i n) (vector-ref keep i)) (+ k 1) k))))
      (let ([out '()])
        (do ([i 0 (+ i 1)]) ((= i n))
          (when (vector-ref keep i)
            (let* ([w (vector-ref code i)] [off (bc-jump-offset w)] [ni (vector-ref newidx i)])
              (set! out
                (cons (if off
                          (let ([d (- (vector-ref newidx (+ i off)) ni)])
                            (if (eq? (vector-ref bc-op-types (bc-op w)) 'L)
                                (fxior (fxand w #xff) (fxand (fxsll (fxand d #xffffff) 8) #xffffffff))
                                (fxior (fxand w #xffff) (fxsll (fxand d #xffff) 16))))
                          w)
                      out)))))
        (bcdef-bytecode-set! def (list->vector (reverse out))))
      (let ([sm (bcdef-sourcemap def)])
        (when sm
          (bcdef-sourcemap-set! def
            (list->vector (let loop ([i 0]) (cond [(= i n) '()] [(vector-ref keep i) (cons (vector-ref sm i) (loop (+ i 1)))] [else (loop (+ i 1))]))))))
      (let ([sym (bcdef-symbolmap def)])
        (when sym
          (bcdef-symbolmap-set! def
            (vector-map (lambda (e)
                          (if (eq? (vector-ref e 0) 'upvalue) e
                              (vector (vector-ref newidx (min n (vector-ref e 0)))
                                      (vector-ref newidx (min n (max 0 (vector-ref e 1))))
                                      (vector-ref e 2) (vector-ref e 3))))
                        sym))))))
  (define (bc-compact-slots! def)
    (unless (bc-has-closure? def)
      (let* ([pinned (+ (bcdef-arity def) (if (or (bcdef-vararg def) (bcdef-structarg def) (bcdef-namedargs def)) 1 0))]
             [map (make-eqv-hashtable)] [next pinned])
        (vector-for-each
          (lambda (w)
            (for-each (lambda (s)
                        (unless (or (< s pinned) (hashtable-ref map s #f))
                          (hashtable-set! map s next) (set! next (+ next 1))))
                      (bc-slot-operands w)))
          (bcdef-bytecode def))
        ;; Upvalue references from nested functions name slots of this frame; with no
        ;; closures created here there are none to keep.
        (let ([f (lambda (s) (if (< s pinned) s (hashtable-ref map s s)))])
          (bcdef-bytecode-set! def (vector-map (lambda (w) (bc-rename-slots w f)) (bcdef-bytecode def)))
          (let ([sym (bcdef-symbolmap def)])
            (when sym
              (bcdef-symbolmap-set! def
                (vector-map (lambda (e) (if (eq? (vector-ref e 0) 'upvalue) e
                                            (vector (vector-ref e 0) (vector-ref e 1) (f (vector-ref e 2)) (vector-ref e 3))))
                            sym))))
          (bcdef-slotcount-set! def (max pinned next))))))

  ;; -- interpreter (vm.c run_vm) --
  ;; A frame is a vector of slotcount values; a closure environment is the frame vector of
  ;; the function that created it, shared by reference as Janet's on-stack environments are.
  (define bc-functions (make-weak-eq-hashtable))
  (define bc-functions-lock (make-mutex))
  ;; A local var of a program with the interpreted-fiber switch lives in a jcell, which
  ;; closures' funcenvs hold in its slot (see interp-closure): the interpreter reads and writes
  ;; through it, and marshal writes its value.
  (define-record-type (jcellrec jcell jcell?) (fields (mutable v jcell-v jcell-v-set!)) (nongenerative janetc-jcell) (sealed #t))
  (define (jcell-ref c) (jcell-v c))
  (define (jcell-set! c x) (jcell-v-set! c x))
  (define (bc-function-info f)
    (and (procedure? f) (fx> (hashtable-size bc-functions) 0) (with-mutex bc-functions-lock (hashtable-ref bc-functions f #f))))
  (define (bc-make-function def envs)
    (letrec ([f (lambda args (bc-enter def envs f args))])
      (with-mutex bc-functions-lock (hashtable-set! bc-functions f (cons def envs)))
      f))
  ;; A function whose funcdef and environments are filled in later (unmarshal makes the
  ;; function before reading its funcdef, which may refer back to it): (values f cell).
  (define (bc-make-function/pending)
    (let ([cell (cons #f '#())])
      (letrec ([f (lambda args (bc-enter (car cell) (cdr cell) f args))])
        (with-mutex bc-functions-lock (hashtable-set! bc-functions f cell))
        (values f cell))))
  (define (bc-enter def envs self args)
    (let* ([n (length args)] [arity (bcdef-arity def)] [sc (bcdef-slotcount def)]
           [slots (make-vector sc jnil)])
      (when (or (< n (bcdef-min-arity def)) (> n (bcdef-max-arity def)))
        (jfail "~a called with ~a argument~a, expected ~a" ($describe self) n (if (= n 1) "" "s") arity))
      (unless (eq? (unbox jtrace-on) 0)
        (jtrace-call self (let ([name (bcdef-name def)]) (if (eq? name jnil) ($string/format "%p" self) name)) args))
      (let loop ([xs args] [i 0])
        (when (and (pair? xs) (< i sc))
          (vector-set! slots i (car xs))
          (loop (cdr xs) (+ i 1))))
      (when (bcdef-vararg def)
        (let ([rest (if (> n arity) (list-tail args arity) '())])
          (vector-set! slots arity
            (if (bcdef-structarg def)
                ;; fiber.c make_struct_n: an odd trailing key is dropped.
                (apply $struct (if (odd? (length rest)) (list-head rest (- (length rest) 1)) rest))
                (list->vector rest)))))
      (bc-run def envs self slots)))
  (define (bc-type-names mask)
    (let loop ([ps '("number" "nil" "boolean" "fiber" "string" "symbol" "keyword" "array" "tuple" "table"
                     "struct" "buffer" "function" "cfunction" "abstract" "pointer")] [i 0] [acc '()])
      ;; pp.c pushtypes: "a, b or c".
      (cond [(null? ps)
             (let join ([ns (reverse acc)])
               (cond [(null? ns) ""]
                     [(null? (cdr ns)) (car ns)]
                     [(null? (cddr ns)) (string-append (car ns) " or " (cadr ns))]
                     [else (string-append (car ns) ", " (join (cdr ns)))]))]
            [(logbit? i mask) (loop (cdr ps) (+ i 1) (cons (car ps) acc))]
            [else (loop (cdr ps) (+ i 1) acc)])))
  (define (bc-even-pairs who args)
    (when (odd? (length args))
      (jfail "expected even number of arguments to ~a constructor, got ~a" who (length args)))
    args)
  ;; Interpreter frames per fiber, for marshalling suspended fibers (marsh.c LB_FIBER): each
  ;; activation of bc-run pushes #(def envs self slots pc entrance? ...) on its fiber's list and restores the
  ;; list when it returns or tail-calls. The pc field is set only while the frame waits: in a
  ;; call (op 53) to another bytecode function, or in a signal (op 56), when bc-suspended
  ;; also maps the fiber to the frame. Only bytecode functions touch these. The next three are for
  ;; stack traces and debug/stack: the pc the VM would have stored in the frame (vm_commit: at
  ;; the instructions that can fail or call), the pc of a resume while its child runs, which is
  ;; stored once the child's signal passes on, and whether the frame was made by a tail call. The
  ;; last is whether a closure has its slots.
  (define bc-stacks (make-weak-eq-hashtable))
  (define bc-suspended (make-weak-eq-hashtable))
  ;; Fibers made by unmarshal, whose function resumes their frames (the base of their stack).
  (define bc-resumers (make-weak-eq-hashtable))
  (define bc-tail-entries (make-weak-eq-hashtable))   ; fiber -> bytecode function its entrance tail-calls
  ;; Fibers made by unmarshal and not yet resumed -> (flags . frames), so marshalling them
  ;; again writes the same LB_FIBER record.
  (define bc-unresumed (make-weak-eq-hashtable))
  (define (bc-stack-key) (or current-fiber 'root))
  (define (bc-stack-ref k) (with-mutex bc-functions-lock (hashtable-ref bc-stacks k '())))
  (define (bc-stack-set! k l) (with-mutex bc-functions-lock (hashtable-set! bc-stacks k l)))
  ;; An activation of a bytecode function, in the frame of its bc-run-at, where stack traces
  ;; find it (tf-items): fr is its frame above, f and args the function a tail call names.
  (define-record-type bcact (fields fr (mutable f) (mutable args)) (sealed #t))
  ;; The activations of a fiber that has not run yet, or not since unmarshal made it, or #f.
  (define (unresumed-frames fb)
    (let* ([e (with-mutex bc-functions-lock (hashtable-ref bc-unresumed fb #f))]
           [info (and (not e) (jfiber? fb) (eq? (jfiber-status fb) 'new) (bc-function-info (jfiber-fn fb)))])
      (cond [e (map (lambda (fr) (make-bcact fr #f #f)) (cdr e))]
            [info (list (make-bcact (new-frame (car info) (cdr info) (jfiber-fn fb)) #f #f))]
            [else #f])))
  ;; The frame fiber/new makes for f.
  (define (new-frame def envs f)
    (let ([slots (make-vector (bcdef-slotcount def) jnil)])
      (when (and (bcdef-vararg def) (fx< (bcdef-arity def) (vector-length slots)))
        (vector-set! slots (bcdef-arity def) (if (bcdef-structarg def) ($struct) '#())))
      (vector def envs f slots 0 #t 0 #f #f #f)))
  (define (bcact-at a waiting?)
    (let ([fr (bcact-fr a)]) (or (and (not waiting?) (vector-ref fr 7)) (vector-ref fr 6))))
  (define (bc-frame-line a pc)
    (let* ([fr (bcact-fr a)] [def (vector-ref fr 0)] [name (bcdef-name def)] [src (bcdef-source def)]
           [at (let ([m (bcdef-sourcemap def)]) (and m (vector-ref m pc)))] [tail? (vector-ref fr 8)]
           [name (if (eq? name jnil) #f name)] [src (if (string? src) src 'bytecode)])
      (if at
          (vector #f name #f (car at) (cdr at) src tail?)
          (vector #f name #f 0 0 src tail? pc))))
  ;; debug.c doframe.
  (define (bc-frame-table a pc)
    (let* ([fr (bcact-fr a)] [def (vector-ref fr 0)] [envs (vector-ref fr 1)] [slots (vector-ref fr 3)] [t (sized-table 3)])
      (define (put! k v) ($put t ($kw k) v))
      (define (value v i) (if (fx< i (vector-length v)) (let ([x (vector-ref v i)]) (if (jcell? x) (jcell-v x) x)) jnil))
      (put! "function" (vector-ref fr 2))
      (unless (eq? (bcdef-name def) jnil) (put! "name" (bcdef-name def)))
      (when (vector-ref fr 8) (put! "tail" #t))
      (put! "pc" pc)
      (let ([m (bcdef-sourcemap def)])
        (when m
          (put! "source-line" (car (vector-ref m pc)))
          (put! "source-column" (cdr (vector-ref m pc)))))
      (when (string? (bcdef-source def)) (put! "source" (bcdef-source def)))
      (put! "slots" (list->jarray (map (lambda (i) (value slots i)) (iota (bcdef-slotcount def)))))
      (when (bcdef-symbolmap def)
        (let ([locals (new-table)])
          (vector-for-each
            (lambda (e)
              (let ([birth (vector-ref e 0)] [death (vector-ref e 1)] [i (vector-ref e 2)])
                ($put locals (vector-ref e 3)
                  (cond [(eq? birth 'upvalue) (if (fx< death (vector-length envs)) (value (vector-ref envs death) i) jnil)]
                        [(and (fx<= birth pc) (fx< pc death)) (value slots i)]
                        [else jnil]))))
            (list->vector (reverse (vector->list (bcdef-symbolmap def)))))
          (put! "locals" locals)))
      t))
  ;; fiber.c janet_env_detach: of a frame that ended, closures keep the slots they name.
  (define (detach-env! def slots)
    (let ([bits (bcdef-closure-bitset def)])
      (when bits
        (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length slots)))
          (unless (logbit? (fxand i 31) (vector-ref bits (fxsrl i 5))) (vector-set! slots i jnil))))))
  (define (bc-run def envs self slots) (bc-run-at def envs self slots 0 #f))
  ;; With before, the frame waits at pc0 for that procedure, which gives the pc to go on from.
  (define (bc-run-at def envs self slots pc0 before)
    (let* ([key (bc-stack-key)] [saved (bc-stack-ref key)]
           ;; The frame is its fiber's entrance (the bottom of its stack) when the fiber's
           ;; function is this one, or a tail call from the entrance, or an unmarshalled fiber's.
           [entrance? (and (null? saved) current-fiber
                           (or (eq? self (jfiber-fn current-fiber))
                               (with-mutex bc-functions-lock
                                 (let ([t (hashtable-ref bc-tail-entries key #f)])
                                   (hashtable-delete! bc-tail-entries key)
                                   (or (eq? t self) (hashtable-ref bc-resumers key #f))))))]
           [fr (vector def envs self slots #f entrance? pc0 #f (and (or (eq? jtf-ta self) (eq? jtf-tb self)) #t) #f)]
           [act (make-bcact fr #f #f)] [ta? (eq? jtf-ta self)])
      (set! jtf-ta #f)
      (set! jtf-tb #f)
      (bc-stack-set! key (cons fr saved))
      (let ([r (bc-run1 def envs self slots
                        (if before
                            (begin (vector-set! fr 4 pc0) (let ([pc (before)]) (vector-set! fr 4 #f) pc))
                            pc0)
                        fr key saved act)])
        (when (vector-ref fr 9) (detach-env! def slots))
        (if (eq? r act)
            ;; As %tf-fn (lower.sls): what a function entered by a tail call calls so runs below one
            ;; marker frame, which tells that the frame it was called from is gone.
            (let ([f (bcact-f act)])
              (cond [ta? (set! jtf-tb f)
                         (let ([r (apply (unbox marked) tail-mark f (bcact-args act))]) (set! jtf-tb #f) r)]
                    [(vector-ref fr 8) (set! jtf-tb f) (apply f (bcact-args act))]
                    [else (set! jtf-ta f) (apply f (bcact-args act))]))
            r))))
  ;; Whether the VM stores the pc in the frame at the instruction w (vm_commit in vm.c).
  (define (bc-commits? op w slots)
    (define (num? i) (number? (vector-ref slots i)))
    (define (inside? ds k)   ; vm_seq_index
      (let ([n (cond [(vector? ds) (vector-length ds)] [(jarray? ds) ($length ds)] [else 0])])
        (and (bc-int? k) (<= 0 k) (< k n))))
    (case op
      [(5 7 9 11 21 23 25 34 36) (not (num? (bc-b w)))]
      [(6 8 10 12 13 14 15 16 17 18 20 22 24 33 35 71 72) (not (and (num? (bc-b w)) (num? (bc-c w))))]
      [(19) (not (num? (bc-e w)))]
      [(58 59) (not (inside? (vector-ref slots (bc-b w)) (vector-ref slots (bc-c w))))]
      [(61) (not (inside? (vector-ref slots (bc-b w)) (bc-c w)))]
      [(62) (let ([ds (vector-ref slots (bc-a w))]) (not (and (jarray? ds) (inside? ds (bc-c w)))))]
      [(73) (let ([ds (vector-ref slots (bc-b w))] [k (vector-ref slots (bc-c w))])
              (not (and (or (vector? ds) (jarray? ds)) (or (eq? k jnil) (inside? ds k)))))]
      [(1 53 54 56 57 60 63 76) #t]
      [(2) (not (logbit? (bc-type-index (vector-ref slots (bc-a w))) (bc-e w)))]
      [else #f]))
  (define (bc-run1 def envs self slots pc0 fr key saved act)
    ;; vm.c resolve_method: the method a keyword names, stk having the arguments last first.
    (define (callee f stk)
      (if (and (jkw? f) (pair? stk)) ($method-of f (list-ref stk (fx- (length stk) 1))) f))
    (let ([code (bcdef-bytecode def)] [consts (bcdef-constants def)])
      (define-syntax S (syntax-rules () [(_ i) (vector-ref slots i)]))
      (let loop ([pc pc0] [stk '()])
        (let* ([w (vector-ref code pc)] [op (bc-op w)])
          (define-syntax set-a!
            (syntax-rules () [(_ v) (begin (vector-set! slots (bc-a w) v) (loop (fx+ pc 1) stk))]))
          (define-syntax set-d!
            (syntax-rules () [(_ v) (begin (vector-set! slots (bc-d w) v) (loop (fx+ pc 1) stk))]))
          (define-syntax consume!
            (syntax-rules () [(_ f) (begin (vector-set! slots (bc-d w) (apply f (reverse stk))) (loop (fx+ pc 1) '()))]))
          (define (imm-op f name x i) (if (number? x) (f x i) ($arith-imm name x i)))
          (define (num-cmp f x y) (if (and (number? x) (number? y)) (f x y) (f (jcompare x y) 0)))
          ;; A core function has no entry hook of its own.
          (define (hooked f args)
            (unless (eq? (unbox jtrace-on) 0)
              (when (core-function? f) (jtrace-call f (or (core-function-name f) "") args)))
            args)
          ;; A breakpoint: a debug signal before the instruction, which is run on the resume.
          (when (fx>= (fxand w #x80) #x80)
            (vector-set! fr 6 pc)
            (emit-checked sig-debug jnil))
          (when (bc-commits? op w slots) (vector-set! fr 6 pc))
          (case op
            [(0) (loop (fx+ pc 1) stk)]
            [(1) ($error (S (bc-d w)))]
            [(2) (let ([x (S (bc-a w))] [mask (bc-e w)])
                   (unless (logbit? (bc-type-index x) mask)
                     (jfail "expected ~a, got ~a" (bc-type-names mask) ($describe x)))
                   (loop (fx+ pc 1) stk))]
            [(3) (bc-stack-set! key saved) (S (bc-d w))]
            [(4) (bc-stack-set! key saved) jnil]
            [(5) (set-a! (imm-op $+ "+" (S (bc-b w)) (bc-cs w)))]
            [(6) (set-a! ($+ (S (bc-b w)) (S (bc-c w))))]
            [(7) (set-a! (imm-op $- "-" (S (bc-b w)) (bc-cs w)))]
            [(8) (set-a! ($- (S (bc-b w)) (S (bc-c w))))]
            [(9) (set-a! (imm-op $* "*" (S (bc-b w)) (bc-cs w)))]
            [(10) (set-a! ($* (S (bc-b w)) (S (bc-c w))))]
            [(11) (set-a! (imm-op $/ "/" (S (bc-b w)) (bc-cs w)))]
            [(12) (set-a! ($/ (S (bc-b w)) (S (bc-c w))))]
            [(13) (set-a! ($div (S (bc-b w)) (S (bc-c w))))]
            [(14) (set-a! ($mod (S (bc-b w)) (S (bc-c w))))]
            [(15) (set-a! ($% (S (bc-b w)) (S (bc-c w))))]
            [(16) (set-a! ($band (S (bc-b w)) (S (bc-c w))))]
            [(17) (set-a! ($bor (S (bc-b w)) (S (bc-c w))))]
            [(18) (set-a! ($bxor (S (bc-b w)) (S (bc-c w))))]
            [(19) (set-a! ($bnot (S (bc-e w))))]
            [(20) (set-a! ($blshift (S (bc-b w)) (S (bc-c w))))]
            [(21) (set-a! (imm-op $blshift "<<" (S (bc-b w)) (bc-cs w)))]
            [(22) (set-a! ($brshift (S (bc-b w)) (S (bc-c w))))]
            [(23) (set-a! (imm-op $brshift ">>" (S (bc-b w)) (bc-cs w)))]
            [(24) (set-a! ($brushift (S (bc-b w)) (S (bc-c w))))]
            [(25) (set-a! (imm-op $brushift ">>" (S (bc-b w)) (bc-c w)))]
            [(26) (vector-set! slots (bc-e w) (S (bc-a w))) (loop (fx+ pc 1) stk)]
            [(27) (set-a! (S (bc-e w)))]
            [(28) (loop (fx+ pc (bc-ds w)) stk)]
            [(29) (loop (if (jtruthy (S (bc-a w))) (fx+ pc (bc-es w)) (fx+ pc 1)) stk)]
            [(30) (loop (if (jtruthy (S (bc-a w))) (fx+ pc 1) (fx+ pc (bc-es w))) stk)]
            [(31) (loop (if (eq? (S (bc-a w)) jnil) (fx+ pc (bc-es w)) (fx+ pc 1)) stk)]
            [(32) (loop (if (eq? (S (bc-a w)) jnil) (fx+ pc 1) (fx+ pc (bc-es w))) stk)]
            [(33) (set-a! (num-cmp > (S (bc-b w)) (S (bc-c w))))]
            [(34) (set-a! (num-cmp > (S (bc-b w)) (bc-cs w)))]
            [(35) (set-a! (num-cmp < (S (bc-b w)) (S (bc-c w))))]
            [(36) (set-a! (num-cmp < (S (bc-b w)) (bc-cs w)))]
            [(37) (set-a! (jequal? (S (bc-b w)) (S (bc-c w))))]
            [(38) (set-a! (let ([x (S (bc-b w))]) (and (number? x) (= x (bc-cs w)))))]
            [(39) (set-a! (jcompare (S (bc-b w)) (S (bc-c w))))]
            [(40) (set-d! jnil)]
            [(41) (set-d! #t)]
            [(42) (set-d! #f)]
            [(43) (set-a! (bc-es w))]
            [(44) (let ([i (bc-e w)])
                    (unless (< i (vector-length consts)) (jfail "invalid constant"))
                    (set-a! (vector-ref consts i)))]
            [(45 47) (let ([e (bc-b w)] [i (bc-c w)])
                       (unless (< e (vector-length envs)) (jfail "invalid upvalue environment"))
                       (let ([env (vector-ref envs e)])
                         (unless (< i (vector-length env)) (jfail "invalid upvalue index"))
                         (let ([x (vector-ref env i)])
                           (if (= op 45)
                               (set-a! (if (jcell? x) (jcell-v x) x))
                               (begin (if (jcell? x) (jcell-v-set! x (S (bc-a w))) (vector-set! env i (S (bc-a w))))
                                      (loop (fx+ pc 1) stk))))))]
            [(46) (set-d! self)]
            [(48) (let ([i (bc-e w)] [defs (bcdef-defs def)])
                    (unless (< i (vector-length defs)) (jfail "invalid funcdef"))
                    (let* ([fd (vector-ref defs i)] [n (vector-length envs)])
                      (set-a! (bc-make-function fd
                                (vector-map (lambda (inherit)
                                              (if (or (< inherit 0) (>= inherit n)) (begin (vector-set! fr 9 #t) slots) (vector-ref envs inherit)))
                                            (bcdef-environments fd))))))]
            [(49) (loop (fx+ pc 1) (cons (S (bc-d w)) stk))]
            [(50) (loop (fx+ pc 1) (cons* (S (bc-e w)) (S (bc-a w)) stk))]
            [(51) (loop (fx+ pc 1) (cons* (S (bc-c w)) (S (bc-b w)) (S (bc-a w)) stk))]
            [(52) (let* ([x (S (bc-d w))] [xs (bc-indexed x)])
                    (unless (or (vector? x) (jarray? x) (list? x))
                      (jfail "expected array or tuple, got ~a" ($describe x)))
                    (loop (fx+ pc 1) (append (reverse xs) stk)))]
            [(53) (let* ([f (callee (S (bc-e w)) stk)] [_ (when (bc-function-info f) (vector-set! fr 4 pc))]
                         [r (apply $call f (hooked f (reverse stk)))])
                    (vector-set! fr 4 #f)
                    (vector-set! slots (bc-a w) r)
                    (loop (fx+ pc 1) '()))]
            [(54) (let* ([f (callee (S (bc-d w)) stk)] [args (hooked f (reverse stk))])
                    (cond [(and (procedure? f) (not ($cfunction? f)))
                           (bc-stack-set! key saved)
                           (when (and (vector-ref fr 5) (bc-function-info f))
                             (with-mutex bc-functions-lock (hashtable-set! bc-tail-entries key f)))
                           (bcact-f-set! act f)
                           (bcact-args-set! act args)
                           act]
                          ;; Anything else runs in this function's frame.
                          [else (let ([r (apply $call f args)]) (bc-stack-set! key saved) r)]))]
            [(55) (let ([fb (S (bc-b w))])
                    (unless (jfiber? fb) (jfail "expected fiber, got ~a" ($describe fb)))
                    (vector-set! fr 7 pc)
                    (let ([v ($resume fb (S (bc-c w)))])
                      (vector-set! fr 7 #f)
                      (set-a! v)))]
            [(56) (let ([s (max 0 (min 13 (bc-c w)))] [x (S (bc-b w))])
                    (set-a! (cond [(= s 0) x] [(= s sig-error) ($error x)]
                                  [(and (null? stk) current-fiber)
                                   (vector-set! fr 4 pc)
                                   (with-mutex bc-functions-lock (hashtable-set! bc-suspended current-fiber fr))
                                   (let ([v (emit s x)])
                                     (with-mutex bc-functions-lock (hashtable-delete! bc-suspended current-fiber))
                                     (vector-set! fr 4 #f)
                                     (if (cancel-token? v) ($error (cancel-token-error v)) v))]
                                  [else (emit-checked s x)])))]
            [(57) (set-a! ($propagate (S (bc-b w)) (S (bc-c w))))]
            [(58) (set-a! ($in (S (bc-b w)) (S (bc-c w))))]
            [(59) (set-a! ($get (S (bc-b w)) (S (bc-c w))))]
            [(60) ($put (S (bc-a w)) (S (bc-b w)) (S (bc-c w))) (loop (fx+ pc 1) stk)]
            [(61) (set-a! ($getindex (S (bc-b w)) (bc-c w)))]
            [(62) ($put (S (bc-a w)) (bc-c w) (S (bc-b w))) (loop (fx+ pc 1) stk)]
            [(63) (set-a! ($length (S (bc-e w))))]
            [(64) (consume! $array)]
            [(65) (consume! $buffer)]
            [(66) (consume! $string)]
            [(67) (consume! (lambda xs (apply $struct (bc-even-pairs "struct" xs))))]
            [(68) (consume! (lambda xs (apply $table (bc-even-pairs "table" xs))))]
            [(69) (consume! $tuple)]
            [(70) (consume! $tuple/brackets)]
            [(71) (set-a! (num-cmp >= (S (bc-b w)) (S (bc-c w))))]
            [(72) (set-a! (num-cmp <= (S (bc-b w)) (S (bc-c w))))]
            [(73) (set-a! ($next (S (bc-b w)) (S (bc-c w))))]
            [(74) (set-a! (not (jequal? (S (bc-b w)) (S (bc-c w)))))]
            [(75) (set-a! (let ([x (S (bc-b w))]) (not (and (number? x) (= x (bc-cs w))))))]
            [(76) (set-a! ($cancel (S (bc-b w)) (S (bc-c w))))]
            [else (jfail "unknown opcode ~a" op)])))))

  ;; -- disasm (asm.c janet_asm_decode_instruction, janet_disasm) --
  (define (bc-decode w)
    (let ([op (bc-op w)])
      (if (>= op bc-op-count)
          (if (>= w #x80000000) (- w #x100000000) w)
          (let* ([name (string->symbol (vector-ref bc-op-names op))]
                 [args (case (vector-ref bc-op-types op)
                         [(0) '()]
                         [(S) (list (bc-d w))]
                         [(L) (list (bc-ds w))]
                         [(SS ST SC SU SD) (list (bc-a w) (bc-e w))]
                         [(SI SL) (list (bc-a w) (bc-es w))]
                         [(SSS SES SSU) (list (bc-a w) (bc-b w) (bc-c w))]
                         [(SSI) (list (bc-a w) (bc-b w) (bc-cs w))])])
            (if (fx= 0 (fxand w #x80))
                (apply $tuple name args)
                (apply $tuple/brackets name args))))))
  (define (bc-disasm-field def key)
    (let ([->arr (lambda (v) (list->jarray (vector->list v)))])
      (cond
        [(string=? key "arity") (bcdef-arity def)]
        [(string=? key "min-arity") (bcdef-min-arity def)]
        [(string=? key "max-arity") (bcdef-max-arity def)]
        [(string=? key "bytecode") (->arr (vector-map bc-decode (bcdef-bytecode def)))]
        [(string=? key "source") (bcdef-source def)]
        [(string=? key "name") (bcdef-name def)]
        [(string=? key "vararg") (bcdef-vararg def)]
        [(string=? key "structarg") (bcdef-structarg def)]
        [(string=? key "namedargs") (or (bcdef-namedargs def) jnil)]
        [(string=? key "slotcount") (bcdef-slotcount def)]
        [(string=? key "symbolmap")
         (let ([sm (bcdef-symbolmap def)])
           (if sm
               (->arr (vector-map (lambda (e) ($tuple (if (eq? (vector-ref e 0) 'upvalue) ($kw "upvalue") (vector-ref e 0))
                                                      (vector-ref e 1) (vector-ref e 2) (vector-ref e 3)))
                                  sm))
               jnil))]
        [(string=? key "constants") (->arr (bcdef-constants def))]
        [(string=? key "sourcemap")
         (let ([sm (bcdef-sourcemap def)])
           (if sm (->arr (vector-map (lambda (p) ($tuple (car p) (cdr p))) sm)) jnil))]
        [(string=? key "environments") (->arr (bcdef-environments def))]
        [(string=? key "defs") (->arr (vector-map bc-disasm (bcdef-defs def)))]
        [else #f])))
  (define bc-disasm-keys
    '("arity" "min-arity" "max-arity" "bytecode" "source" "vararg" "structarg" "namedargs" "name"
      "slotcount" "symbolmap" "constants" "sourcemap" "environments" "defs"))
  (define (bc-disasm def)
    (apply $struct (apply append (map (lambda (k) (list ($kw k) (bc-disasm-field def k))) bc-disasm-keys))))
  ;; A native closure has no bytecode: only the arity its arity mask shows is reported.
  ;; A variadic one is taken to have no optional parameters.
  (define (bc-native-disasm f)
    (let* ([m (jfn-mask f)]
           [lo (let loop ([i 0]) (if (or (logbit? i m) (fx> i 64)) i (loop (fx+ i 1))))]
           [hi (fx- (integer-length m) 1)])
      ($table ($kw "arity") (if (< m 0) lo hi) ($kw "min-arity") lo
              ($kw "max-arity") (if (< m 0) 2147483647 hi) ($kw "vararg") (< m 0))))
  ;; A native closure whose source form the program recorded (janetc lowers `(jfn-source! f
  ;; thunk)` around top-level functions only when it uses disasm) is compiled to bytecode on
  ;; first disasm by Janet's compiler (janetc bytecode, installed in such programs); the thunk
  ;; gives the compiler's arguments, or #f, and is replaced by the funcdef, or 'none if it did not compile.
  (define bc-native-sources (make-weak-eq-hashtable))
  (define bc-native-compiler #f)
  (define (set-bc-native-compiler! p) (set! bc-native-compiler p))
  ;; True in programs that link Janet's compiler: runtime eval then records sources too.
  (define (bc-native-compiler-installed?) (and bc-native-compiler #t))
  ;; In a program that marshals, a nested closure also records `captures`, a thunk giving
  ;; the enclosing locals it refers to as #(name value token) (see marshal-closure-envs).
  (define bc-native-captures (make-weak-eq-hashtable))
  (define jfn-source!
    (case-lambda
      [(f thunk)
       (with-mutex bc-functions-lock (hashtable-set! bc-native-sources f thunk))
       (if vm-functions? (interp-closure f) f)]
      [(f thunk captures)
       (with-mutex bc-functions-lock
         (hashtable-set! bc-native-sources f thunk)
         (hashtable-set! bc-native-captures f captures))
       (if vm-functions? (interp-closure f) f)]))
  ;; A function activation's identity, for closures' captures in programs that marshal.
  (define (jactivation) (list 'activation))
  (define (bc-native-def f)
    (let ([e (with-mutex bc-functions-lock (hashtable-ref bc-native-sources f #f))])
      (cond [(bcdef? e) e]
            [(and (procedure? e) bc-native-compiler)
             (let ([d (let ([src (e)]) (and src (apply bc-native-compiler src)))])
               (with-mutex bc-functions-lock (hashtable-set! bc-native-sources f (or d 'none)))
               d)]
            [else #f])))
  (define (bc-info-def f)
    (let ([info (bc-function-info f)]) (if info (car info) (bc-native-def f))))
  (define-cfun $disasm (1 2 function keyword)
    (case-lambda
      [(f) (sandbox-assert sb-asm)
           (let ([def (bc-info-def f)])
             (if def (bc-disasm def) (bc-native-disasm f)))]
      [(f field)
       (sandbox-assert sb-asm)
       (let ([def (bc-info-def f)])
         (if def
             (let ([v (bc-disasm-field def (jkw-name field))])
               (unless v (jfail "unknown disasm key ~a" ($describe field)))
               v)
             ($get (bc-native-disasm f) field)))]))
  (define-cfun $asm (1 2 any keyword)
    (case-lambda
      [(src) ($asm src ($kw ""))]
      [(src flags)
       (sandbox-assert sb-asm)
       (let ([opt (begin
                    (string-for-each
                      (lambda (c) (unless (memv c '(#\o #\1 #\2 #\3))
                                    (jfail "unexpected flag ~a, expected one of \"o123\"" c)))
                      (jkw-name flags))
                    (fx> (string-length (jkw-name flags)) 0))])
         (let ([def (bc-asm1 #f src opt)])
           (unless (= 0 (vector-length (bcdef-environments def)))
             (jfail "tried to create thunk that needs upvalues"))
           (bc-make-function def '#())))]))
  (define (jtrace-call f name args)
    (when (hashtable-contains? fbreaks f) (emit-checked sig-debug jnil))
    (when (hashtable-contains? traced f)
      ($eprinf "%s" (apply string-append "trace (" name
                           (append (map (lambda (a) (string-append " " ($string/format "%p" a))) args)
                                   (list ")\n"))))))
  ;; (module/expand-path path template), corelib.c janet_core_expand_path. Platform constants
  ;; as there: on Windows `\` also separates path segments and :native: is ".dll", else ".so".
  (define-cfun ($module/expand-path input template) (2 2 string string)
    (string->jbuffer (expand-module-path input template (dynstr "current-file") (dynstr "syspath"))))
  (define (dynstr k)   ; as janet_dynstring
    (let ([v ($dyn ($kw k))])
      (cond [(eq? v jnil) ""] [(string? v) v] [else (jfail "expected string, got ~a" ($string/format "%v" v))])))
  (define (expand-module-path input template curfile syspath)
    (define (sep? c) (or (char=? c #\/) (and windows? (char=? c #\\))))
    (define (prefix? s i p) (let ([n (string-length p)]) (and (<= (+ i n) (string-length s)) (string=? (substring s i (+ i n)) p))))
    (let* ([ilen (string-length input)]
           [name-start (let loop ([i ilen]) (if (and (> i 0) (not (sep? (string-ref input (- i 1))))) (loop (- i 1)) i))]
           ;; As the C code, the scan for the directory of the current file starts at its
           ;; terminating NUL, so it stops at the last separator.
           [cur-end (let loop ([i (string-length curfile)])
                      (cond [(= i 0) 0]
                            [(and (< i (string-length curfile)) (sep? (string-ref curfile i))) i]
                            [else (loop (- i 1))]))]
           [curdir (if (= cur-end 0) "." (substring curfile 0 cur-end))]
           [tlen (string-length template)])
      (let-values ([(o get) (open-string-output-port)])
        (let loop ([i 0])
          (when (< i tlen)
            (let ([c (string-ref template i)])
              (cond
                [(not (char=? c #\:)) (write-char c o) (loop (+ i 1))]
                [(prefix? template i ":all:") (put-string o input) (loop (+ i 5))]
                [(prefix? template i ":@all:")
                 (if (and (> ilen 0) (char=? (string-ref input 0) #\@))
                     (let ([p (let scan ([p 0]) (if (and (< p ilen) (not (sep? (string-ref input p)))) (scan (+ p 1)) p))])
                       (put-string o ($string/format "%V" ($dyn ($kw (substring input 1 p)))))
                       (put-string o (substring input p ilen)))
                     (put-string o input))
                 (loop (+ i 6))]
                [(prefix? template i ":cur:") (put-string o curdir) (loop (+ i 5))]
                [(prefix? template i ":dir:") (put-string o (substring input 0 name-start)) (loop (+ i 5))]
                [(prefix? template i ":sys:") (put-string o syspath) (loop (+ i 5))]
                [(prefix? template i ":name:") (put-string o (substring input name-start ilen)) (loop (+ i 6))]
                [(prefix? template i ":native:") (put-string o (if windows? ".dll" ".so")) (loop (+ i 8))]
                [else (write-char c o) (loop (+ i 1))]))))
        ;; Normalize "." and ".." segments, as the C code does in place.
        (let* ([s (get)] [n (string-length s)] [out (make-string (* 2 (+ n 1)))])
          (let loop ([scan 0] [print 0] [sections 0] [dots 0])
            (define (emit-dots p k) (let d ([p p] [k k]) (if (> k 0) (begin (string-set! out p #\.) (d (+ p 1) (- k 1))) p)))
            (if (= scan n)
                (substring out 0 print)
                (let ([c (string-ref s scan)])
                  (cond
                    [(char=? c #\.)
                     (if (>= dots 0)
                         (loop (+ scan 1) print sections (+ dots 1))
                         (begin (string-set! out print #\.) (loop (+ scan 1) (+ print 1) sections dots)))]
                    [(sep? c)
                     (cond
                       [(= dots 1) (loop (+ scan 1) print sections 0)]
                       [(= dots 2)
                        (if (> sections 0)
                            (let back ([p (- print 1)])
                              (if (and (> p 0) (not (sep? (string-ref out (- p 1)))))
                                  (back (- p 1))
                                  (loop (+ scan 1) p (- sections 1) 0)))
                            (let ([p (emit-dots print 2)])
                              (string-set! out p #\/) (loop (+ scan 1) (+ p 1) sections 0)))]
                       [(or (= scan 0) (not (= dots 0)))
                        (let ([p (emit-dots print (max dots 0))])
                          (string-set! out p #\/)
                          (loop (+ scan 1) (+ p 1) (if (> scan 0) (+ sections 1) sections) 0))]
                       [else (loop (+ scan 1) print sections 0)])]
                    [else
                     (let ([p (emit-dots print (max dots 0))])
                       (string-set! out p c)
                       (loop (+ scan 1) (+ p 1) sections -1))]))))))))

  ;; ---- files and the OS -----------------------------------------------------------
  ;; A core/file wraps binary Chez ports. Contents travel as bytes, so buffers round-trip.
  ;; owner is the thread that opened the file. Janet hands another thread a dup() of the file
  ;; descriptor, so closing it there closes only that copy; here the port is shared, and a
  ;; close in another thread flushes it and marks it closed for that thread alone.
  (define-record-type jfile (fields (mutable in) (mutable out) owner)
    (protocol (lambda (new) (lambda (in out) (new in out (get-thread-id)))))
    (nongenerative janet-file))
  (define (copy-closed? f) (and closed-copies (hashtable-ref closed-copies f #f)))
  (define (open-in f) (and (not (copy-closed? f)) (jfile-in f)))
  (define (open-out f) (and (not (copy-closed? f)) (jfile-out f)))
  ;; file/write takes bytes-like values only (io.c): string, symbol, keyword or buffer.
  (define (bytes-out x slot) (bytes-of slot x))
  (define (bv->jbuffer b) (make-jbuffer b (bytevector-length b)))
  ;; io.c's checkflags, for a mode given as a keyword (or a string, which janetc also takes).
  (define (mode-string who m)
    (arg:keyword 1 m)
    (let ([s (jkw-name m)])
      (let ([n (string-length s)])
        (unless (fx<= 1 n 10) (jfail "file mode must have a length between 1 and 10"))
        (unless (memv (string-ref s 0) '(#\w #\a #\r))
          (jfail "invalid flag ~a, expected w, a, or r" (string-ref s 0)))
        (do ([i 1 (fx+ i 1)]) ((fx= i n))
          (unless (memv (string-ref s i) '(#\+ #\b #\n))
            (jfail "invalid flag ~a, expected +, b, or n" (string-ref s i)))))
      s))
  (define (open-jfile path mode)
    (let* ([chars (string->list mode)] [plus? (memv #\+ chars)]
           [m (if (pair? chars) (car chars) #\r)] [bt (buffer-mode block)]
           ;; fopen gets the string as it is, so it ends at a NUL.
           [p (utf8-text (substring path 0 (nul-index path)))])
      (case m
        [(#\r) (if plus?
                   (let ([io (open-file-input/output-port p (file-options no-create no-truncate) bt)]) (make-jfile io io))
                   (make-jfile (open-file-input-port p (file-options) bt) #f))]
        [(#\w) (if plus?
                   (let ([io (open-file-input/output-port p (file-options no-fail) bt)]) (make-jfile io io))
                   (make-jfile #f (open-file-output-port p (file-options no-fail) bt)))]
        [(#\a) (if plus?
                   (let ([io (open-file-input/output-port p (file-options no-fail no-truncate append) bt)]) (make-jfile io io))
                   (let ([o (open-file-output-port p (file-options no-fail no-truncate append) bt)])
                     (when (port-has-set-port-position!? o) (guard (c [(i/o-error? c) (void)]) (set-port-position! o (port-length o))))
                     (make-jfile #f o)))]
        [else (jfail "file/open: bad mode ~a" mode)])))
  ;; io.c cfun_io_fopen reads the mode only when no buffer size follows it.
  (define-cfun $file/open (1 3 string)
    (case-lambda
      [(path) ($file/open path ($kw "r"))]
      [(path mode size)
       (let ([f ($file/open path)])
         (unless (or (eq? f jnil) (eq? size jnil) (and (number? size) (integer? size) (>= size 0))) (slot-fail 2 "size" size))
         f)]
      [(path mode) (let ([m (mode-string 'file/open mode)])
                     (file-mode-sandbox m)
                     (guard (c [(i/o-error? c)
                                (if (memv #\n (string->list m))
                                    (jfail "failed to open file ~a: ~a" (to-string path) (open-error-text c))
                                    jnil)])
                       (let ([f (open-jfile path m)])
                         (when (and (not windows?) (file-directory? (utf8-text path)))
                           ($file/close f)
                           (jfail "cannot open directory: ~a" path))
                         f)))]))
  ;; strerror(errno) for a failed open, as Janet's file/open :n reports it. Chez's open
  ;; conditions name the cause, not errno, so the common causes map to their errno values
  ;; (ENOENT, EACCES, EEXIST) and the C library supplies the text.
  (define (c-strerror n) (load-libc!) ((foreign-procedure "strerror" (int) string) n))
  (define (open-error-text c)
    (cond [(i/o-file-does-not-exist-error? c) (c-strerror 2)]
          [(i/o-file-protection-error? c) (c-strerror 13)]
          [(i/o-file-already-exists-error? c) (c-strerror 17)]
          ;; Chez's "failed for ~a: ~(~a~)": the last irritant is strerror's text.
          [(and (irritants-condition? c) (pair? (condition-irritants c)) (string? (car (last-pair (condition-irritants c)))))
           (car (last-pair (condition-irritants c)))]
          [(message-condition? c) (condition-message c)]
          [else "unknown error"]))
  (define (file-check f) (unless (jfile? f) (jfail "bad slot #0, expected core/file, got ~a" ($describe f))))
  (define (file-closed? f) (not (or (open-in f) (open-out f))))
  (define (file-in who f)
    (file-check f)
    (when (file-closed? f) (jfail "file is closed"))
    (or (open-in f) (jfail "file is not readable")))
  ;; io_assert_writeable.
  (define (file-out who f)
    (file-check f)
    (when (file-closed? f) (jfail "file is closed"))
    (or (open-out f) (jfail "file is not writeable")))
  (define (read-line-bytes in)
    (let-values ([(out extract) (open-bytevector-output-port)])
      (let loop ([any? #f])
        (let ([b (get-u8 in)])
          (cond [(eof-object? b) (and any? (extract))]
                [else (put-u8 out b) (if (fx= b 10) (extract) (loop #t))])))))
  ;; (file/read f what &opt buf): what is :all, :line or a byte count. :line and a count give
  ;; nil when they read nothing; :all gives the buffer anyway.
  (define $file/read
    (case-lambda
      [(f what) ($file/read f what (make-jbuffer (make-bytevector 0) 0))]
      [(f what buf)
       (let ([in (file-in 'file/read f)])
         (unless (jbuffer? buf) (jfail "bad slot #2, expected buffer, got ~a" ($describe buf)))
         (let ([got (cond [(and (jkw? what) (string=? (jkw-name what) "all")) (get-bytevector-all in)]
                          [(and (jkw? what) (string=? (jkw-name what) "line")) (read-line-bytes in)]
                          [(jkw? what) (jfail "expected one of :all, :line, got ~a" ($describe what))]
                          [else (let ([n (int32-arg 1 what)])
                                  (when (fx< n 0) (jfail "expected positive integer"))
                                  (and (fx> n 0) (get-bytevector-n in n)))])])
           (when (bytevector? got) (jbuffer-append! buf got))
           (if (or (bytevector? got) (and (jkw? what) (string=? (jkw-name what) "all"))) buf jnil)))]))
  (define ($file/write f . xs)
    (let* ([out (file-out 'file/write f)]
           ;; io.c verifies every argument before writing any.
           [bvs (let loop ([xs xs] [i 1]) (if (null? xs) '() (cons (bytes-out (car xs) i) (loop (cdr xs) (fx+ i 1)))))])
      (for-each (lambda (b) (put-bytevector out b)) bvs)
      ;; The standard files share the program's own ports, so their bytes keep their place
      ;; among print's output.
      (when (memq f std-files) (flush-output-port out))
      f))
  (define ($file/flush f)
    (flush-output-port (file-out 'file/flush f))
    (cond [(eq? f $stdout) (flush-output-port (current-output-port))]
          [(eq? f $stderr) (flush-output-port (current-error-port))])
    f)
  ;; stdout, stderr and stdin as core/file values. Output goes through the program's current
  ;; (Latin-1) ports, one character per byte.
  (define (std-out-port name get-port)
    (make-custom-binary-output-port name
      (lambda (bv start n)
        (let ([p (get-port)])
          (do ([i start (fx+ i 1)]) ((fx= i (fx+ start n))) (write-char (integer->char (bytevector-u8-ref bv i)) p)))
        n)
      #f #f #f))
  (define $stdout (make-jfile #f (std-out-port "stdout" (lambda () (current-output-port)))))
  (define $stderr (make-jfile #f (std-out-port "stderr" (lambda () (current-error-port)))))
  (define $stdin (make-jfile (standard-input-port) #f))
  (define std-files (list $stdout $stderr $stdin))
  ;; (file/seek f whence &opt n): whence :cur, :set or :end; returns f.
  (define-cfun ($file/seek f whence . n) (2 3 file)
    (let* ([port (seekable-port f)]
           [w (begin (arg:keyword 1 whence) (jkw-name whence))]
           [_ (unless (member w '("cur" "set" "end")) (jfail "expected one of :cur, :set, :end, got ~a" ($describe whence)))]
           [off (if (pair? n) (int-unwrap 's64 (car n)) 0)])
      (guard (c [(condition? c) (jfail "error seeking file")])
        (set-port-position! port
          (+ off (cond [(string=? w "set") 0] [(string=? w "cur") (port-position port)] [else (port-length port)]))))
      f))
  (define-cfun ($file/tell f) (1 1 file)
    (let ([port (seekable-port f)])
      (guard (c [(condition? c) (jfail "error getting position in file")]) (port-position port))))
  ;; The port whose position is the file's. What is written goes out first: where it lands is
  ;; known only then for a file opened to append.
  (define (seekable-port f)
    (let ([o (open-out f)])
      (when o (flush-output-port o))
      (or (open-in f) o (jfail "file is closed"))))
  ;; (file/temp): a temporary file opened for reading and writing, removed at once (POSIX)
  ;; so it disappears when closed, as tmpfile().
  (define ($file/temp) (sandbox-assert sb-fs-temp)
    (let* ([p (temp-path "tmp")] [f (open-jfile p "w+")])
      (unless windows? (delete-file p))
      f))
  (define ($file/close f)
    (unless (jfile? f) (jfail "bad slot #0, expected core/file, got ~a" ($describe f)))
    (cond
     [(not (eqv? (jfile-owner f) (get-thread-id)))
      (unless (copy-closed? f)
        (let ([o (jfile-out f)]) (when o (flush-output-port o)))
        (unless closed-copies (set! closed-copies (make-weak-eq-hashtable)))
        (hashtable-set! closed-copies f #t))]
     [else
    (let ([i (jfile-in f)] [o (jfile-out f)])
      (when (memq f std-files) (jfail "file not closable"))
      (when o (close-port o))
      (when (and i (not (eq? i o))) (close-port i))
      (jfile-in-set! f #f) (jfile-out-set! f #f))])
    jnil)
  (define (check-string i x) (unless (string? x) (jfail "bad slot #~a, expected string, got ~a" i ($describe x))))
  (define ($slurp path)
    (let ([f ($file/open path ($kw "rb"))])
      (when (eq? f jnil) (jfail "could not open file ~a" (to-string path)))
      (let ([b ($file/read f ($kw "all"))]) ($file/close f) b)))
  (define $spit
    (case-lambda
      [(path contents) ($spit path contents jnil)]
      [(path contents mode)
       (let* ([mode (if (eq? mode jnil) ($kw "wb") mode)] [f ($file/open path mode)])
         (when (eq? f jnil) (jfail "could not open file ~a with mode ~a" (to-string path) (to-string mode)))
         ($file/write f contents) ($file/close f) jnil)]))
  (define (to-stderr . xs)
    (flush-output-port (current-output-port))
    (for-each (lambda (x) (display (to-string x) (current-error-port))) xs)
    (flush-output-port (current-error-port)))
  (define ($flush) (flush-output-port (current-output-port)) jnil)
  (define ($eflush) (flush-output-port (current-error-port)) jnil)
  (define ($eprin . xs) (print-to ($dyn ($kw "err")) stderr-port (lazy-strings xs) #f))
  (define ($eprint . xs) (print-to ($dyn ($kw "err")) stderr-port (lazy-strings xs) #t))
  (define-cfun ($os/getenv name . dflt) (1 2 string) (sandbox-assert sb-env)
    (or (native-getenv name) (if (pair? dflt) (car dflt) jnil)))
  ;; Without a value the variable is removed. The C library's own failures are not reported.
  (define-cfun ($os/setenv name . val) (1 2 string (? string)) (sandbox-assert sb-env)
    (load-libc!)
    (let ([k (jnative name)] [v (and (pair? val) (not (eq? (car val) jnil)) (jnative (car val)))])
      ;; There an empty value removes it too. The wide call, as getenv's: not in the ANSI code page.
      (cond [windows? (load-kernel32!)
                      ((foreign-procedure "SetEnvironmentVariableW" (wstring wstring) int) k (and v (not (string=? v "")) v))]
            [v ((foreign-procedure "setenv" (string string int) int) k v 1)]
            [else ((foreign-procedure "unsetenv" (string) int) k)])
      jnil))
  (define ($os/time) (time-second (current-time 'time-utc)))
  ;; (os/clock &opt source as), os.c: sources :realtime (default), :monotonic, :cputime;
  ;; output :double (default), :int, :tuple.
  (define-cfun ($os/clock . args) (0 2 (? keyword) (? keyword)) (sandbox-assert sb-hrtime)
    (let* ([src (if (pair? args) (car args) jnil)]
           [as (if (and (pair? args) (pair? (cdr args))) (cadr args) jnil)]
           [kind (cond [(eq? src jnil) 'time-utc]
                       [(string=? (jkw-name src) "realtime") 'time-utc]
                       [(string=? (jkw-name src) "monotonic") 'time-monotonic]
                       [(string=? (jkw-name src) "cputime") 'time-process]
                       [else (jfail "expected :realtime, :monotonic, or :cputime, got ~a" ($string/format "%v" src))])]
           [t (current-time kind)] [sec (time-second t)] [ns (time-nanosecond t)])
      (cond [(or (eq? as jnil) (string=? (jkw-name as) "double")) (+ sec (/ ns 1e9))]
            [(string=? (jkw-name as) "int") sec]
            [(string=? (jkw-name as) "tuple") (vector sec ns)]
            [else (jfail "expected :double, :int, or :tuple, got ~a" ($string/format "%v" as))])))
  ;; A status that is no integer is 1. force: _Exit, which leaves what is buffered unwritten.
  (define-cfun $os/exit (0 2)
    (lambda opt
      (sandbox-assert sb-exit)
      (for-each (if (and (pair? opt) (pair? (cdr opt)) (jtruthy (cadr opt))) clear-output-port flush-output-port)
                (list (current-output-port) (current-error-port)))
      (exit (if (null? opt) 0 (let ([code (z0 (car opt))]) (if (and (fixnum? code) (fx<= -2147483648 code 2147483647)) code 1))))))
  (define ($os/cwd) (from-native (current-directory)))
  (define-cfun ($os/mkdir p) (1 1 string) (sandbox-assert sb-fs-write)
    (if (file-exists? (jnative p) #f) #f (begin (path-op p mkdir) #t)))
  ;; os.c's report of a failed call on a path. Chez's own file procedures raise conditions
  ;; that carry the C library's text.
  (define (path-op p f)
    (guard (c [(and (condition? c) (message-condition? c)) (jfail "~a: ~a" (open-error-text c) p)])
      (f (jnative p))))
  ;; C's remove, which takes an empty directory as well on POSIX.
  (define-cfun ($os/rm p) (1 1 string) (sandbox-assert sb-fs-write)
    (path-op p (lambda (q) (if (and (not windows?) (file-directory? q #f)) (delete-directory q #t) (delete-file q #t))))
    jnil)
  (define-cfun ($os/rmdir p) (1 1 string) (sandbox-assert sb-fs-write) (path-op p (lambda (q) (delete-directory q #t))) jnil)
  (define-cfun ($os/rename a b) (2 2 string string) (sandbox-assert sb-fs-write)
    (guard (c [(i/o-error? c) (jfail "~a" (open-error-text c))]) (rename-file (jnative a) (jnative b)))
    jnil)
  (define-cfun ($os/dir p . to) (1 2 string array) (sandbox-assert sb-fs-read)
    (let ([names (map from-native
                      (guard (c [(i/o-error? c) (jfail "cannot open directory ~a: ~a" p (open-error-text c))])
                        (directory-list (jnative p))))])
      (if (null? to) (list->jarray names) (begin (for-each (lambda (n) (jarray-push! (car to) n)) names) (car to)))))
  (define (os-name)
    (let ([mt (symbol->string (machine-type))])
      ($kw (cond [(string-search mt "osx") "macos"] [(string-search mt "nt") "windows"]
                 [(string-search mt "fb") "freebsd"] [(string-search mt "ob") "openbsd"]
                 [(string-search mt "nb") "netbsd"] [else "linux"]))))
  (define-cfun ($os/which . test) (0 1)
    (if (and (pair? test) (jtruthy (car test))) (begin (arg:keyword 0 (car test)) (eq? (car test) (os-name))) (os-name)))
  (define windows? (let* ([mt (symbol->string (machine-type))] [n (string-length mt)])
                     (and (>= n 2) (string=? (substring mt (- n 2) n) "nt"))))
  ;; (os/shell str): the raw status of C's system(), as Janet returns it; on POSIX a normal
  ;; exit code n reads as n*256 and death by signal s as s. Chez's system decodes both.
  (define-cfun $os/shell (0 1 (? string))
    (case-lambda
      [() #t]   ; system(NULL): a command processor is available
      [(cmd) (sandbox-assert sb-subprocess) (flush-output-port (current-output-port))
             ;; As os.c, on a thread of its own in a task, so the other tasks go on.
             (let* ([cmd (jnative cmd)] [status #f]
                    [c (cond [current-fiber
                              (fork-thread (lambda () (set! status (system cmd))))
                              (await-poll (lambda () status))
                              status]
                             [else (system cmd)])])
               (cond [windows? c] [(< c 0) (- c)] [else (* c 256)]))]))
  (define (posix-quote a)
    (string-append "'" (apply string-append (map (lambda (c) (if (char=? c #\') "'\\''" (string c))) (string->list a))) "'"))
  ;; CommandLineToArgvW rules: backslashes double only before a quote.
  (define (windows-quote a)
    (if (and (> (string-length a) 0) (not (exists (lambda (c) (memv c '(#\space #\tab #\"))) (string->list a))))
        a
        (let loop ([cs (string->list a)] [bs 0] [acc '(#\")])
          (cond [(null? cs) (list->string (reverse (cons #\" (append (make-list bs #\\) acc '()) )) )]
                [(char=? (car cs) #\\) (loop (cdr cs) (+ bs 1) (cons #\\ acc))]
                [(char=? (car cs) #\") (loop (cdr cs) 0 (append (list #\" #\\) (make-list bs #\\) acc))]
                [else (loop (cdr cs) 0 (cons (car cs) acc))]))))
  (define (quote-arg a) (if windows? (windows-quote a) (posix-quote a)))
  ;; On Windows the path must be native, with backslashes: an MSYS2 TMPDIR such as /tmp is skipped.
  (define (temp-path tag)
    (if windows?
        (let* ([native? (lambda (d) (and d (> (string-length d) 0) (not (char=? (string-ref d 0) #\/))))]
               [dir (cond [(find native? (list (getenv "TEMP") (getenv "TMP"))) => values] [else "."])])
          (list->string
            (map (lambda (c) (if (char=? c #\/) #\\ c))
                 (string->list (format "~a/janetc-~a-~a-~a" dir tag (time-second (current-time)) (random 1000000000))))))
        (let ([dir (or (getenv "TMPDIR") "/tmp")])
          (format "~a/janetc-~a-~a-~a" dir tag (time-second (current-time)) (random 1000000000)))))
  (define (check-exit who code x?)
    (when (and x? (not (eqv? code 0))) (jfail "command failed with non-zero exit code ~a" code))
    code)
  ;; os.c os_execute_impl: the checks os/execute, os/spawn and os/posix-exec share. Gives
  ;; (launch argv flags env dir): the arguments as native strings, whether the flags have a
  ;; character, the dictionary of streams and variables or #f, and the directory of its :cd or #f.
  (define (launching args opt launch)
    (let ([flags (if (pair? opt) (begin (arg:keyword 1 (car opt)) (string->list (jkw-name (car opt)))) '())]
          [env (and (pair? opt) (pair? (cdr opt)) (cadr opt))])
      (for-each (lambda (c) (unless (memv c '(#\e #\p #\x #\d)) (jfail "unexpected flag ~a, expected one of \"epxd\"" c))) flags)
      (when env (arg:dictionary 2 env))
      (arg:indexed 0 args)
      (when (eqv? ($length args) 0) (jfail "expected at least 1 command line argument"))
      (let ([dir (if env ($get env ($kw "cd")) jnil)])
        (unless (or (string? dir) (eq? dir jnil)) (jfail "expected string for :cd argumnet, got ~a" ($describe dir)))
        (let ([args ($->list args)])
          (for-each arg:string (iota (length args)) args)
          (launch (map jnative args) (lambda (c) (memv c flags)) env (and (string? dir) (utf8-text dir)))))))
  ;; The variables of an :e dictionary, as KEY=VALUE.
  (define (env-items env)
    (filter values
      (map (lambda (k)
             (let ([v ($get env k)])
               ;; os.c skips a key holding '=' or NUL.
               (and (string? k) (string? v) (not (exists (lambda (c) (memv c '(#\= #\nul))) (string->list k)))
                    (utf8-text (string-append k "=" v)))))
           ($->list ($keys env)))))
  (define (launch-fail argv text) (jfail "~a: ~a" ($string/format "%p" (list->vector (map from-native argv))) text))
  (define-cfun ($os/execute args . opt) (1 3)
    (sandbox-assert sb-subprocess)
    ($os/proc-wait (launching args opt (spawn #f))))
  ;; ---- subprocesses and streams --------------------------------------------------
  ;; A core/stream is a pair of binary ports (either may be #f). A core/process records its
  ;; pid and, on Windows, its process handle; os/proc-wait waits on one or the other.
  (define-record-type jstream (fields (mutable in) (mutable out)) (nongenerative janet-stream))
  (define-record-type jproc
    (fields pid in out err (mutable code) handle x? (mutable waited?))
    (nongenerative janet-process))
  (define (stream-check who s) (unless (jstream? s) (jfail "bad slot #0, expected core/stream, got ~a" ($describe s))))
  (define-cfun ($os/spawn args . opt) (1 3)
    (sandbox-assert sb-subprocess)
    (launching args opt (spawn #t)))
  (define (spawn pipes?)
    (lambda (argv has env dir) ((if windows? win-spawn posix-spawn) argv has env dir (redirections env pipes?))))
  ;; What os.c takes for :in, :out and :err: 'pipe (os/spawn only), 'out (stderr as stdout), a
  ;; core/file, a core/stream, or #f.
  (define (redirections env pipes?)
    (map (lambda (key)
           (let* ([v (if env ($get env ($kw key)) jnil)] [is? (lambda (name) (and (jkw? v) (string=? (jkw-name v) name)))])
             (cond [(eq? v jnil) #f]
                   [(and pipes? (is? "pipe")) 'pipe]
                   [(and (string=? key "err") (is? "out")) 'out]
                   [(jstream? v) (when (stream-closed? v) (jfail "stream is closed")) v]
                   [(jsock? v) (unless (jsock-fd v) (jfail "stream is closed")) v]
                   [(jfile? v) (when (file-closed? v) (jfail "file is closed")) (flush-file v) v]
                   [else (jfail "expected file|stream, got ~a" ($describe v))])))
         '("in" "out" "err")))
  (define (flush-file f) (let ([o (jfile-out f)]) (when o (flush-output-port o))))
  ;; The descriptor of a file or stream; the child finds out if it is not open for its use of it.
  (define (redirect-fd v)
    (cond [(jfile? v) (jfile-fd 'os/spawn v)]
          [(jsock? v) (jsock-fd v)]
          [else (port-file-descriptor (or (jstream-in v) (jstream-out v)))]))
  ;; Windows: the program is started directly with CreateProcess, its command line quoted by
  ;; the C runtime's rules. Streams that are not piped are inherited; a core/file or stream is
  ;; passed by its OS handle; :pipe gives a core/stream over an anonymous pipe, read through a
  ;; custom port (Chez's fd ports do not take Windows handles).
  (define kernel32-ready #f)
  (define (load-kernel32!)
    (unless kernel32-ready (load-shared-object "kernel32.dll") (set! kernel32-ready #t)))
  (define (close-handle h) ((foreign-procedure "CloseHandle" (uptr) int) h))
  ;; Readiness of ports over Windows handles: input-port-ready? raises on an empty custom
  ;; port, so each one registers a check here.
  (define handle-ready (make-weak-eq-hashtable))
  (define (port-ready? in)
    (let ([f (eq-hashtable-ref handle-ready in #f)])
      (if f (or (fx> (port-input-count in) 0) (f)) (input-port-ready? in))))
  (define (handle-input-port h)
    (let ([p (make-custom-binary-input-port "pipe"
               (lambda (bv start n)
                 (let ([tmp (make-bytevector n)] [got (make-bytevector 4 0)])
                   ;; ReadFile fails with ERROR_BROKEN_PIPE once the writer has closed: end of file.
                   (if (fx= 0 ((foreign-procedure "ReadFile" (uptr u8* unsigned-32 u8* uptr) int) h tmp n got 0))
                       0
                       (let ([k (bytevector-u32-native-ref got 0)]) (bytevector-copy! tmp 0 bv start k) k))))
               #f #f (lambda () (close-handle h)))])
      (eq-hashtable-set! handle-ready p
        (lambda ()
          (let ([avail (make-bytevector 4 0)])
            (or (fx= 0 ((foreign-procedure "PeekNamedPipe" (uptr uptr unsigned-32 uptr u8* uptr) int) h 0 0 0 avail 0))
                (fx> (bytevector-u32-native-ref avail 0) 0)))))
      p))
  (define (handle-output-port h)
    (make-custom-binary-output-port "pipe"
      (lambda (bv start n)
        (let ([tmp (make-bytevector n)] [put (make-bytevector 4 0)])
          (bytevector-copy! bv start tmp 0 n)
          (when (fx= 0 ((foreign-procedure "WriteFile" (uptr u8* unsigned-32 u8* uptr) int) h tmp n put 0))
            (jfail "stream write failed"))
          (bytevector-u32-native-ref put 0)))
      #f #f (lambda () (close-handle h))))
  ;; An anonymous pipe; the end this program keeps is made non-inheritable.
  (define (win-pipe! mine-reads?)
    (let ([r (make-bytevector 8 0)] [w (make-bytevector 8 0)] [sa (make-bytevector 24 0)])
      (bytevector-u32-native-set! sa 0 24)   ; SECURITY_ATTRIBUTES.nLength
      (bytevector-u32-native-set! sa 16 1)   ; bInheritHandle
      (when (fx= 0 ((foreign-procedure "CreatePipe" (u8* u8* u8* unsigned-32) int) r w sa 0))
        (jfail "os/spawn: cannot create a pipe"))
      (let ([r (bytevector-u64-native-ref r 0)] [w (bytevector-u64-native-ref w 0)])
        ((foreign-procedure "SetHandleInformation" (uptr unsigned-32 unsigned-32) int) (if mine-reads? r w) 1 0)
        (values r w))))
  (define (win-spawn argv has env dir redirects)
    (load-libc!) (load-kernel32!)
    (let* ([child-close '()]
           [streams '()])
      (unless (or (has #\p) (file-exists? (car argv))) (launch-fail argv "No such file or directory"))
      (let* ([std (map (lambda (key v n)
                        (let ([in? (string=? key "in")])
                          (cond [(eq? v 'pipe)
                                 (let-values ([(r w) (win-pipe! (not in?))])
                                   (let-values ([(child mine) (if in? (values r w) (values w r))])
                                     (set! child-close (cons child child-close))
                                     (set! streams (cons (cons key (if in?
                                                                       (make-jstream #f (handle-output-port mine))
                                                                       (make-jstream (handle-input-port mine) #f)))
                                                         streams))
                                     child))]
                                [(jfile? v) ((foreign-procedure "_get_osfhandle" (int) uptr) (redirect-fd v))]
                                [else ((foreign-procedure "GetStdHandle" (int) uptr) n)])))
                      '("in" "out" "err") redirects '(-10 -11 -12))]
            ;; :err :out sends the child's stderr wherever its stdout went (os.c stderr_is_stdout).
            [std (if (eq? (caddr redirects) 'out) (list (car std) (cadr std) (cadr std)) std)]
            [si (make-bytevector 104 0)] [pi (make-bytevector 24 0)]
            [cmdline (string->utf8 (string-append (apply string-append
                                                         (map (lambda (a) (string-append (windows-quote a) " ")) argv))
                                                  "\x0;"))])
        (bytevector-u32-native-set! si 0 104)        ; STARTUPINFOA.cb
        (bytevector-u32-native-set! si 60 #x100)     ; dwFlags = STARTF_USESTDHANDLES
        (bytevector-u64-native-set! si 80 (car std))
        (bytevector-u64-native-set! si 88 (cadr std))
        (bytevector-u64-native-set! si 96 (caddr std))
        (flush-output-port (current-output-port))
        (flush-output-port (current-error-port))
        ;; :e with a table: os.c's Windows os_execute_env, a block of KEY=VALUE strings each
        ;; ended by NUL, the whole ended by another NUL (two when empty), in table order, keys
        ;; holding '=' or NUL skipped. Passed as lpEnvironment to CreateProcessA (ANSI, so no
        ;; CREATE_UNICODE_ENVIRONMENT); bytes are UTF-8, as for the command line.
        (let* ([envblock (and (has #\e) env
                              (let ([items (map (lambda (i) (string-append i "\x0;")) (env-items env))])
                                (string->utf8 (string-append (apply string-append items)
                                                             (if (null? items) "\x0;\x0;" "\x0;")))))]
               [ok ((foreign-procedure "CreateProcessA" (uptr u8* uptr uptr int unsigned-32 u8* string u8* u8*) int)
                    0 cmdline 0 0 1 0 envblock dir si pi)])
          (for-each close-handle child-close)
          (when (fx= ok 0)
            (for-each (lambda (s) ($ev/close (cdr s))) streams)
            (launch-fail argv "could not start process"))
          (close-handle (bytevector-u64-native-ref pi 8))  ; the thread handle is not needed
          (let ([stream (lambda (k) (let ([e (assoc k streams)]) (if e (cdr e) jnil)))])
            (make-jproc (bytevector-u32-native-ref pi 16) (stream "in") (stream "out") (stream "err")
                        #f (bytevector-u64-native-ref pi 0) (has #\x) #f))))))
  ;; Waits for a process started by CreateProcess; in a task, polls so other tasks run.
  (define (win-wait p)
    (let ([h (jproc-handle p)] [code (make-bytevector 4 0)])
      (define (done?) (fx= 0 ((foreign-procedure "WaitForSingleObject" (uptr unsigned-32) unsigned-32) h 0)))
      (if current-fiber
          (await-poll done?)
          ((foreign-procedure "WaitForSingleObject" (uptr unsigned-32) unsigned-32) h #xFFFFFFFF))
      ((foreign-procedure "GetExitCodeProcess" (uptr u8*) int) h code)
      (close-handle h)
      (bytevector-u32-native-ref code 0)))

  ;; POSIX: the program is started directly with posix_spawn(p) (execv without :p, as Janet's
  ;; execve; PATH search with :p). Streams that are not piped are inherited; a core/file is
  ;; passed by its descriptor; :pipe gives a core/stream over a fresh pipe.
  (define libc-ready #f)
  (define (load-libc!)
    (unless libc-ready
      (let loop ([names (if windows? '("ucrtbase.dll" "msvcrt.dll")
                            '("libc.so.6" "libc.so" "/usr/lib/libSystem.B.dylib" "libc.dylib"))])
        (cond [(null? names) (jfail "os/spawn: cannot load the C library")]
              [(guard (c [#t #f]) (load-shared-object (car names)) #t) (void)]
              [else (loop (cdr names))]))
      (set! libc-ready #t)))
  (define (c-string! s)
    (let* ([b (string->utf8 s)] [n (bytevector-length b)] [p (foreign-alloc (+ n 1))])
      (do ([i 0 (fx+ i 1)]) ((fx= i n)) (foreign-set! 'unsigned-8 p i (bytevector-u8-ref b i)))
      (foreign-set! 'unsigned-8 p n 0)
      p))
  ;; A NULL-terminated char* array; returns the array and the strings, for freeing.
  (define (c-string-array! strs)
    (let* ([ps (map c-string! strs)] [w (foreign-sizeof 'void*)] [arr (foreign-alloc (* w (+ 1 (length ps))))])
      (let loop ([ps ps] [i 0])
        (if (null? ps) (foreign-set! 'void* arr (* w i) 0)
            (begin (foreign-set! 'void* arr (* w i) (car ps)) (loop (cdr ps) (+ i 1)))))
      (cons arr ps)))
  (define (free-c-array! a) (for-each foreign-free (cdr a)) (foreign-free (car a)))
  ;; fcntl(fd, F_SETFD, FD_CLOEXEC). fcntl is variadic: on Apple arm64 a variadic argument goes
  ;; on the stack, not in a register, so Chez 10 must be told (__varargs_after 2); Chez 9.5 has
  ;; no such convention and runs on no platform where it matters.
  (define-syntax fcntl-proc
    (lambda (x)
      (if (call-with-values scheme-version-number (lambda (major . rest) (>= major 10)))
          #'(foreign-procedure (__varargs_after 2) "fcntl" (int int int) int)
          #'(foreign-procedure "fcntl" (int int int) int))))
  (define (set-cloexec! fd) ((fcntl-proc) fd 2 1))
  ;; open(path, flags, mode) is variadic in mode, as fcntl is in its third argument.
  (define-syntax open-proc
    (lambda (x)
      (if (call-with-values scheme-version-number (lambda (major . rest) (>= major 10)))
          #'(foreign-procedure (__varargs_after 2) "open" (string int int) int)
          #'(foreign-procedure "open" (string int int) int))))
  (define (make-pipe!)
    (let ([fds (make-bytevector 8 0)])
      (unless (fx= 0 ((foreign-procedure "pipe" (u8*) int) fds)) (jfail "cannot create a pipe"))
      (let ([r (bytevector-s32-native-ref fds 0)] [w (bytevector-s32-native-ref fds 4)])
        ;; Close-on-exec, so later children do not hold this pipe open; dup2 in the child clears it.
        (set-cloexec! r) (set-cloexec! w)
        (values r w))))
  ;; (os/pipe &opt flags): [reader writer], two core/streams over an anonymous pipe: pipe(2)
  ;; on POSIX (both ends close-on-exec), CreatePipe on Windows (both handles not inherited).
  ;; Janet makes both ends non-blocking unless :R or :W says otherwise, for its event loop;
  ;; here the descriptors are always blocking (the loop polls for readiness instead), which
  ;; is what :R and :W ask for, so the flags are only checked.
  (define-cfun ($os/pipe . opt) (0 1 (? keyword)) (sandbox-assert (logor sb-fs-write sb-fs-temp))
    (let ([fl (if (or (null? opt) (eq? (car opt) jnil)) "" (jkw-name (car opt)))])
      (for-each (lambda (c) (unless (memv c '(#\W #\R)) (jfail "unexpected flag ~a, expected one of \"WR\"" c)))
                (string->list fl))
      (if windows?
          (begin
            (load-kernel32!)
            (let-values ([(r w) (win-pipe! #t)])
              ((foreign-procedure "SetHandleInformation" (uptr unsigned-32 unsigned-32) int) w 1 0)
              (vector (make-jstream (handle-input-port r) #f) (make-jstream #f (handle-output-port w)))))
          (begin
            (load-libc!)
            (let-values ([(r w) (make-pipe!)])
              (vector (make-jstream (open-fd-input-port r (buffer-mode block)) #f)
                      (make-jstream #f (open-fd-output-port w (buffer-mode block)))))))))
  (define (posix-spawn argv has env dir redirects)
    (load-libc!)
    (let* ([close (foreign-procedure "close" (int) int)]
           [fa (foreign-alloc 512)]
           [parent-close '()]
           [streams '()])
      ((foreign-procedure "posix_spawn_file_actions_init" (void*) int) fa)
      (when dir ((foreign-procedure "posix_spawn_file_actions_addchdir_np" (void* string) int) fa dir))
      (let ([adddup2 (foreign-procedure "posix_spawn_file_actions_adddup2" (void* int int) int)])
        (for-each
          (lambda (key v target)
            (cond [(not v) (void)]
                  [(eq? v 'pipe)
                   (let-values ([(r w) (make-pipe!)])
                     (let-values ([(child mine) (if (fx= target 0) (values r w) (values w r))])
                       (adddup2 fa child target)
                       (set! parent-close (cons child parent-close))
                       (set! streams (cons (cons key (if (fx= target 0)
                                                         (make-jstream #f (open-fd-output-port mine (buffer-mode block)))
                                                         (make-jstream (open-fd-input-port mine (buffer-mode block)) #f)))
                                           streams))))]
                  [(eq? v 'out) (adddup2 fa 1 2)]   ; wherever its stdout went (os.c stderr_is_stdout)
                  [else (adddup2 fa (redirect-fd v) target)]))
          '("in" "out" "err") redirects '(0 1 2)))
      (flush-output-port (current-output-port))
      (flush-output-port (current-error-port))
      (let* ([cargv (c-string-array! argv)]
             [cenv (and (has #\e) env (c-string-array! (env-items env)))]
             [envp (or (and cenv (car cenv))
                       (if (foreign-entry? "_NSGetEnviron")
                           (foreign-ref 'void* ((foreign-procedure "_NSGetEnviron" () void*)) 0)
                           (foreign-ref 'void* (foreign-entry "environ") 0)))]
             [pidbuf (make-bytevector 8 0)]
             [prog (c-string! (car argv))]
             [rc ((if (has #\p)
                      (foreign-procedure "posix_spawnp" (u8* void* void* void* void* void*) int)
                      (foreign-procedure "posix_spawn" (u8* void* void* void* void* void*) int))
                  pidbuf prog fa 0 (car cargv) envp)])
        (foreign-free prog)
        (free-c-array! cargv)
        (when cenv (free-c-array! cenv))
        ((foreign-procedure "posix_spawn_file_actions_destroy" (void*) int) fa)
        (foreign-free fa)
        (for-each close parent-close)
        (unless (fx= rc 0)
          (for-each (lambda (s) ($ev/close (cdr s))) streams)
          (launch-fail argv ((foreign-procedure "strerror" (int) string) rc)))
        (let ([stream (lambda (k) (let ([e (assoc k streams)]) (if e (cdr e) jnil)))])
          (make-jproc (bytevector-s32-native-ref pidbuf 0) (stream "in") (stream "out") (stream "err")
                      #f #f (has #\x) #f)))))
  ;; waitpid, decoded as os.c: the exit status, or 128 + the signal that ended the process.
  (define (posix-wait pid)
    (let ([st (make-bytevector 4 0)] [waitpid (foreign-procedure "waitpid" (int u8* int) int)])
      (if current-fiber
          ;; WNOHANG (1): poll, so other tasks run while the process does.
          (await-poll (lambda () (let ([r (waitpid pid st 1)])
                                   (when (fx< r 0) (jfail "os/proc-wait: cannot wait for process ~a" pid))
                                   (fx= r pid))))
          (when (fx< (waitpid pid st 0) 0) (jfail "os/proc-wait: cannot wait for process ~a" pid)))
      (let ([s (bytevector-s32-native-ref st 0)])
        (if (fx= (fxand s #x7f) 0) (fxand (fxsrl s 8) #xff) (fx+ 128 (fxand s #x7f))))))
  (define ($os/proc-wait p)
    (unless (jproc? p) (jfail "bad slot #0, expected core/process, got ~a" ($describe p)))
    (when (jproc-waited? p) (jfail "cannot wait twice on a process"))
    (jproc-waited?-set! p #t)
    (flush-output-port (current-output-port))
    (let ([code (if (jproc-handle p) (win-wait p) (posix-wait (jproc-pid p)))])
      (jproc-code-set! p code)
      (check-exit 'os/proc-wait code (jproc-x? p))))
  ;; (os/proc-kill proc &opt wait? signal): SIGKILL unless a signal keyword is given.
  (define-cfun ($os/proc-kill p . opt) (1 3 proc)
    (when (jproc-code p) (jfail "cannot kill process that has already finished"))
    (let ([sig (if (and (pair? opt) (pair? (cdr opt)) (not (eq? jnil (cadr opt))) (begin (arg:keyword 2 (cadr opt)) #t))
                   (signal-number (cadr opt))
                   9)])
      (if windows?
          ((foreign-procedure "TerminateProcess" (uptr unsigned-32) int) (jproc-handle p) 1)
          (begin (load-libc!) ((foreign-procedure "kill" (int int) int) (jproc-pid p) sig))))
    (if (and (pair? opt) (jtruthy (car opt))) ($os/proc-wait p) p))
  (define ($os/proc-close p)
    (unless (jproc? p) (jfail "bad slot #0, expected core/process, got ~a" ($describe p)))
    (for-each (lambda (s) (when (jstream? s) ($ev/close s))) (list (jproc-in p) (jproc-out p) (jproc-err p)))
    (if (jproc-waited? p) jnil ($os/proc-wait p)))
  ;; (ev/read stream n &opt buf): up to n bytes (or :all to the end), appended to buf;
  ;; nil at end of stream.
  ;; A procedure reading up to n bytes from stream s (a pipe or a socket), as a bytevector
  ;; or the eof object, waiting for data without blocking other tasks.
  ;; deadline is #f or the (now) time after which the whole operation fails with "timeout".
  (define (stream-reader who s deadline)
    (cond [(jsock? s) (sock-check who s 'stream 'dgram) (lambda (n) (sock-recv s n deadline))]
          [else (stream-check who s)
                (let ([in (jstream-in s)])
                  (when (stream-closed? s) (jfail "stream is closed"))
                  (unless in (jfail "stream is not readable"))
                  (lambda (n) (read-when-ready in n deadline)))]))
  ;; The deadline for an optional timeout in seconds at index i of opt, as janet_addtimeout.
  (define (opt-deadline who opt i)
    (let ([t (if (fx> (length opt) i) (list-ref opt i) jnil)])
      (cond [(eq? t jnil) #f]
            [(real? t) (+ (now) (max t 0))]
            [else (jfail "~a: expected number for timeout, got ~a" who ($describe t))])))
  ;; Inside a task: waits until (ready?) holds, failing with "timeout" past the deadline.
  (define (await-ready ready? deadline)
    (when (and current-fiber
               (eq? 'timeout (await-poll (lambda () (cond [(ready?) #t]
                                                          [(and deadline (>= (now) deadline)) 'timeout]
                                                          [else #f])))))
      (jfail "timeout")))
  ;; (ev/read stream n &opt buf timeout): up to n bytes (or :all to the end), appended to buf;
  ;; nil at end of stream.
  (define-cfun ($ev/read s n . opt) (2 4 stream any (? buffer) (? number))
    (unless (and (jkw? n) (string=? (jkw-name n) "all")) (arg:nat 1 n))
    (let ([rd (stream-reader 'ev/read s (opt-deadline 'ev/read opt 1))] [buf (if (and (pair? opt) (jbuffer? (car opt))) (car opt) ($buffer/new 0))])
      (if (and (jkw? n) (string=? (jkw-name n) "all"))
          (let loop ()
            (let ([b (rd 65536)])
              (if (eof-object? b) buf (begin (jbuffer-append! buf b) (loop)))))
          (let ([b (rd n)])
            (if (eof-object? b) jnil (begin (jbuffer-append! buf b) buf))))))
  (define (read-when-ready in n deadline)
    (await-ready (lambda () (port-ready? in)) deadline)
    ;; Keep reading while more is ready, so a regular file gives n bytes or the rest of the
    ;; file, as read(2) does; a pipe gives what is available.
    (let* ([n (max n 1)] [buf (make-bytevector n)]
           [k (let loop ([k (get-bytevector-some! in buf 0 n)] [got 0])
                (cond [(eof-object? k) (if (fx= got 0) k got)]
                      [(and (fx< (fx+ got k) n) (port-ready? in))
                       (loop (get-bytevector-some! in buf (fx+ got k) (fx- n (fx+ got k))) (fx+ got k))]
                      [else (fx+ got k)]))])
      (cond [(eof-object? k) k]
            [(fx= k (bytevector-length buf)) buf]
            [else (let ([h (make-bytevector k)]) (bytevector-copy! buf 0 h 0 k) h)])))
  (define-cfun ($ev/chunk s n . opt) (2 4 stream nat (? buffer) (? number))
    (let ([rd (stream-reader 'ev/chunk s (opt-deadline 'ev/chunk opt 1))] [buf (if (and (pair? opt) (jbuffer? (car opt))) (car opt) ($buffer/new 0))])
      (let loop ([got 0])
        (if (fx>= got n) buf
            (let ([b (rd (fx- n got))])
              (if (eof-object? b)
                  (if (fx= got 0) jnil buf)
                  (begin (jbuffer-append! buf b) (loop (fx+ got (bytevector-length b))))))))))
  (define-cfun ($ev/write s data . opt) (2 3 stream any (? number))
    (if (jsock? s)
        (begin (sock-check 'ev/write s 'stream 'dgram) (sock-send s (bytes-of 1 data)) jnil)
        (begin
          (stream-check 'ev/write s)
          (let ([out (jstream-out s)])
            (when (stream-closed? s) (jfail "stream is closed"))
            (unless out (jfail "stream is not writable"))
            (put-bytevector out (bytes-of 1 data))
            (flush-output-port out)
            jnil))))
  ;; (ev/to-file stream): a core/file over the stream's own ports. Janet dups the descriptor;
  ;; here closing either closes both.
  (define ($ev/to-file s)
    (cond [(jstream? s) (make-jfile (jstream-in s) (jstream-out s))]
          [(jsock? s) (jfail "cannot make file from stream")]
          [else (jfail "bad slot #0, expected core/stream, got ~a" ($describe s))]))
  (define ($ev/close s)
    (if (jsock? s)
        (begin (when (jsock-fd s) (sock-close! (jsock-fd s)) (jsock-fd-set! s #f)) s)
        ($ev/close-stream s)))
  (define ($ev/close-stream s)
    (stream-check 'ev/close s)
    (when (jstream-in s) (close-port (jstream-in s)) (jstream-in-set! s #f))
    (when (jstream-out s) (close-port (jstream-out s)) (jstream-out-set! s #f))
    s)
  (define (stream-closed? s) (not (or (jstream-in s) (jstream-out s))))
  ;; (os/open path &opt flags mode), as os.c: a core/stream over a file. Reads of a regular
  ;; file are always ready, so they never suspend. POSIX opens with open(2) (O_NONBLOCK is
  ;; left off: readiness is polled instead); Windows maps the flags onto Chez file ports and
  ;; ignores mode, as Janet does. A stream that is neither readable nor writable (no :r, :w
  ;; (or :a on Windows), or :N / :V) keeps no descriptor: the file is opened for its side effects and closed.
  (define-cfun ($os/open path . opt) (1 3 string (? keyword))
    (let* ([p (jnative path)]
           [fl (if (or (null? opt) (eq? (car opt) jnil)) "r" (jkw-name (car opt)))]
           [mode (if (or (null? opt) (null? (cdr opt))) #o666 (unix-mode 2 (cadr opt)))]
           [has (lambda (c) (memv c (string->list fl)))]
           [rd (and (has #\r) #t)]
           [wr (and (or (has #\w) (and windows? (has #\a))) #t)]
           [usable (not (or (has #\N) (has #\V)))])
      ;; os.c os_open: each flag character, then the access mode it adds up to.
      (sandbox-assert (logor (if (has #\r) sb-fs-read 0)
                             (if (exists has (string->list "wact")) sb-fs-write 0)
                             (cond [(and rd (not wr)) sb-fs-read] [(and wr (not rd)) sb-fs-write]
                                   [else (logor sb-fs-read sb-fs-write)])))
      (let ([port (if windows? (open-windows p has rd wr) (open-posix p has mode))])
        (if (and usable (or rd wr))
            (make-jstream (and rd port) (and wr port))
            (begin (close-port port) (make-jstream #f #f))))))
  (define (open-posix p has mode)
    (load-libc!)
    (let* ([bits (lambda (linux mac) (if macos? mac linux))]
           [r (has #\r)] [w (has #\w)]
           [flags (fold-left
                   (lambda (acc e) (if (has (car e)) (logor acc (cdr e)) acc))
                   (logor (bits #o2000000 #x1000000) (cond [(and r (not w)) 0] [(and w (not r)) 1] [else 2]))
                   (list (cons #\c (bits #o100 #x200)) (cons #\e (bits #o200 #x800))
                         (cons #\t (bits #o1000 #x400)) (cons #\x (bits #o4010000 #x80))
                         (cons #\C (bits #o400 #x20000)) (cons #\a (bits #o2000 #x8))))]
           [fd ((open-proc) p flags mode)])
      (when (fx< fd 0)
        (jfail "~a" ((foreign-procedure "strerror" (int) string)
                     (foreign-ref 'int ((foreign-procedure (if macos? "__error" "__errno_location") () void*)) 0))))
      (cond [(and r (not w)) (open-fd-input-port fd (buffer-mode none))]
            [(and w (not r)) (open-fd-output-port fd (buffer-mode none))]
            [else (open-fd-input/output-port fd (buffer-mode none))])))
  (define (open-windows p has rd wr)
    (let* ([creat (+ (if (has #\c) 1 0) (if (has #\e) 2 0) (if (has #\t) 4 0))]
           [opts (case creat
                   [(0) (file-options no-create no-truncate)]
                   [(1) (file-options no-fail no-truncate)]
                   [(3) (file-options)]
                   [(5) (file-options no-fail)]
                   [(4) (file-options no-create)]
                   [else (jfail "invalid creation flags")])]
           [opts (if (has #\a) (enum-set-union opts (file-options append)) opts)])
      ;; Chez's messages differ from the C library's, which Janet reports: check the two
      ;; common cases first so the errors read the same on every platform.
      (when (and (fx= creat 3) (file-exists? p)) (jfail "File exists"))
      (when (and (not (has #\c)) (not (file-exists? p))) (jfail "No such file or directory"))
      (guard (c [#t (jfail "~a" (jerror-value c))])
        (cond [(and rd (not wr) (fx= creat 0)) (open-file-input-port p)]
              [(and rd wr) (open-file-input/output-port p opts (buffer-mode none))]
              [rd (open-file-input/output-port p opts (buffer-mode none))]
              [else (open-file-output-port p opts (buffer-mode none))]))))
  ;; Sockets, TCP, UDP and (on POSIX) Unix domain, on POSIX and Windows (Winsock). A socket
  ;; is a jsock: kind is stream (a connection), listen (a stream server) or dgram (UDP or a
  ;; datagram Unix socket). It is driven with recv and send directly rather than through Chez
  ;; ports, since Winsock sockets are not descriptors. Reads and accepts wait through the
  ;; poller, so they suspend only the current task, with an optional timeout; writes block.
  (define-record-type jsock (fields (mutable fd) kind) (nongenerative janet-socket))
  (define-record-type jaddr (fields bytes) (nongenerative janet-socket-address))
  (define macos? (let ([mt (symbol->string (machine-type))])
                   (and (>= (string-length mt) 3) (string=? "osx" (substring mt (- (string-length mt) 3) (string-length mt))))))
  (define net-ready #f)
  (define (net-init!)
    (load-libc!)
    (unless net-ready
      (when windows?
        (load-shared-object "ws2_32.dll")
        (unless (fx= 0 ((foreign-procedure "WSAStartup" (unsigned-short u8*) int) #x202 (make-bytevector 512 0)))
          (jfail "net: cannot start Winsock")))
      (set! net-ready #t)))
  ;; Socket handles are passed as uptr everywhere: a SOCKET on Windows, an int descriptor
  ;; (in the low half of the register) on POSIX.
  (define (sock-new fam type)
    (let ([s (if windows?
                 ((foreign-procedure "socket" (int int int) uptr) fam type 0)
                 ((foreign-procedure "socket" (int int int) int) fam type 0))])
      (and (not (eqv? s (if windows? #xFFFFFFFFFFFFFFFF -1))) (begin (no-sigpipe! s) s))))
  ;; A write to a closed peer raises an error and sends no SIGPIPE: MSG_NOSIGNAL (net.c), or
  ;; SO_NOSIGPIPE on macOS, which has no such flag.
  (define no-sigpipe (if (or windows? macos?) 0 #x4000))
  (define (no-sigpipe! fd) (when macos? (sock-setopt fd #xffff #x1022 1 4)))
  (define (sock-close! fd)
    (if windows? ((foreign-procedure "closesocket" (uptr) int) fd) ((foreign-procedure "close" (uptr) int) fd)))
  ;; net.c janet_get_sockettype: the type is slot 0 of net/socket and slot 2 elsewhere.
  (define (sock-type t who)
    (cond [(or (eq? t jnil) (and (jkw? t) (string=? (jkw-name t) "stream"))) 1]
          [(and (jkw? t) (string=? (jkw-name t) "datagram")) 2]
          [(jkw? t) (jfail "expected socket type as :stream or :datagram, got ~a" ($describe t))]
          [else (jfail "bad slot #~a, expected keyword, got ~a" (if (eq? who 'net/socket) 0 2) ($describe t))]))
  ;; janet_get_addrinfo takes the host with janet_getcstring from slot 0.
  (define (host-check host)
    (unless (string? host) (jfail "bad slot #0, expected string, got ~a" ($describe host)))
    (no-nuls host))
  ;; The addresses of host:port as (family . sockaddr bytes), from getaddrinfo.
  (define (resolve who host port passive type . family)
    (net-init!)
    (let* ([w (foreign-sizeof 'void*)] [hints (make-bytevector 64 0)] [res (make-bytevector 8 0)]
           [h (if (eq? host jnil) #f (c-string! (to-string host)))]
           [pt (if (eq? port jnil) #f (c-string! (to-string port)))])
      (bytevector-s32-native-set! hints 0 (if passive 1 0))  ; ai_flags: AI_PASSIVE
      (bytevector-s32-native-set! hints 8 type)              ; ai_socktype
      (when (pair? family) (bytevector-s32-native-set! hints 4 (car family)))  ; ai_family
      (let ([rc ((foreign-procedure "getaddrinfo" (uptr uptr u8* u8*) int) (or h 0) (or pt 0) hints res)])
        (when h (foreign-free h)) (when pt (foreign-free pt))
        (unless (fx= rc 0)
          (jfail "could not get address info: ~a"
                 (if windows? rc ((foreign-procedure "gai_strerror" (int) string) rc))))
        ;; struct addrinfo: four ints and the address length, then ai_addr and ai_canonname in
        ;; an order that differs (Linux has ai_addr first), then ai_next.
        (let ([head (bytevector-u64-native-ref res 0)]
              [addr-off (if (or windows? macos?) (+ 16 w w) (+ 16 w))])
          (let loop ([ai head] [acc '()])
            (if (= ai 0)
                (begin ((foreign-procedure "freeaddrinfo" (uptr) void) head) (reverse acc))
                (let* ([len (foreign-ref 'unsigned-32 ai 16)] [p (foreign-ref 'uptr ai addr-off)]
                       [b (make-bytevector len)])
                  (do ([i 0 (fx+ i 1)]) ((fx= i len)) (bytevector-u8-set! b i (foreign-ref 'unsigned-8 p i)))
                  (loop (foreign-ref 'uptr ai (+ 16 w w w)) (cons (cons (foreign-ref 'int ai 4) b) acc)))))))))
  ;; A socket of the given type for the first address where (f fd sockaddr) returns 0.
  ;; janet_ev_lasterr: the text of the last socket error, strerror(errno) on POSIX and
  ;; FormatMessage(GetLastError()) on Windows. Read right after the failing call.
  (define (sock-lasterr) (if windows? (win-last-error-string) (last-errno-string)))
  ;; The message Janet's net.c raises when step (bind-out, bind, listen or connect) failed.
  (define (sock-step-message step)
    (let ([e (sock-lasterr)])
      (case step
        [(bind-out) (format "could not bind outgoing address: ~a" e)]
        [(bind) (format "could not bind socket: ~a" e)]
        [(listen) (format "could not listen on file descriptor: ~a" e)]
        [else (format "could not connect socket: ~a" e)])))
  ;; A socket on the first address of host:port on which (f fd sockaddr) returned 0; f
  ;; otherwise returns the failed step. As in Janet, a server that binds no address raises
  ;; "could not bind to any sockets", and listen and outgoing-bind failures raise at once.
  (define (open-socket who host port passive type f)
    (host-check host)
    (let loop ([as (resolve who host port passive type)] [msg #f])
      (when (null? as)
        (cond [passive (jfail "could not bind to any sockets")]
              [msg (jfail "~a" msg)]
              [else (jfail "~a: could not connect ~a:~a" who (to-string host) (to-string port))]))
      (let ([fd (sock-new (car (car as)) type)])
        (if (not fd)
            (loop (cdr as) msg)
            (let ([step (f fd (cdr (car as)))])
              (if (eqv? step 0)
                  (begin (unless windows? (set-cloexec! fd)) fd)
                  (let ([m (sock-step-message step)])
                    (sock-close! fd)
                    (if (memq step '(listen bind-out)) (jfail "~a" m) (loop (cdr as) m)))))))))
  ;; A sockaddr_un for (net/connect :unix path): AF_UNIX is 1 everywhere. Linux has a 16-bit
  ;; sun_family and a 108-byte sun_path, and a leading @ names an abstract socket (address
  ;; cut to the path's length); macOS has sun_len and an 8-bit sun_family, then 104 bytes.
  ;; Janet has no Unix sockets on Windows, and neither does this.
  (define (unix-sockaddr who path)
    (when windows? (jfail "~a: unix domain sockets are not supported on Windows" who))
    (net-init!)
    (let* ([p (string->utf8 (to-string path))] [max-path (if macos? 104 108)]
           [n (min (bytevector-length p) (fx- max-path 1))]
           [abstract? (and (not macos?) (fx> n 0) (fx= (bytevector-u8-ref p 0) 64))]
           [sa (make-bytevector (if abstract? (fx+ 2 (min (bytevector-length p) max-path)) (fx+ 2 max-path)) 0)])
      (if macos?
          (begin (bytevector-u8-set! sa 0 (bytevector-length sa)) (bytevector-u8-set! sa 1 1))
          (bytevector-u16-native-set! sa 0 1))
      (bytevector-copy! p 0 sa 2 (if abstract? (fx- (bytevector-length sa) 2) n))
      (when abstract? (bytevector-u8-set! sa 2 0))
      sa))
  (define (unix-host? host) (and (jkw? host) (string=? (jkw-name host) "unix")))
  ;; A Unix socket of the given type on which (f fd sockaddr) returned 0.
  (define (open-unix-socket who path type f)
    (let* ([sa (unix-sockaddr who path)] [fd (sock-new 1 type)])
      (unless fd (jfail "could not create socket"))
      (let ([step (f fd sa)])
        (unless (eqv? step 0)
          (let ([m (sock-step-message step)]) (sock-close! fd) (jfail "~a" m))))
      ((foreign-procedure "fcntl" (uptr int int) int) fd 2 1)
      fd))
  (define (sock-connect fd sa)
    (if (fx= 0 ((foreign-procedure "connect" (uptr u8* int) int) fd sa (bytevector-length sa))) 0 'connect))
  (define (sock-bind fd sa) ((foreign-procedure "bind" (uptr u8* int) int) fd sa (bytevector-length sa)))
  ;; (net/connect host port &opt type bindhost bindport)
  (define-cfun ($net/connect host port . opt) (2 5) (sandbox-assert sb-net-connect)
    (let* ([type (sock-type (if (pair? opt) (car opt) jnil) 'net/connect)]
           [_ (unless (unix-host? host) (host-check host))]
           [bhost (if (fx>= (length opt) 2) (cadr opt) jnil)]
           [bport (if (fx>= (length opt) 3) (caddr opt) jnil)]
           [bind-to (and (not (and (eq? bhost jnil) (eq? bport jnil)))
                         (if (unix-host? host)
                             (jfail "bindhost not supported for unix domain sockets")
                             (cdr (car (resolve 'net/connect bhost bport #t type)))))])
      (make-jsock (if (unix-host? host)
                      (open-unix-socket 'net/connect port type sock-connect)
                      (open-socket 'net/connect host port #f type
                                   (lambda (fd sa)
                                     (if (and bind-to (not (fx= 0 (sock-bind fd bind-to)))) 'bind-out (sock-connect fd sa)))))
                  (if (fx= type 1) 'stream 'dgram))))
  ;; (net/socket &opt type family): an unbound socket. AF_INET is 2 everywhere; AF_INET6 is
  ;; 10 on Linux, 30 on macOS and 23 on Windows; AF_UNSPEC (0) takes getaddrinfo's first.
  (define-cfun ($net/socket . opt) (0 2) (sandbox-assert sb-net-connect)
    (let* ([type (sock-type (if (pair? opt) (car opt) jnil) 'net/socket)]
           [f (if (fx>= (length opt) 2) (cadr opt) jnil)]
           [family (cond [(eq? f jnil) 0]
                         [(and (jkw? f) (string=? (jkw-name f) "ipv4")) 2]
                         [(and (jkw? f) (string=? (jkw-name f) "ipv6")) (cond [windows? 23] [macos? 30] [else 10])]
                         [else (jfail "expected address family :ipv4 or :ipv6, got ~a" ($describe f))])])
      (let loop ([as (resolve 'net/socket jnil "0" #f type family)])
        (when (null? as) (jfail "could not create socket"))
        (let ([fd (sock-new (car (car as)) type)])
          (cond [fd (unless windows? (set-cloexec! fd)) (make-jsock fd (if (fx= type 1) 'stream 'dgram))]
                [else (loop (cdr as))])))))
  ;; (net/listen host port &opt type no-reuse)
  (define-cfun ($net/listen host port . opt) (2 4) (sandbox-assert sb-net-listen)
    (let ([type (sock-type (if (pair? opt) (car opt) jnil) 'net/listen)]
          [no-reuse (and (fx>= (length opt) 2) (jtruthy (cadr opt)))])
      (define (bind-listen fd sa)
        (unless (or no-reuse windows?) (sock-setopt fd sol-socket so-reuseaddr 1 4))
        (cond [(not (fx= 0 (sock-bind fd sa))) 'bind]
              [(fx= type 2) 0]
              [(fx= 0 ((foreign-procedure "listen" (uptr int) int) fd 1024)) 0]
              [else 'listen]))
      (make-jsock (if (unix-host? host)
                      (open-unix-socket 'net/listen port type bind-listen)
                      (open-socket 'net/listen host port #t type bind-listen))
                  (if (fx= type 1) 'listen 'dgram))))
  ;; Socket option levels and names. Linux numbers differ from the BSD ones that macOS and
  ;; Winsock share: SOL_SOCKET 1 / #xffff, SO_REUSEADDR 2 / 4, SO_KEEPALIVE 9 / 8,
  ;; SO_BROADCAST 6 / #x20, IP_MULTICAST_TTL 33 / 10. IPPROTO_IP 0, IPPROTO_TCP 6 and
  ;; TCP_NODELAY 1 are the same everywhere.
  (define bsd-numbers? (or windows? macos?))
  (define sol-socket (if bsd-numbers? #xffff 1))
  (define so-reuseaddr (if bsd-numbers? 4 2))
  (define so-keepalive (if bsd-numbers? 8 9))
  (define so-broadcast (if bsd-numbers? #x20 6))
  (define ip-multicast-ttl (if bsd-numbers? 10 33))
  ;; setsockopt with an integer value of size bytes (4, or 1 for macOS's IP_MULTICAST_TTL).
  (define (sock-setopt fd level name v size)
    (let ([b (make-bytevector 4 0)])
      (if (fx= size 1) (bytevector-u8-set! b 0 v) (bytevector-s32-native-set! b 0 v))
      ((foreign-procedure "setsockopt" (uptr int int u8* int) int) fd level name b size)))
  ;; Multicast and IPv6 options. Linux: IP_ADD/DROP_MEMBERSHIP 35/36, IPPROTO_IPV6 41,
  ;; IPV6_JOIN/LEAVE_GROUP 20/21, IPV6_MULTICAST_HOPS 18, IPV6_UNICAST_HOPS 16. macOS and
  ;; Winsock: 12/13, 41, 12/13, 10, 4.
  (define ip-add-membership (if bsd-numbers? 12 35))
  (define ip-drop-membership (if bsd-numbers? 13 36))
  (define ipv6-join-group (if bsd-numbers? 12 20))
  (define ipv6-leave-group (if bsd-numbers? 13 21))
  (define ipv6-multicast-hops (if bsd-numbers? 10 18))
  (define ipv6-unicast-hops (if bsd-numbers? 4 16))
  (define (sock-inet-pton af str dst)
    ((foreign-procedure "inet_pton" (int u8* u8*) int) af str dst))
  (define (sock-setopt-bytes fd level name b)
    ((foreign-procedure "setsockopt" (uptr int int u8* int) int) fd level name b (bytevector-length b)))
  ;; An ip_mreq (group, INADDR_ANY) or ipv6_mreq (group, interface 0). As in Janet, an
  ;; unparsable address leaves the group zero and setsockopt reports the error.
  (define (sock-mreq v6? addr)
    (let ([b (make-bytevector (if v6? 20 8) 0)]
          [c (string->utf8 (string-append addr "\x0;"))])
      (sock-inet-pton (if v6? (cond [windows? 23] [macos? 30] [else 10]) 2) c b)
      b))
  ;; janet_getabstract then janet_stream_flags (ev.c), whose "bad stream" text names the flags
  ;; the caller requires.
  (define (sock-check who s . kinds)
    (define (bad)
      (jfail "bad stream, expected ~a"
             (case who
               [(net/accept net/accept-loop) "server socket"]
               [(net/recv-from net/send-to) "datagram socket"]
               [(net/read net/chunk) "readable socket"]
               [(net/write) "writable socket"]
               [(ev/read ev/chunk) "readable stream"]
               [(ev/write) "writable stream"]
               [else "socket"])))
    (cond [(jsock? s) (unless (jsock-fd s) (jfail "stream is closed"))
                      (unless (memq (jsock-kind s) kinds) (bad))]
          [(jstream? s) (bad)]
          [else (jfail "bad slot #0, expected core/stream, got ~a" ($describe s))]))
  (define (sock-readable? fd)
    (if windows?
        (let ([p (make-bytevector 16 0)])
          (bytevector-u64-native-set! p 0 fd)
          (bytevector-u16-native-set! p 8 #x100)  ; POLLRDNORM
          (fx> ((foreign-procedure "WSAPoll" (u8* unsigned-long int) int) p 1 0) 0))
        (let ([p (make-bytevector 8 0)])
          (bytevector-s32-native-set! p 0 fd)
          (bytevector-u16-native-set! p 4 1)  ; POLLIN
          (fx> ((foreign-procedure "poll" (u8* unsigned-long int) int) p 1 0) 0))))
  ;; Waits, in a task, until s is readable or closed; #t if it is still open.
  (define (sock-wait s deadline)
    (await-ready (lambda () (or (not (jsock-fd s)) (sock-readable? (jsock-fd s)))) deadline)
    (and (jsock-fd s) #t))
  ;; Up to n bytes as a bytevector, or the eof object at the end of the stream.
  (define (sock-recv s n deadline)
    (if (not (sock-wait s deadline)) (eof-object)
        (let* ([b (make-bytevector (max n 1))]
               [k ((foreign-procedure "recv" (uptr u8* int int) int) (jsock-fd s) b (max n 1) 0)])
          (cond [(fx< k 0) (jfail "~a" (sock-lasterr))]
                [(fx= k 0) (eof-object)]
                [(fx= k (bytevector-length b)) b]
                [else (let ([h (make-bytevector k)]) (bytevector-copy! b 0 h 0 k) h)]))))
  (define (sock-send s b)
    (let loop ([b b])
      (let ([k ((foreign-procedure "send" (uptr u8* int int) int) (jsock-fd s) b (bytevector-length b) no-sigpipe)])
        (cond [(fx< k 0) (jfail "~a" (sock-lasterr))]
              [(fx< k (bytevector-length b))
               (let ([r (make-bytevector (fx- (bytevector-length b) k))])
                 (bytevector-copy! b k r 0 (bytevector-length r)) (loop r))]))))
  ;; (net/accept server &opt timeout): the next connection, or nil once the server is closed.
  (define-cfun ($net/accept l . opt) (1 2 stream (? number))
    (sock-check 'net/accept l 'listen)
    (if (not (sock-wait l (opt-deadline 'net/accept opt 0))) jnil
        (let ([c (if windows?
                     ((foreign-procedure "accept" (uptr uptr uptr) uptr) (jsock-fd l) 0 0)
                     ((foreign-procedure "accept" (uptr uptr uptr) int) (jsock-fd l) 0 0))])
          (when (eqv? c (if windows? #xFFFFFFFFFFFFFFFF -1)) (jfail "~a" (sock-lasterr)))
          (unless windows? (set-cloexec! c) (no-sigpipe! c))
          (make-jsock c 'stream))))
  (define ($net/accept-loop l handler)
    (let loop ()
      (let ([c ($net/accept l)])
        (unless (eq? c jnil) ($ev/go (lambda () (handler c))) (loop)))))
  ;; (net/server host port &opt handler type no-reuse)
  (define $net/server
    (case-lambda
      [(host port) ($net/server host port jnil jnil jnil)]
      [(host port handler) ($net/server host port handler jnil jnil)]
      [(host port handler type) ($net/server host port handler type jnil)]
      [(host port handler type no-reuse)
       (let ([l ($net/listen host port type no-reuse)])
         (unless (eq? handler jnil)
           (when (eq? (jsock-kind l) 'dgram) (jfail "handler not supported for :datagram servers"))
           ($ev/go (lambda () ($net/accept-loop l handler)))
           ;; As boot.janet: let the accept loop start before returning, so closing the
           ;; server at once does not make the handler task report an error.
           ($ev/sleep 0))
         l)]))
  ;; (net/address host port &opt type multi)
  (define-cfun ($net/address host port . opt) (2 4) (sandbox-assert sb-net-connect)
    (let* ([type (sock-type (if (pair? opt) (car opt) jnil) 'net/address)]
           [as (if (unix-host? host)
                   (list (make-jaddr (unix-sockaddr 'net/address port)))
                   (begin (host-check host)
                          (map (lambda (a) (make-jaddr (cdr a))) (resolve 'net/address host port #t type))))])
      (if (and (fx>= (length opt) 2) (jtruthy (cadr opt))) (list->jarray as) (car as))))
  ;; [host port] of a sockaddr, numerically, as net/address-unpack.
  ;; A Unix address unpacks to [path], as janet_so_getname: an abstract name gets its @ back,
  ;; and an unnamed socket (no path bytes) reads as "@" there too.
  (define (unix-sockaddr? sa)
    (and (not windows?) (fx>= (bytevector-length sa) 2)
         (fx= 1 (if macos? (bytevector-u8-ref sa 1) (bytevector-u16-native-ref sa 0)))))
  (define (unix-unpack sa)
    (let* ([n (fx- (bytevector-length sa) 2)]
           [at (lambda (i) (if (fx< i n) (bytevector-u8-ref sa (fx+ 2 i)) 0))]
           [abstract? (fx= 0 (at 0))])
      (let loop ([i (if abstract? 1 0)] [acc (if abstract? '(64) '())])
        (if (or (fx>= i n) (fx= 0 (at i)))
            (vector (from-native (utf8->string (u8-list->bytevector (reverse acc)))))
            (loop (fx+ i 1) (cons (at i) acc))))))
  ;; janet_so_getname: an address too short to hold sa_family (an unbound unix sender) is
  ;; an unknown family.
  (define (sockaddr-unpack sa)
    (when (fx< (bytevector-length sa) 2) (jfail "unknown address family"))
    (if (unix-sockaddr? sa) (unix-unpack sa) (inet-unpack sa)))
  (define (inet-unpack sa)
    (let ([h (make-bytevector 1025 0)] [sv (make-bytevector 32 0)])
      (unless (fx= 0 ((foreign-procedure "getnameinfo" (u8* int u8* int u8* int int) int)
                      sa (bytevector-length sa) h 1025 sv 32 (if (or windows? macos?) 10 3)))
        (jfail "net: cannot unpack address"))
      (let ([cstr (lambda (b) (let loop ([i 0]) (if (fx= 0 (bytevector-u8-ref b i)) (from-native (utf8->string (let ([r (make-bytevector i)]) (bytevector-copy! b 0 r 0 i) r))) (loop (fx+ i 1)))))])
        (vector (cstr h) (string->number (cstr sv))))))
  (define-getter (address x) "core/socket-address" (jaddr? x))
  (define-cfun ($net/address-unpack a) (1 1 address)
    (sockaddr-unpack (jaddr-bytes a)))
  (define (sock-name who s f)
    (sock-check who s 'stream 'listen 'dgram)
    (let ([sa (make-bytevector 128 0)] [len (make-bytevector 4 0)])
      (bytevector-s32-native-set! len 0 128)
      (unless (fx= 0 ((foreign-procedure f (uptr u8* u8*) int) (jsock-fd s) sa len))
        (jfail "Failed to get ~a on ~a: ~a" (substring (symbol->string who) 4 (string-length (symbol->string who))) ($describe s) (sock-lasterr)))
      (let ([r (make-bytevector (bytevector-s32-native-ref len 0))])
        (bytevector-copy! sa 0 r 0 (bytevector-length r))
        (sockaddr-unpack r))))
  (define ($net/localname s) (sock-name 'net/localname s "getsockname"))
  (define ($net/peername s) (sock-name 'net/peername s "getpeername"))
  ;; (net/recv-from stream nbytes buf): appends a datagram to buf and returns its sender.
  (define-cfun ($net/recv-from s n buf . opt) (3 4 stream nat buffer (? number))
    (sock-check 'net/recv-from s 'dgram)
    (sock-wait s (opt-deadline 'net/recv-from opt 0))
    (let ([b (make-bytevector (max n 1))] [sa (make-bytevector 128 0)] [len (make-bytevector 4 0)])
      (bytevector-s32-native-set! len 0 128)
      (let ([k ((foreign-procedure "recvfrom" (uptr u8* int int u8* u8*) int) (jsock-fd s) b (max n 1) 0 sa len)])
        (when (fx< k 0) (jfail "~a" (sock-lasterr)))
        (let ([r (make-bytevector k)] [a (make-bytevector (bytevector-s32-native-ref len 0))])
          (bytevector-copy! b 0 r 0 k) (bytevector-copy! sa 0 a 0 (bytevector-length a))
          (jbuffer-append! buf r)
          (make-jaddr a)))))
  ;; (net/send-to stream dest data)
  (define-cfun ($net/send-to s dest data . opt) (3 4 stream address any (? number))
    (sock-check 'net/send-to s 'dgram)
    (let* ([b (bytes-of 2 data)] [a (jaddr-bytes dest)]
           [k ((foreign-procedure "sendto" (uptr u8* int int u8* int) int) (jsock-fd s) b (bytevector-length b) no-sigpipe a (bytevector-length a))])
      (when (fx< k 0) (jfail "~a" (sock-lasterr)))
      s))
  (define-cfun ($net/read s n . opt) (2 4 stream any (? buffer) (? number)) (sock-check 'net/read s 'stream 'dgram) (apply $ev/read s n opt))
  (define-cfun ($net/chunk s n . opt) (2 4 stream nat (? buffer) (? number)) (sock-check 'net/chunk s 'stream 'dgram) (apply $ev/chunk s n opt))
  (define-cfun ($net/write s data . opt) (2 3 stream any (? number)) (sock-check 'net/write s 'stream 'dgram) ($ev/write s data))
  (define ($net/close s) ($ev/close s))
  ;; (net/shutdown stream &opt mode): SHUT_RD/WR/RDWR are 0/1/2, as SD_RECEIVE/SEND/BOTH.
  (define-cfun ($net/shutdown s . opt) (1 2 stream keyword)
    (sock-check 'net/shutdown s 'stream 'listen 'dgram)
    (let* ([m (if (pair? opt) (car opt) ($kw "rw"))]
           [how (cond [(string=? (jkw-name m) "rw") 2]
                      [(string=? (jkw-name m) "r") 0]
                      [(string=? (jkw-name m) "w") 1]
                      [else (jfail "unexpected keyword ~a" ($describe m))])])
      (unless (fx= 0 ((foreign-procedure "shutdown" (uptr int) int) (jsock-fd s) how))
        (jfail "could not shutdown socket: ~a" (sock-lasterr)))
      s))
  ;; (net/setsockopt stream option val): Janet's list (net.c sockopt_type_list).
  ;; It counts its arguments with janet_arity, unlike other functions of a fixed number.
  (define-cfun ($net/setsockopt . args) (3 #f)
    (unless (null? (cdddr args)) (jfail "arity mismatch, expected at most 3, got ~a" (length args)))
    (apply set-socket-option args))
  (define-cfun (set-socket-option s opt v) (3 3 stream keyword)
    (sock-check 'net/setsockopt s 'stream 'listen 'dgram)
    (let* ([name (jkw-name opt)]
           [bool (lambda () (cond [(eq? v #t) 1] [(eq? v #f) 0]
                                  [else (jfail "bad slot #2, expected boolean, got ~a" ($describe v))]))]
           [r (cond [(string=? name "so-broadcast") (sock-setopt (jsock-fd s) sol-socket so-broadcast (bool) 4)]
                    [(string=? name "so-reuseaddr") (sock-setopt (jsock-fd s) sol-socket so-reuseaddr (bool) 4)]
                    [(string=? name "so-keepalive") (sock-setopt (jsock-fd s) sol-socket so-keepalive (bool) 4)]
                    [(string=? name "ip-multicast-ttl")
                     (sock-setopt (jsock-fd s) 0 ip-multicast-ttl (int32-arg 2 v) (if macos? 1 4))]
                    [(member name '("ip-add-membership" "ip-drop-membership" "ipv6-join-group" "ipv6-leave-group"))
                     (unless (string? v) (jfail "bad slot #2, expected string, got ~a" ($describe v)))
                     (let ([v6? (char=? (string-ref name 2) #\v)])
                       (sock-setopt-bytes (jsock-fd s) (if v6? 41 0)
                                          (cond [(string=? name "ip-add-membership") ip-add-membership]
                                                [(string=? name "ip-drop-membership") ip-drop-membership]
                                                [(string=? name "ipv6-join-group") ipv6-join-group]
                                                [else ipv6-leave-group])
                                          (sock-mreq v6? v)))]
                    [(member name '("ipv6-multicast-hops" "ipv6-unicast-hops"))
                     (sock-setopt (jsock-fd s) 41 (if (string=? name "ipv6-unicast-hops") ipv6-unicast-hops ipv6-multicast-hops) (int32-arg 2 v) 4)]
                    [else (jfail "unknown socket option ~a" ($describe opt))])])
      (unless (fx= r 0) (jfail "setsockopt(~a): ~a" ($describe opt) (sock-lasterr)))
      jnil))
  ;; (net/flush stream): toggles TCP_NODELAY on and off to push out buffered data, as Janet
  ;; (errors are ignored there, so a non-TCP socket is fine).
  (define ($net/flush s)
    (sock-check 'net/flush s 'stream 'dgram)
    (sock-setopt (jsock-fd s) 6 1 1 4)
    (sock-setopt (jsock-fd s) 6 1 0 4)
    s)
  ;; Methods and fields of the abstract types, as janet_proc_get and the stream methods.
  ;; The names of an abstract type's methods in the order of its C table, #f for one without.
  (define (abstract-methods x)
    (cond [(jint? x) (map car (if (eq? (jint-kind x) 's64) s64-methods u64-methods))]
          [(jparser? x) '("byte" "clone" "consume" "eof" "error" "flush" "has-more" "insert" "produce" "state" "status" "where")]
          [(jrng? x) '("uniform" "int" "buffer")]
          [(jproc? x) '("wait" "kill" "close" "in" "out" "err")]
          [(jstream? x) '("close" "read" "chunk" "write")]
          [(jsock? x) '("chunk" "close" "read" "write" "flush" "accept" "accept-loop" "send-to" "recv-from"
                        "evread" "evchunk" "evwrite" "shutdown" "setsockopt")]
          [(jfile? x) '("close" "flush" "read" "seek" "tell" "write")]
          [(or (jchan? x) (jtchan? x)) '("select" "rselect" "count" "take" "give" "capacity" "full" "close")]
          [(jpeg? x) '("match" "find" "find-all" "replace" "replace-all")]
          [else #f]))
  (define (abstract-get x k)
    (let ([name (and (jkw? k) (jkw-name k))])
      (cond [(not name) jnil]
            [(jint? x) (or (int-method x name) jnil)]
            [(jparser? x) (parser-method name)]
            [(jrng? x)
             (cond [(string=? name "uniform") $math/rng-uniform] [(string=? name "int") $math/rng-int]
                   [(string=? name "buffer") $math/rng-buffer] [else jnil])]
            [(jproc? x)
             (cond [(string=? name "in") (jproc-in x)] [(string=? name "out") (jproc-out x)]
                   [(string=? name "err") (jproc-err x)] [(string=? name "pid") (jproc-pid x)]
                   [(string=? name "return-code") (or (jproc-code x) jnil)]
                   [(string=? name "wait") $os/proc-wait] [(string=? name "kill") $os/proc-kill]
                   [(string=? name "close") $os/proc-close] [else jnil])]
            [(jstream? x)
             (cond [(string=? name "read") $ev/read] [(string=? name "chunk") $ev/chunk]
                   [(string=? name "write") $ev/write] [(string=? name "close") $ev/close] [else jnil])]
            [(jsock? x)
             (cond [(string=? name "read") $net/read] [(string=? name "chunk") $net/chunk]
                   [(string=? name "write") $net/write] [(string=? name "close") $ev/close]
                   [(string=? name "accept") $net/accept] [(string=? name "accept-loop") $net/accept-loop]
                   [(string=? name "evread") $ev/read] [(string=? name "evchunk") $ev/chunk] [(string=? name "evwrite") $ev/write]
                   [(string=? name "recv-from") $net/recv-from]
                   [(string=? name "send-to") $net/send-to] [(string=? name "localname") $net/localname]
                   [(string=? name "peername") $net/peername] [(string=? name "shutdown") $net/shutdown]
                   [(string=? name "setsockopt") $net/setsockopt] [(string=? name "flush") $net/flush] [else jnil])]
            [(jfile? x)
             (cond [(string=? name "read") $file/read] [(string=? name "write") $file/write]
                   [(string=? name "seek") $file/seek] [(string=? name "tell") $file/tell]
                   [(string=? name "flush") $file/flush] [(string=? name "close") $file/close] [else jnil])]
            [(or (jchan? x) (jtchan? x))
             ;; ev.c ev_chanat_methods.
             (cond [(string=? name "select") $ev/select] [(string=? name "rselect") $ev/rselect]
                   [(string=? name "count") $ev/count] [(string=? name "take") $ev/take]
                   [(string=? name "give") $ev/give] [(string=? name "capacity") $ev/capacity]
                   [(string=? name "full") $ev/full] [(string=? name "close") $ev/chan-close] [else jnil])]
            [(jpeg? x)
             (cond [(string=? name "match") $peg/match] [(string=? name "find") $peg/find]
                   [(string=? name "find-all") $peg/find-all] [(string=? name "replace") $peg/replace]
                   [(string=? name "replace-all") $peg/replace-all] [else jnil])]
            [else jnil])))
  (define ($os/environ) (sandbox-assert sb-env)
    (let* ([lines (environ-lines)] [t (sized-table (length lines))])
      (for-each (lambda (line)
                  (let ([i (let loop ([i 0]) (cond [(= i (string-length line)) #f] [(char=? (string-ref line i) #\=) i] [else (loop (+ i 1))]))])
                    (when (and i (> i 0)) (tset! t (from-native (substring line 0 i)) (from-native (substring line (+ i 1) (string-length line)))))))
                lines)
      t))
  (define (environ-lines)
    (let-values ([(to-stdin from-stdout from-stderr pid)
                  (open-process-ports (if windows? "set" "env") (buffer-mode block) (native-transcoder))])
      (close-port to-stdin)
      (let loop ([acc '()])
        (let ([l (get-line from-stdout)])
          (if (eof-object? l) (begin (close-port from-stdout) (close-port from-stderr) (reverse acc))
              (loop (cons (let ([n (string-length l)]) (if (and (> n 0) (char=? (string-ref l (- n 1)) #\return)) (substring l 0 (- n 1)) l)) acc)))))))
  (define (string-search s sub)
    (let ([n (string-length s)] [m (string-length sub)])
      (let loop ([i 0]) (cond [(> (+ i m) n) #f] [(string=? (substring s i (+ i m)) sub) #t] [else (loop (+ i 1))]))))

  ;; Janet number syntax: decimal, 0x hex, 16rFF radix, underscores; nil when not a number.
  ;; corelib.c scan-number: janet_scan_number_base on the bytes, with an optional base that
  ;; replaces the radix prefix.
  (define-cfun ($scan-number x . opt) (1 2 bytes (? int))
    (let ([base (if (or (null? opt) (eq? (car opt) jnil)) 0 (int32-arg 1 (car opt)))])
      (unless (or (= base 0) (<= 2 base 36)) (jfail "expected base between 2 and 36, got ~a" base))
      (or (janet-scan-number (string-of 0 x) base) jnil)))
  (define ($keyword . xs) ($kw (apply string-append (map to-string xs))))
  (define ($symbol . xs) (string->symbol (apply string-append (map to-string xs))))

  ;; ---- PEG ------------------------------------------------------------------------
  ;; An interpreter over Janet's PEG grammar, matching UTF-8 bytes. A pattern is a string,
  ;; an integer, a keyword (a rule of the enclosing grammar or a built-in class), true/false,
  ;; a struct (a grammar whose :main is the entry), a bracket tuple (a sequence) or an
  ;; operator form. Captures go on a stack that is cut back whenever a branch fails, and
  ;; tagged captures are remembered for backref and backmatch.
  (define-record-type jpeg (fields pattern (mutable matcher)) (sealed #t) (nongenerative janet-peg))
  ;; boot.janet's default-peg-grammar, in its order.
  (define $default-peg-grammar
    (let ([g (new-table)] [classes '("a" "d" "h" "s" "w")])
      (define (each-class suffix form)
        (for-each (lambda (c) (tset! g ($kw (string-append c suffix)) (form ($kw c)))) classes))
      (for-each (lambda (c p) (tset! g ($kw c) p)) classes
        '((range "az" "AZ") (range "09") (range "09" "af" "AF") (set " \t\r\n\x0;\f\v") (range "az" "AZ" "09")))
      (for-each (lambda (c) (tset! g ($kw (string-upcase c)) `(if-not ,($kw c) 1))) classes)
      (let ([both (lambda (suffix op) (each-class suffix (lambda (k) (list op k)))
                    (for-each (lambda (c) (let ([k (string-upcase c)]) (tset! g ($kw (string-append k suffix)) (list op ($kw k))))) classes))])
        (both "+" 'some)
        (both "*" 'any))
      g))
  (define root-grammar (tset! $root-env ($kw "peg-grammar") $default-peg-grammar))
  ;; compile_peg: the rules (dyn :peg-grammar) names, when it is a table.
  (define (peg-defaults) (let ([g ($dyn ($kw "peg-grammar"))]) (if (table? g) g #f)))
  (define (default-rule defaults k) (if defaults (table-lookup defaults k #f) #f))
  (define (peg-pattern x) (if (jpeg? x) (jpeg-pattern x) x))
  (define-cfun ($peg/compile p) (1 1) (make-jpeg p (peg-compile p)))
  ;; Compilation turns a pattern into a matcher, (lambda (st i) ...) -> end index or #f, built
  ;; once from closures. Every matcher of one match shares a state: the input (a text, see "byte
  ;; texts": a buffer is matched in place, as in Janet) and its length end, the current end of text
  ;; n (sub, til and split narrow it), the capture stack, the tagged captures and, once line or
  ;; column was asked for, the positions of the newlines.
  ;; As in Janet, the tag stack records every capture (untagged ones under nil) but only when
  ;; the pattern uses backref or backmatch. outer holds the capture stacks that collecting set
  ;; aside, newest first, each with the mode it opened ('acc, 'normal or 'inherit), so that
  ;; (debug) can show the whole stack and accumulate buffer as Janet does.
  (define-record-type pst (fields text end (mutable n) (mutable caps) (mutable tags) args backref? tagnums (mutable outer) (mutable newlines)) (sealed #t))
  (define (new-pst p text end args) (make-pst text end end '() '() args (cpeg-backref? p) (cpeg-tagnums p) '() #f))
  ;; constant?: the pattern holds no buffer or table, which might change after it is compiled.
  (define-record-type cpeg (fields matcher backref? tagnums constant? defaults) (sealed #t))
  (define (pst-push! st v tag)
    (pst-caps-set! st (cons v (pst-caps st)))
    (when (pst-backref? st) (pst-tags-set! st (cons (cons tag v) (pst-tags st)))))
  (define-syntax with-restore
    ;; Runs body; on #f, puts the capture stack and tags back as they were.
    (syntax-rules ()
      [(_ st body) (let ([c (pst-caps st)] [t (pst-tags st)])
                     (or body
                         (begin (unless (eq? (pst-caps st) c) (pst-caps-set! st c)) (unless (eq? (pst-tags st) t) (pst-tags-set! st t)) #f)))]))
  (define-syntax probe
    ;; Runs body for its result only: captures and tags are put back either way.
    (syntax-rules ()
      [(_ st body) (let ([c (pst-caps st)] [t (pst-tags st)])
                     (let ([r body]) (pst-caps-set! st c) (pst-tags-set! st t) r))]))
  ;; Runs run with a fresh capture stack, binding j to its result and got to the captures it
  ;; made; kind is the mode the stack opens (see outer).
  (define-syntax collecting
    (syntax-rules ()
      [(_ (j got) (st kind run) body)
       (let ([saved (pst-caps st)] [outer (pst-outer st)])
         (pst-caps-set! st '())
         (pst-outer-set! st (cons (cons saved kind) outer))
         (let* ([j run] [got (reverse (pst-caps st))])
           (pst-caps-set! st saved)
           (pst-outer-set! st outer)
           body))]))
  (define (peg-err fmt . args)
    (let ([s (apply $string/format fmt args)] [e ($dyn ($kw "err"))])
      (cond [(jbuffer? e) (jbuffer-append! e (s->bv s))]
            [(procedure? e) (e s)]
            [else (to-stderr s)])))
  ;; RULE_DEBUG: the text ahead (at most 31 bytes), then the accumulate buffer, the
  ;; capture stack and the tag stack when not empty.
  (define (peg-debug st i)
    (let* ([text (pst-text st)] [end (pst-end st)]
           [m (if (jtruthy ($dyn ($kw "err-color"))) "%M" "%m")])
      (let loop ([frames (reverse (pst-outer st))] [mode 'normal] [caps '()] [scratch '()])
        (if (pair? frames)
            (let ([level (reverse (caar frames))])
              (loop (cdr frames) (case (cdar frames) [(acc) 'acc] [(normal) 'normal] [else mode])
                    (if (eq? mode 'normal) (append caps level) caps)
                    (if (eq? mode 'acc) (append scratch level) scratch)))
            (let* ([level (reverse (pst-caps st))]
                   [caps (if (eq? mode 'normal) (append caps level) caps)]
                   [scratch (if (eq? mode 'acc) (append scratch level) scratch)]
                   [tags (reverse (pst-tags st))])
              (peg-err "?? at [%s] (index %d)\n" (text-piece text i (min end (fx+ i 31))) i)
              (let ([acc (apply string-append (map to-string scratch))])
                (unless (string=? acc "") (peg-err "accumulate buffer: %v\n" (string->jbuffer acc))))
              (unless (null? caps)
                (peg-err "stack [%d]:\n" (length caps))
                (let each ([cs caps] [k 0])
                  (unless (null? cs) (peg-err (string-append "  [%d]: " m "\n") k (car cs)) (each (cdr cs) (fx+ k 1)))))
              (unless (null? tags)
                (peg-err "tag stack [%d]:\n" (length tags))
                (let each ([ts tags] [k 0])
                  (unless (null? ts)
                    (peg-err (string-append "  [%d] tag=%d: " m "\n") k
                             (if (eq? (caar ts) jnil) 0 (tref (pst-tagnums st) (caar ts) 0)) (cdar ts))
                    (each (cdr ts) (fx+ k 1)))))
              i)))))
  ;; The newlines before the end of the text, as get_linecol_from_position's map: line and column
  ;; search it.
  (define (newlines-of st)
    (or (pst-newlines st)
        (let* ([t (pst-text st)]
               [v (let loop ([k (fx- (pst-end st) 1)] [acc '()])
                    (if (fx< k 0) (list->vector acc) (loop (fx- k 1) (if (fx= (text-byte t k) 10) (cons k acc) acc))))])
          (pst-newlines-set! st v)
          v)))
  ;; (values line column) of the byte at i. A newline ends its own line.
  (define (line-column st i)
    (let ([v (newlines-of st)])
      (let loop ([lo 0] [hi (vector-length v)])   ; how many newlines are before i
        (if (fx= lo hi)
            (values (fx+ lo 1) (if (fx= lo 0) (fx+ i 1) (fx- i (vector-ref v (fx- lo 1)))))
            (let ([mid (fxsrl (fx+ lo hi) 1)])
              (if (fx< (vector-ref v mid) i) (loop (fx+ mid 1) hi) (loop lo mid)))))))

  (define (peg-compile pat)
    (let ([rules (make-eq-hashtable)]   ; grammar table -> (key -> box of matcher)
          [tagnums (new-table)] [backref? #f] [constant? #t]
          [defaults (peg-defaults)] [used '()])   ; the default rules the pattern uses, (key . rule)
      ;; Tags are numbered from 1 in order of first use, as emit_tag; only (debug) shows them.
      (define (tag! k)
        (unless (thas? tagnums k)
          (when (fx= (dict-size tagnums) 255) (pfail "too many tags - up to 255 tags are supported per peg"))
          (tset! tagnums k (fx+ 1 (dict-size tagnums))))
        k)
      (define (opt-tag rest)
        (cond [(null? rest) jnil]
              [(jkw? (car rest)) (tag! (car rest))]
              [else (pfail "expected keyword for capture tag, got ~a" ($describe (car rest)))]))
      (define (int-arg x)
        (let ([x (z0 x)])
          (unless (and (fixnum? x) (fx<= -2147483648 x 2147483647)) (pfail "expected integer, got ~a" ($describe x)))
          x))
      (define (nat x)
        (let ([n (int-arg x)]) (when (fx< n 0) (pfail "expected non-negative integer, got ~a" ($describe x))) n))
      ;; peg_fixarity, and peg_arity with no upper bound as hi #f.
      (define (fixarity a n)
        (unless (fx= (length a) n) (pfail "expected ~a argument~a, got ~a" n (if (fx= n 1) "" "s") (length a))))
      (define (arity a lo hi)
        (let ([n (length a)])
          (cond [(fx< n lo) (pfail "arity mismatch, expected at least ~a, got ~a" lo n)]
                [(and hi (fx> n hi)) (pfail "arity mismatch, expected at most ~a, got ~a" hi n)])))
      (define (range-arg x)
        (unless (string? x) (pfail "expected string for character range"))
        (unless (fx= (string-length x) 2) (pfail "expected string to have length 2, got ~a" ($describe x)))
        (when (char<? (string-ref x 1) (string-ref x 0)) (pfail "range ~a is empty" ($describe x))))
      ;; What each special checks of its arguments before it compiles any of them.
      (define (check-op h a)
        (case h
          [(range) (arity a 1 #f) (for-each range-arg a)]
          [(set) (fixarity a 1) (unless (string? (car a)) (pfail "expected string for character set"))]
          [(look >) (arity a 1 2) (when (pair? (cdr a)) (int-arg (car a)))]
          [(if if-not lenprefix sub til split) (fixarity a 2)]
          [(between) (fixarity a 3) (nat (car a)) (nat (cadr a))]
          [(any some opt ? not ! to thru drop only-tags) (fixarity a 1)]
          [(error) (unless (null? a) (fixarity a 1))]
          [(at-least at-most repeat) (fixarity a 2) (nat (car a))]
          [(capture <- quote accumulate % group unref backref ->) (arity a 1 2)]
          [(nth) (arity a 2 3) (nat (car a))]
          [(number) (arity a 1 3)]
          [(position $ line column backmatch) (arity a 0 1)]
          [(argument) (arity a 1 2) (nat (car a))]
          [(constant) (unless (fx<= 1 (length a) 2) (cfun-arity-fail 1 2 (length a)))]
          [(debug ??) (arity a 0 0)]
          [(replace / cmt cms) (arity a 2 3)]
          [(uint int uint-be int-be)
           (arity a 1 2)
           (when (fx> (nat (car a)) 8) (pfail "width must be between 0 and 8, got ~a" (car a)))]))
      (define depth 1024)   ; JANET_RECURSION_GUARD
      ;; A keyword that names another keyword is followed at once, as peg_compile1 does.
      (define (rule k gs chain)
        (define (in g p gs)
          (cond [(not (jkw? p)) (rule-in g k p gs)]
                [(fx= chain 0) (set! form p) (pfail "reference chain too deep")]
                [else (set! form p) (rule p gs (fx- chain 1))]))
        (let loop ([gs gs])
          (cond [(null? gs)
                 (let ([b (default-rule defaults k)])
                   (unless b (pfail "unknown rule"))
                   (unless (assq k used) (set! used (cons (cons k b) used)))
                   (in defaults b '()))]
                [(table-lookup (car gs) k #f) => (lambda (p) (in (car gs) p gs))]
                [else (loop (cdr gs))])))
      ;; Matchers of one byte of a set, with the set as a vector of 256 booleans: what combines
      ;; them (repetition, choice, not) then tests bytes itself.
      (define classes (make-eq-hashtable))
      (define (class-of m) (hashtable-ref classes m #f))
      ;; add! is called with the first and the last byte of each run of bytes in the set.
      (define (byte-runs each-run)
        (let ([v (make-vector 256 #f)])
          (each-run (lambda (lo hi) (do ([b lo (fx+ b 1)]) ((fx> b hi)) (vector-set! v b #t))))
          (class-matcher v)))
      (define (byte-class in?)
        (let ([v (make-vector 256 #f)])
          (do ([b 0 (fx+ b 1)]) ((fx= b 256)) (when (in? b) (vector-set! v b #t)))
          (class-matcher v)))
      (define (class-matcher v)
        (let ([m (lambda (st i) (and (fx< i (pst-n st)) (vector-ref v (text-byte (pst-text st) i)) (fx+ i 1)))])
          (hashtable-set! classes m v)
          m))
      ;; One matcher per rule of a grammar; a box breaks the cycle of recursive rules.
      (define (rule-in g k p gs)
        (let* ([per (or (hashtable-ref rules g #f) (let ([h (new-table)]) (hashtable-set! rules g h) h))]
               [bx (tref per k #f)])
          (if bx
              (lambda (st i) ((unbox bx) st i))
              (let ([bx (box #f)])
                (tset! per k bx)
                (set-box! bx (c p gs))
                (unbox bx)))))
      ;; peg_panic names the form being compiled: the innermost pattern, or a rule's body
      ;; once a keyword has been resolved.
      (define form pat)
      (define (pfail fmt . args)
        (jfail "grammar error in ~a, ~a" ($string/format "%p" form) (apply format fmt args)))
      (define (peg-fn f)
        (unless (procedure? f) (pfail "expected function or cfunction, got ~a" ($describe f)))
        f)
      (define (c p gs)
        (let ([outer form])
          (set! form p)
          (when (fx= depth 0) (pfail "peg grammar recursed too deeply"))
          (set! depth (fx- depth 1))
          (let ([m (c1 p gs)]) (set! form outer) (set! depth (fx+ depth 1)) m)))
      (define (c1 p gs)
        (cond
          [(jbuffer? p) (set! constant? #f) (c (jbuffer->string p) gs)]
          [(string? p)
           (let ([len (string-length p)])
             (if (fx= len 1)
                 (let ([b (char->integer (string-ref p 0))]) (byte-runs (lambda (add!) (add! b b))))
                 (lambda (st i) (and (text-at? p (pst-text st) i (pst-n st)) (fx+ i len)))))]
          [(number? p)
           (let ([p (int-arg p)])
             (cond [(fx= p 1) (byte-runs (lambda (add!) (add! 0 255)))]
                   [(fx>= p 0) (lambda (st i) (and (fx<= (fx+ i p) (pst-n st)) (fx+ i p)))]
                   [else (lambda (st i) (and (fx< (fx- (pst-n st) i) (fx- p)) i))]))]
          [(eq? p #t) (lambda (st i) i)]
          [(eq? p #f) (lambda (st i) #f)]
          [(jkw? p) (rule p gs 1024)]
          [(jdict? p)
           (when (table? p) (set! constant? #f))
           (let ([main (table-lookup p ($kw "main") #f)])
             (unless main (pfail "grammar requires :main rule"))
             (rule-in p ($kw "main") main (cons p gs)))]
          ;; Every tuple, whatever its brackets, is an operator form.
          [($tuple? p)
           (let* ([l ($->list p)] [h (if (null? l) (pfail "tuple in grammar must have non-zero length") (z0 (car l)))])
             (cond [(and (fixnum? h) (fx<= -2147483648 h 2147483647))
                    (when (fx< h 0) (pfail "expected non-negative integer, got ~a" h))
                    (fixarity l 2)
                    (op 'repeat (cons h (cdr l)) gs)]
                   [(symbol? h)
                    (let ([a (if (eq? h 'constant) (cdr l) (map (lambda (x) (z0 x)) (cdr l)))]) (check-op h a) (op h a gs))]
                   [else (pfail "expected grammar command, found ~a" ($describe h))]))]
          [else (pfail "unexpected peg source")]))
      (define (seq ms)
        (cond [(null? ms) (lambda (st i) i)]
              [(null? (cdr ms)) (car ms)]
              [(null? (cddr ms))
               (let ([m1 (car ms)] [m2 (cadr ms)])
                 (lambda (st i) (with-restore st (let ([j (m1 st i)]) (and j (m2 st j))))))]
              [(null? (cdddr ms))
               (let ([m1 (car ms)] [m2 (cadr ms)] [m3 (caddr ms)])
                 (lambda (st i) (with-restore st (let* ([j (m1 st i)] [j (and j (m2 st j))]) (and j (m3 st j))))))]
              [else (lambda (st i)
                      (with-restore st
                        (let loop ([ms ms] [i i])
                          (cond [(null? ms) i]
                                [((car ms) st i) => (lambda (j) (loop (cdr ms) j))]
                                [else #f]))))]))
      ;; RULE_BETWEEN: an unbounded repetition stops at a zero-width match, dropping that
      ;; iteration and its captures; a bounded one counts it.
      (define (repeat m lo hi)
        (cond [hi (repeat-bounded m lo hi)]
              [(class-of m) => (lambda (v) (repeat-class v lo))]
              [else (repeat-unbounded m lo)]))
      (define (repeat-class v lo)
        (lambda (st i)
          (let ([t (pst-text st)] [n (pst-n st)])
            (let loop ([j i])
              (if (and (fx< j n) (vector-ref v (text-byte t j)))
                  (loop (fx+ j 1))
                  (and (fx>= (fx- j i) lo) j))))))
      ;; The unbounded case in one loop: each iteration's captures are dropped when it fails or
      ;; matches empty, and the whole repetition's when it ends short of lo.
      (define (repeat-unbounded m lo)
        (lambda (st i)
          (let ([c0 (pst-caps st)] [t0 (pst-tags st)])
            (let loop ([i i] [k 0])
              (let* ([c (pst-caps st)] [t (pst-tags st)] [j (m st i)])
                (if (and j (not (fx= j i)))
                    (loop j (fx+ k 1))
                    (if (fx>= k lo)
                        (begin (pst-caps-set! st c) (pst-tags-set! st t) i)
                        (begin (pst-caps-set! st c0) (pst-tags-set! st t0) #f))))))))
      (define (repeat-bounded m lo hi)
        (lambda (st i)
          (with-restore st
            (let loop ([i i] [k 0])
              (let ([j (and (or (not hi) (fx< k hi))
                            (with-restore st (let ([j (m st i)]) (and j (or hi (not (fx= j i))) j))))])
                (cond [j (loop j (fx+ k 1))]
                      [(fx>= k lo) i]
                      [else #f]))))))
      (define (capture-op m rest f kind)
        ;; Runs m with its own capture stack, then pushes (f start end got) unless it is #f.
        (let ([tag (opt-tag rest)])
          (lambda (st i)
            (collecting (j got) (st kind (m st i))
              (and j (let ([v (f i j got)]) (and v (begin (pst-push! st (car v) tag) j))))))))
      (define (narrow st end thunk)
        (let ([saved (pst-n st)]) (pst-n-set! st end) (let ([r (thunk)]) (pst-n-set! st saved) r)))
      (define (op h a gs)
        (let ([sub (lambda (k) (c (list-ref a k) gs))])
          (case h
            [(range)
             (byte-runs (lambda (add!)
                          (for-each (lambda (r) (add! (char->integer (string-ref r 0)) (char->integer (string-ref r 1)))) a)))]
            [(set)
             (byte-runs (lambda (add!)
                          (string-for-each (lambda (ch) (let ([b (char->integer ch)]) (add! b b))) (car a))))]
            [(sequence *) (seq (map (lambda (x) (c x gs)) a))]
            [(choice +)
             (let ([ms (map (lambda (x) (c x gs)) a)])
              (if (and (pair? ms) (for-all class-of ms))
               (byte-class (lambda (b) (exists (lambda (m) (vector-ref (class-of m) b)) ms)))
               (lambda (st i)
                 (let loop ([ms ms])
                   (cond [(null? ms) #f]
                         [(with-restore st ((car ms) st i)) => values]
                         [else (loop (cdr ms))])))))]
            [(any) (repeat (sub 0) 0 #f)]
            [(some) (repeat (sub 0) 1 #f)]
            [(opt ?) (let ([m (sub 0)]) (lambda (st i) (or (with-restore st (m st i)) i)))]
            [(between) (repeat (sub 2) (car a) (cadr a))]
            [(at-least) (repeat (sub 1) (car a) #f)]
            [(at-most) (repeat (sub 1) 0 (car a))]
            [(repeat) (repeat (sub 1) (car a) (car a))]
            [(if) (let ([m1 (sub 0)] [m2 (sub 1)]) (lambda (st i) (with-restore st (and (m1 st i) (m2 st i)))))]
            [(if-not) (let* ([m1 (sub 0)] [m2 (sub 1)] [v1 (class-of m1)] [v2 (class-of m2)])
                        (if (and v1 v2)
                            (byte-class (lambda (b) (and (not (vector-ref v1 b)) (vector-ref v2 b))))
                            (lambda (st i) (and (not (probe st (m1 st i))) (m2 st i)))))]
            [(not !) (let ([m (sub 0)]) (lambda (st i) (and (not (probe st (m st i))) i)))]
            [(look >) (let ([off (if (null? (cdr a)) 0 (car a))] [m (c (if (null? (cdr a)) (car a) (cadr a)) gs)])
                        (lambda (st i) (let ([j (fx+ i off)]) (and (fx<= 0 j (pst-n st)) (with-restore st (m st j)) i))))]
            [(to) (let ([m (sub 0)])
                    (lambda (st i) (let loop ([j i]) (cond [(fx> j (pst-n st)) #f] [(probe st (m st j)) j] [else (loop (fx+ j 1))]))))]
            [(thru) (let ([m (sub 0)])
                      (lambda (st i) (let loop ([j i]) (cond [(fx> j (pst-n st)) #f] [(with-restore st (m st j)) => values] [else (loop (fx+ j 1))]))))]
            [(capture <- quote)
             (let ([m (sub 0)] [tag (opt-tag (cdr a))])
               (lambda (st i) (let ([j (m st i)]) (and j (begin (pst-push! st (text-piece (pst-text st) i j) tag) j)))))]
            [(group) (capture-op (sub 0) (cdr a) (lambda (i j got) (list (list->jarray got))) 'normal)]
            [(accumulate %) (capture-op (sub 0) (cdr a) (lambda (i j got) (list (apply string-append (map to-string got)))) 'acc)]
            [(replace /)
             (let ([m (sub 0)] [f (cadr a)] [tag (opt-tag (cddr a))])
               (lambda (st i)
                 (collecting (j got) (st 'normal (m st i))
                   ;; peg.c RULE_REPLACE: a function gets the captures (none: no arguments), a
                   ;; table or struct is indexed by the last capture (none: nil).
                   (and j (let ([v (cond [(procedure? f) (capi-call f got)]
                                         [(jdict? f) (if (null? got) jnil ($get f (list-ref got (fx- (length got) 1))))]
                                         [else f])])
                            (pst-push! st v tag) j)))))]
            [(cmt)
             (let ([m (sub 0)] [f (peg-fn (cadr a))] [tag (opt-tag (cddr a))])
               (lambda (st i)
                 (collecting (j got) (st 'normal (m st i))
                   (and j (let ([v (capi-call f got)]) (and (jtruthy v) (begin (pst-push! st v tag) j)))))))]
            [(cms)
             (let ([m (sub 0)] [f (peg-fn (cadr a))])
               (lambda (st i)
                 (collecting (j got) (st 'normal (m st i))
                   (and j (let ([v (capi-call f got)])
                            (and (jtruthy v)
                                 (begin (for-each (lambda (x) (pst-push! st x jnil))
                                                  (if (or (jarray? v) (vector? v) (list? v)) ($->list v) (list v)))
                                        j)))))))]
            [(number)
             (let* ([base (and (pair? (cdr a)) (not (eq? (cadr a) jnil))
                               (let ([b (cadr a)])
                                 (unless (and (fixnum? b) (fx<= 2 b 36)) (pfail "expected integer between 2 and 36, got ~a" ($describe b)))
                                 b))]
                    [tag (if (pair? (cdr a)) (opt-tag (cddr a)) jnil)] [m (sub 0)])
               (lambda (st i) (let ([j (m st i)])
                                (and j (let ([v (or (and (not base) (decimal-digits (pst-text st) i j)) (peg-number (text-piece (pst-text st) i j) base))])
                                         (and v (begin (pst-push! st v tag) j)))))))]
            [(constant) (let ([v (car a)] [tag (opt-tag (cdr a))]) (lambda (st i) (pst-push! st v tag) i))]
            [(position $) (let ([tag (opt-tag a)]) (lambda (st i) (pst-push! st i tag) i))]
            [(line column)
             (let ([tag (opt-tag a)])
               (lambda (st i)
                 (let-values ([(l c) (line-column st i)]) (pst-push! st (if (eq? h 'line) l c) tag) i)))]
            [(argument) (let ([k (car a)] [tag (opt-tag (cdr a))]) (lambda (st i) (pst-push! st (list-ref (pst-args st) k) tag) i))]
            [(drop) (let ([m (sub 0)])
                      (lambda (st i) (let ([t (pst-tags st)])
                                       (collecting (j got) (st 'inherit (m st i))
                                         (and j (begin (pst-tags-set! st t) j))))))]
            [(only-tags) (let ([m (sub 0)]) (lambda (st i) (collecting (j got) (st 'inherit (m st i)) j)))]
            [(backref ->)
             (set! backref? #t)
             (let ([key (opt-tag a)] [tag (opt-tag (cdr a))])
               (lambda (st i) (let ([e (assoc key (pst-tags st))]) (and e (begin (pst-push! st (cdr e) tag) i)))))]
            [(backmatch)
             (set! backref? #t)
             (let ([key (opt-tag a)])
               (lambda (st i)
                 (let ([e (assoc key (pst-tags st))])
                   (and e (string? (cdr e))
                        (text-at? (cdr e) (pst-text st) i (pst-n st))
                        (fx+ i (string-length (cdr e)))))))]
            [(error)
             (let ([m (if (null? a) (lambda (st i) i) (sub 0))])
               (lambda (st i)
                 ;; As RULE_ERROR: the body runs in normal capture mode and the last capture it
                 ;; made, if any, is raised as is. A newline ends its own line (column after it).
                 (collecting (j got) (st 'normal (m st i))
                   (and j (if (pair? got)
                              (jerror-raise (list-ref got (fx- (length got) 1)))
                              (let-values ([(l c) (line-column st i)]) (jfail "match error at line ~a, column ~a" l c)))))))]
            [(lenprefix)
             (let ([m (sub 0)] [body (sub 1)])
               (lambda (st i)
                 (let* ([t (pst-tags st)]
                        [j (collecting (j got) (st 'normal (m st i))
                             (and j (pair? got) (let ([n (z0 (car got))]) (and (fixnum? n) (cons j n)))))])
                   (pst-tags-set! st t)
                   (and j (with-restore st
                            (let loop ([k 0] [p (car j)])
                              (cond [(fx>= k (cdr j)) p]
                                    [(body st p) => (lambda (q) (loop (fx+ k 1) q))]
                                    [else #f])))))))]
            [(sub)
             (let ([w (sub 0)] [m (sub 1)])
               (lambda (st i) (let ([end (w st i)]) (and end (narrow st end (lambda () (m st i))) end))))]
            [(til)
             (let ([term (sub 0)] [m (sub 1)])
               (lambda (st i)
                 (let loop ([t i])
                   (cond [(fx> t (pst-n st)) #f]
                         [(probe st (term st t)) => (lambda (e) (and (narrow st t (lambda () (m st i))) e))]
                         [else (loop (fx+ t 1))]))))]
            [(split)
             (let ([sep (sub 0)] [m (sub 1)])
               (lambda (st i)
                 (let ([saved (pst-n st)])
                   (let outer ([text i] [chunk-start i])
                     (if (fx> text saved)
                         saved
                         (let find ([text text])
                           (let ([check (and (fx<= text saved) (probe st (sep st text)))])
                             (if (and (not check) (fx< text saved))
                                 (find (fx+ text 1))
                                 (let ([next (or check (fx+ saved 1))])
                                   (and (narrow st text (lambda () (m st chunk-start)))
                                        (not (fx= next chunk-start))
                                        (outer next next)))))))))))]
            [(nth)
             (let ([k (car a)] [m (sub 1)] [tag (opt-tag (cddr a))])
               (lambda (st i)
                 (collecting (j got) (st 'normal (m st i))
                   (and j (fx< k (length got)) (begin (pst-push! st (list-ref got k) tag) j)))))]
            [(unref)
             (let ([m (sub 0)] [key (let ([t (opt-tag (cdr a))]) (and (jkw? t) t))])
               (lambda (st i)
                 (let* ([before (pst-tags st)] [j (m st i)])
                   (and j (let keep ([ts (pst-tags st)] [acc '()])
                            (if (eq? ts before)
                                (begin (pst-tags-set! st (append (reverse acc) before)) j)
                                (keep (cdr ts) (if (and key (not (equal? (caar ts) key))) (cons (car ts) acc) acc))))))))]
            [(uint int uint-be int-be)
             (let ([w (car a)] [be? (memq h '(uint-be int-be))] [signed? (memq h '(int int-be))] [tag (opt-tag (cdr a))])
               (lambda (st i)
                 (and (fx<= (fx+ i w) (pst-n st))
                      (let* ([u (let loop ([k 0] [acc 0])
                                  (if (fx= k w) acc
                                      (loop (fx+ k 1) (+ (* acc 256) (text-byte (pst-text st) (fx+ i (if be? k (fx- w k 1))))))))]
                             [v (if (and signed? (fx> w 0) (>= u (expt 2 (- (* 8 w) 1)))) (- u (expt 2 (* 8 w))) u)])
                        ;; Wider than 6 bytes, RULE_READINT captures an int/s64 or int/u64.
                        (pst-push! st (if (fx> w 6) (make-jint (if signed? 's64 'u64) v) (jnorm v)) tag)
                        (fx+ i w)))))]
            [(debug ??) peg-debug]
            [else (pfail "unknown special ~a" h)])))
      (let ([m (c pat '())]) (make-cpeg m backref? tagnums constant? used))))
  ;; RULE_CAPTURE_NUM: base #f reads any Janet number literal, as scan-number.
  (define (peg-number s base)
    (if base
        (let* ([s (list->string (remv #\_ (string->list s)))]
               [neg? (and (fx> (string-length s) 0) (char=? (string-ref s 0) #\-))]
               [body (if (or neg? (and (fx> (string-length s) 0) (char=? (string-ref s 0) #\+))) (substring s 1 (string-length s)) s)]
               [v (and (fx> (string-length body) 0) (char-alphabetic-or-digit? (string-ref body 0)) (string->number body base))])
          (and v (exact? v) (jnorm (if neg? (- v) v))))
        (let ([v ($scan-number s)]) (and (not (eq? v jnil)) v))))
  ;; The common capture, 1 to 15 decimal digits, read directly: exactly what scan-number gives.
  (define (decimal-digits t from to)
    (and (fx<= 1 (fx- to from) 15)
         (let loop ([i from] [v 0])
           (if (fx= i to) v
               (let ([d (fx- (text-byte t i) 48)])
                 (and (fx<= 0 d 9) (loop (fx+ i 1) (fx+ (fx* v 10) d))))))))
  (define (char-alphabetic-or-digit? ch) (or (char-alphabetic? ch) (char-numeric? ch)))

  ;; Plain (uncompiled) patterns are compiled on first use and, unless they can change,
  ;; remembered while they live and the default rules they use stay the same.
  (define compiled-patterns (make-weak-eq-hashtable))
  (define (peg-matcher p)
    (cond [(jpeg? p) (jpeg-matcher p)]
          [(not (or (pair? p) (vector? p) (struct? p))) (peg-compile p)]
          [(let ([m (hashtable-ref compiled-patterns p #f)]) (and m (same-defaults? m) m)) => values]
          [else (let ([m (peg-compile p)]) (when (cpeg-constant? m) (hashtable-set! compiled-patterns p m)) m)]))
  (define (same-defaults? m)
    (let ([used (cpeg-defaults m)])
      (or (null? used)
          (let ([g (peg-defaults)]) (for-all (lambda (e) (eq? (default-rule g (car e)) (cdr e))) used)))))
  (define (peg-run p st start)
    (let ([r ((cpeg-matcher p) st start)])
      (and r (cons r (reverse (pst-caps st))))))
  (define (with-pinned x thunk)
    (if (and (jbuffer? x) (not (hashtable-contains? pinned-buffers x)))
        (dynamic-wind (lambda () (hashtable-set! pinned-buffers x #t)) thunk (lambda () (hashtable-delete! pinned-buffers x)))
        (thunk)))


  (define-cfun ($peg/match p text . opt) (2 #f)
    (with-pinned text
      (lambda ()
        (let ([pat (peg-matcher p)])
          (with-text (t n) 1 text
            (let ([r (peg-run pat (new-pst pat t n (peg-args opt)) (peg-start 2 n opt))])
              (if r (list->jarray (cdr r)) jnil)))))))
  ;; peg_cfun_init: the start is janet_gethalfrange's "offset", so -1 is the end of the text.
  (define (peg-start slot n opt) (if (pair? opt) (half-range slot "offset" (car opt) n) 0))
  (define (peg-args opt) (if (pair? opt) (cdr opt) '()))
  ;; peg.c find, find-all and replace try a match at each start i < len, never at the end. The
  ;; result is (start end capture ...) or #f.
  (define (peg-scan p t n from args)
    (let ([st (new-pst p t n args)])
      (let loop ([i from])
        (cond [(fx>= i n) #f]
              [(peg-run p st i) => (lambda (r) (cons i r))]
              [else (pst-caps-set! st '()) (pst-tags-set! st '()) (loop (fx+ i 1))]))))
  (define-cfun ($peg/find p text . opt) (2 #f)
    (let ([pat (peg-matcher p)])
      (with-text (t n) 1 text
        (let ([r (peg-scan pat t n (peg-start 2 n opt) (peg-args opt))])
          (if r (car r) jnil)))))
  (define-cfun ($peg/find-all p text . opt) (2 #f)
    (let ([pat (peg-matcher p)] [args (peg-args opt)])
      (with-text (t n) 1 text
        (let loop ([i (peg-start 2 n opt)] [acc '()])
          (let ([r (peg-scan pat t n i args)])
            (if r
                ;; Janet resumes one byte after each match start, so overlapping matches count.
                (loop (fx+ (car r) 1) (cons (car r) acc))
                (list->jarray (reverse acc))))))))
  ;; cfun_peg_replace_generic: bytes before the start are copied, an empty match advances one
  ;; byte past it (the byte is copied as trailing text).
  (define (peg-replace p sub text all? opt)
    (let ([pat (peg-matcher p)] [args (peg-args opt)] [out ($buffer/new 0)])
      (with-text (t n) 2 text
        (let loop ([i (peg-start 3 n opt)] [trail 0])
          (let ([r (peg-scan pat t n i args)])
            (if r
                (let ([from (car r)] [to (cadr r)])
                  (jbuffer-append-piece! out t trail from)
                  (let ([rep (if (procedure? sub) (apply sub (text-piece t from to) (cddr r)) sub)])
                    ($buffer/push-string out (if (or (string? rep) (jbuffer? rep)) rep (to-string rep))))
                  (if all?
                      (loop (if (fx= to from) (fx+ to 1) to) to)
                      (begin (jbuffer-append-piece! out t to n) out)))
                (begin (jbuffer-append-piece! out t (fxmin trail n) n) out)))))))
  (define-cfun ($peg/replace p sub text . opt) (3 #f) (with-pinned text (lambda () (peg-replace p sub text #f opt))))
  (define-cfun ($peg/replace-all p sub text . opt) (3 #f) (with-pinned text (lambda () (peg-replace p sub text #t opt))))

  ;; ---- event loop -------------------------------------------------------------------
  ;; The program runs as the root task. A task that must wait (sleep, a channel) emits the
  ;; await signal (user9) with a request; nested fibers do not block user9, so it reaches the
  ;; scheduler, which parks the task and later resumes it with the result. Resuming a task
  ;; resumes the nested fiber that waited, as for any propagated signal.
  (define sig-await (sig-user 9))
  (define sig-interrupt (sig-user 8))   ; janet_loop goes on with the fiber
  (define-record-type jchan (fields capacity (mutable items) (mutable takers) (mutable givers) (mutable closed?))
    (nongenerative janet-channel))
  ;; FIFO queues (channel items, takers, givers): O(1) push and pop, no copying.
  (define-record-type jq (fields (mutable head) (mutable tail) (mutable n)) (sealed #t))
  (define (q-new) (make-jq '() '() 0))
  (define (q-empty? q) (null? (jq-head q)))
  (define (q-count q) (jq-n q))
  (define (q-push! q x)
    (let ([cell (list x)])
      (if (null? (jq-head q)) (jq-head-set! q cell) (set-cdr! (jq-tail q) cell))
      (jq-tail-set! q cell)
      (jq-n-set! q (fx+ (jq-n q) 1))))
  (define (q-pop! q)
    (let ([cell (jq-head q)])
      (jq-head-set! q (cdr cell))
      (jq-n-set! q (fx- (jq-n q) 1))
      (car cell)))
  (define (q-list q) (jq-head q))
  (define (q-reset! q xs)
    (jq-head-set! q xs) (jq-tail-set! q (if (null? xs) '() (last-pair xs))) (jq-n-set! q (length xs)))
  (define (q-remove! q x) (q-reset! q (remq x (jq-head q))))
  (define (now) (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))
  ;; Tasks waiting on anything; as in ev.c's listener_count, they keep the loop alive.
  (define (schedule! fb v)
    (unless (jfiber-canceled? fb)
      ;; ev.c janet_schedule_general: a fiber's first schedule makes it an active task.
      (when (fx= (jfiber-sched fb) 0) (active-task-add! fb))
      (when (jfiber-wait fb) (set! parked (fx- parked 1)))
      (jfiber-wait-set! fb #f)
      (let* ([id (fx+ (jfiber-sched fb) 1)] [cell (list (cons* fb v id))])
        (jfiber-sched-set! fb id)
        (when (cancel-token? v) (jfiber-canceled?-set! fb #t))
        (if (null? ready) (begin (set! ready cell) (set! ready-tail cell))
            (begin (set-cdr! ready-tail cell) (set! ready-tail cell))))))
  (define (await req) (set! await-request req) (emit-checked sig-await jnil))
  ;; ev.c active_tasks: an eq-hashtable of this thread's tasks, made on first use.
  (define (active-task-add! fb)
    (unless active-tasks (set! active-tasks (make-eq-hashtable)))
    (eq-hashtable-set! active-tasks fb #t))
  (define (active-task-remove! fb) (when active-tasks (eq-hashtable-delete! active-tasks fb)))
  ;; (ev/all-tasks): in no particular order, as Janet's comes in hash-table order.
  (define ($ev/all-tasks)
    (let ([a ($make-array)])
      (when active-tasks (vector-for-each (lambda (fb) ($array/push a fb)) (hashtable-keys active-tasks)))
      a))
  ;; (ev/give-supervisor tag & payload): the tuple goes to the current task's supervisor
  ;; channel, waiting if it is full, as janet_channel_push mode 0.
  (define ($ev/give-supervisor tag . payload)
    (let ([sup (and root-fiber (jfiber-sup root-fiber))])
      (when sup ($ev/give sup (list->vector (cons tag payload))))
      jnil))
  (define (task-of-current)
    (let loop ([f current-fiber]) (and f f)))
  (define-cfun ($ev/go f . opt) (1 3)
    (let* ([v (if (pair? opt) (car opt) jnil)]
           ;; A task without a supervisor of its own inherits the current task's.
           [sup (if (and (pair? opt) (pair? (cdr opt)) (not (eq? (cadr opt) jnil)))
                    (begin (unless (or (jchan? (cadr opt)) (jtchan? (cadr opt))) (slot-fail 2 "core/channel" (cadr opt)))
                           (cadr opt))
                    (and root-fiber (jfiber-sup root-fiber)))]
           [fb (cond [(and (procedure? f) (not ($cfunction? f)))
                      (unless (fxlogtest (jfn-mask f) 3) (jfail "task function must accept 0 or 1 arguments"))
                      (let ([t (new-table)])
                        ($table/setproto t (or (current-env) top-env))
                        (make-jfiber f (apply bits sig-error sig-yield (map sig-user '(0 1 2 3 4))) #f #f 'new #f jnil #f t #f #f))]
                     [else (arg:fiber 0 f)
                           (unless (eq? (jfiber-status f) 'new) (jfail "can only schedule new fibers where (= (fiber/status f) :new)"))
                           f])])
      (when sup (jfiber-sup-set! fb sup))
      (schedule! fb v)
      fb))
  ;; janet_channel_push mode 2: hand to a waiting taker, else queue regardless of capacity.
  (define (chan-push-nowait! c v)
    (if (jtchan? c)
        (let ([v (thread-copy v)]) (with-tchan c (unless (jtchan-closed? c) (q-push! (jtchan-items c) v))))
    (unless (jchan-closed? c)
      (if (q-empty? (jchan-takers c)) (q-push! (jchan-items c) v) (schedule! (q-pop! (jchan-takers c)) v)))))
  ;; make_supervisor_event: [signal-name fiber task-id].
  ;; A thread channel gets the fiber's last value, since the fiber cannot cross threads.
  (define (supervisor-event fb sup sig)
    (vector ($kw (vector-ref signal-names sig))
            (if (jtchan? sup) ($fiber/last-value fb) fb)
            (let ([e (jfiber-env fb)]) (if e (table-lookup e ($kw "task-id") jnil) jnil))))
  ;; (ev/deadline sec &opt tocancel tocheck intr?): after sec seconds, cancel tocancel with
  ;; "deadline expired" (ev.c janet_loop1) if tocheck can still be resumed. With intr?, a
  ;; task that is busy and never waits is stopped too (see intr-deadlines).
  (define-cfun ($ev/deadline sec . opt) (1 4 number (? fiber) (? fiber) (? boolean))
    (let ([tocancel (if (and (pair? opt) (not (eq? (car opt) jnil))) (car opt) root-fiber)]
          [tocheck (if (and (pair? opt) (pair? (cdr opt)) (not (eq? (cadr opt) jnil))) (cadr opt) current-fiber)]
          [intr? (and (fx= (length opt) 3) (eq? (caddr opt) #t))]
          [at (+ (now) (max sec 0))] [due (ts-delta (now-ms) sec)])
      (add-timer! due (make-dline tocheck tocancel))
      (when intr?
        (set! intr-deadlines (cons (list at tocheck tocancel) intr-deadlines))
        (timer-interrupt-handler intr-check)
        (set-timer intr-ticks))
      tocancel))
  ;; Interrupting deadlines of this thread: (when tocheck tocancel). Janet starts a thread
  ;; that interrupts the VM; here Chez's timer interrupt (every intr-ticks engine ticks,
  ;; armed only while such a deadline is pending) checks them. When one has expired while
  ;; its tocancel task is the one running, the running fiber raises "deadline expired"
  ;; where it is, which ends the task as the cancellation would; otherwise the ordinary
  ;; timer above cancels the task once it waits.
  ;; A deadline timer; see run-loop.
  (define-record-type dline (fields tocheck tocancel) (sealed #t))
  ;; As janet_loop1: timers at the head whose sleep was cancelled, and deadlines whose tocheck
  ;; has finished, are dropped before waiting, so they do not keep the loop alive.
  (define (drop-stale-timers!)
    (let loop ()
      (when (timer-pending?)
        (let ([x (cdr (vector-ref (cdr timers) 0))])
          (when (if (dline? x) (not (fiber-unfinished? (dline-tocheck x))) (not (eq? (jfiber-wait (car x)) (cdr x))))
            (timer-pop!)
            (loop))))))
  ;; janet_fiber_can_resume: unlike fiber/can-resume? here, a running fiber counts.
  (define (fiber-unfinished? f) (not (memq (jfiber-status f) '(dead error user0 user1 user2 user3 user4))))
  (define intr-ticks 10000)
  (define (intr-check)
    (set! intr-deadlines (filter (lambda (d) (fiber-unfinished? (cadr d))) intr-deadlines))
    (let* ([t (now)]
           [hit (and current-fiber
                     (find (lambda (d) (and (>= t (car d)) (eq? (caddr d) root-fiber))) intr-deadlines))])
      (when hit (set! intr-deadlines (remq hit intr-deadlines)))
      (when (pair? intr-deadlines) (set-timer intr-ticks))
      (cond [hit (jerror-raise "deadline expired")]
            [(and sig-interrupt? current-fiber)
             ;; A function of the runtime may be changing a value the handler reads: like Janet's C
             ;; functions it is not interrupted, and a tick soon after tries again,
             ;; at no fixed interval, which a loop's own could keep in step with.
             (if (call/cc in-janet-code?) (emit-checked sig-interrupt jnil) (set-timer (fx+ 1 (random 100))))])))
  ;; Whether k, intr-check's continuation, was in compiled Janet code, whose code objects alone keep
  ;; their source, in Chez's interpreter running evaluated code, or in the bytecode interpreter.
  (define (in-janet-code? k)
    (let loop ([i ((inspect/object k) 'link)] [n 0])
      (and (eq? (i 'type) 'continuation)
           (let ([c (i 'code)])
             (cond [(not c) #f]
                   [(c 'source-object) #t]
                   [(member (c 'name) '(#f "t")) (and (fx< n 8) (loop (i 'link) (fx+ n 1)))]
                   [else (and (member (c 'name) '("bc-run1" "bc-run-at" "japp" "interpret")) #t)])))))
  ;; ---- signals (os.c os/sigaction) ----
  ;; Chez's handler, which only queues the signal, runs signal-posted! at the next safe point of
  ;; the main thread: that is the event ev.c gets through its self-pipe. The event loop takes it
  ;; when it has no task left to run and starts the handler as a task, ahead of the others. With
  ;; interrupt-interpreter the running task is suspended first, wherever it is (intr-check).
  (define signal-handlers '())   ; signal number -> #(handler or #f, interrupt?, loop), loop being the thread's
  (define posted-signals '())    ; the numbers of signals that came, oldest first
  (define sig-interrupt? #f)     ; whether one of them is to suspend the running task
  (define signal-lock (make-mutex))
  (define-syntax with-signals
    (syntax-rules () [(_ e ...) (with-interrupts-disabled (with-mutex signal-lock e ...))]))
  (define (this-loop) (virtual-register 9))   ; the thread's own vector (define-thread-locals)
  (define (signal-posted! sig)
    (with-signals
      (set! posted-signals (append posted-signals (list sig)))
      (let ([h (cdr (assv sig signal-handlers))])
        (when (and (vector-ref h 1) (eq? (vector-ref h 2) (this-loop)))
          (set! sig-interrupt? #t)
          (timer-interrupt-handler intr-check)
          (set-timer 1)))))
  (define (signals-waiting?)
    (and signals?
         (begin (#%$event) (pair? posted-signals))   ; $event has Chez hand over what has come
         (exists (lambda (sig) (eq? (vector-ref (cdr (assv sig signal-handlers)) 2) (this-loop))) posted-signals)))
  ;; os.c janet_signal_callback, for each signal that came: a fiber without an environment runs the
  ;; handler (janet_schedule_soon). A signal without one is blocked and raised again, so it waits
  ;; until os/sigaction unblocks it.
  (define (take-signals!)
    (let ([mine (with-signals
                  (let-values ([(mine others) (partition (lambda (sig) (eq? (vector-ref (cdr (assv sig signal-handlers)) 2) (this-loop))) posted-signals)])
                    (set! posted-signals others)
                    (set! sig-interrupt? #f)
                    mine))])
      (for-each
        (lambda (sig)
          (let ([f (vector-ref (cdr (assv sig signal-handlers)) 0)])
            (cond [f (let ([fb (new-fiber f "" jnil)])
                       (active-task-add! fb)
                       (jfiber-sched-set! fb 1)
                       (set! ready (cons (cons* fb jnil 1) ready))
                       (when (null? (cdr ready)) (set! ready-tail ready)))]
                  [else (signal-mask! sig #t) ((foreign-procedure "raise" (int) int) sig)])))
        mine)))
  ;; Blocks sig in this thread, or lets it through again.
  (define (signal-mask! sig block?)
    (let ([set (make-bytevector 128 0)] [bit (fx- sig 1)])   ; a sigset_t, little-endian
      (bytevector-u8-set! set (fxsrl bit 3) (fxsll 1 (fxand bit 7)))
      ((foreign-procedure "pthread_sigmask" (int u8* uptr) int)
       (if block? (if macos? 1 0) (if macos? 2 1)) set 0)))
  ;; The signals of os.c signal_keywords. macOS numbers some differently and has no SIGPOLL.
  (define signal-numbers
    (append '(("kill" . 9) ("int" . 2) ("abrt" . 6) ("fpe" . 8) ("ill" . 4) ("segv" . 11) ("term" . 15) ("alrm" . 14)
              ("hup" . 1) ("pipe" . 13) ("quit" . 3) ("ttin" . 21) ("ttou" . 22) ("prof" . 27) ("trap" . 5)
              ("vtlarm" . 26) ("xcpu" . 24) ("xfsz" . 25))
            (if macos?
                '(("usr1" . 30) ("usr2" . 31) ("chld" . 20) ("cont" . 19) ("stop" . 17) ("tstp" . 18) ("bus" . 10)
                  ("sys" . 12) ("urg" . 16))
                '(("usr1" . 10) ("usr2" . 12) ("chld" . 17) ("cont" . 18) ("stop" . 19) ("tstp" . 20) ("bus" . 7)
                  ("poll" . 29) ("sys" . 31) ("urg" . 23)))))
  (define (signal-number kw)
    (cond [(assoc (jkw-name kw) signal-numbers) => cdr]
          [else (jfail "undefined signal ~a" ($describe kw))]))
  (define-cfun ($os/sigaction sig . opt) (1 3 any) (sandbox-assert sb-signal)
    (when windows? (jfail "unsupported on this platform"))
    (arg:keyword 0 sig)
    (let ([sig (signal-number sig)] [handler (if (pair? opt) (car opt) jnil)]
          [intr? (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) jnil)])
      (check-arg (? function) 1 handler)
      (check-arg (? boolean) 2 intr?)
      (load-libc!)
      (set! signals? #t)
      (with-signals
        (set! signal-handlers
          (cons (cons sig (vector (and (not (eq? handler jnil)) handler) (eq? intr? #t) (this-loop)))
                (remp (lambda (p) (fx= (car p) sig)) signal-handlers))))
      (register-signal-handler sig signal-posted!)
      ;; SA_RESTART, which sigaction gets there and Chez leaves out.
      ((foreign-procedure "siginterrupt" (int int) int) sig 0)
      (signal-mask! sig #f)
      jnil))
  ;; Chez catches or ignores these signals, which Janet leaves alone: left so, an interrupted
  ;; program would go on, and the processes it starts would ignore SIGPIPE too.
  (define (default-signals!)
    (unless windows?
      (load-libc!)
      (for-each (lambda (name) ((foreign-procedure "signal" (int uptr) uptr) (cdr (assoc name signal-numbers)) 0))
                '("int" "quit" "ill" "fpe" "bus" "segv" "pipe"))))
  ;; Timers: ev.c's binary heap on the wake time in whole milliseconds, so tasks due in the
  ;; same millisecond wake in Janet's order. An entry is (when . x), x being a deadline (dline)
  ;; or (fiber . request) for a sleeping task, which is stale once the fiber waits on another.
  (define (now-ms) (let ([t (current-time 'time-monotonic)]) (+ (* (time-second t) 1000) (quotient (time-nanosecond t) 1000000))))
  (define (ts-delta ts secs)
    (cond [(and (flonum? secs) (or (flnan? secs) (fl= secs +inf.0))) (most-positive-fixnum)]
          [(<= secs 0) ts]
          [else (min (most-positive-fixnum) (+ ts (exact (floor (+ (* secs 1000) 0.5)))))]))
  (define (timer-pending?) (and (pair? timers) (fx> (car timers) 0)))
  (define (timer-when) (car (vector-ref (cdr timers) 0)))
  (define (add-timer! at x)
    (timer-room!)
    (let* ([v (cdr timers)] [n (car timers)])
      (vector-set! v n (cons at x))
      (set-car! timers (fx+ n 1))
      (let up ([i n])
        (when (fx> i 0)
          (let* ([p (fxsrl (fx- i 1) 1)] [e (vector-ref v i)] [pe (vector-ref v p)])
            (unless (<= (car pe) (car e)) (vector-set! v i pe) (vector-set! v p e) (up p)))))))
  (define (timer-room!)
    (cond [(null? timers) (set! timers (cons 0 (make-vector 8 #f)))]
          [(fx= (car timers) (vector-length (cdr timers)))
           (let ([v (make-vector (fx* 2 (car timers)) #f)])
             (do ([i 0 (fx+ i 1)]) ((fx= i (car timers))) (vector-set! v i (vector-ref (cdr timers) i)))
             (set-cdr! timers v))]))
  ;; Removes the soonest timer and returns its x.
  (define (timer-pop!)
    (let* ([v (cdr timers)] [n (fx- (car timers) 1)] [top (vector-ref v 0)])
      (vector-set! v 0 (vector-ref v n))
      (vector-set! v n #f)
      (set-car! timers n)
      (let down ([i 0])
        (let* ([l (fx+ (fx* 2 i) 1)] [r (fx+ l 1)]
               [m (if (and (fx< l n) (< (car (vector-ref v l)) (car (vector-ref v i)))) l i)]
               [m (if (and (fx< r n) (< (car (vector-ref v r)) (car (vector-ref v m)))) r m)])
          (unless (fx= m i)
            (let ([t (vector-ref v i)]) (vector-set! v i (vector-ref v m)) (vector-set! v m t))
            (down m))))
      (cdr top)))
  (define ($ev/call f . args) ($ev/go (lambda () (if (procedure? f) (begin (set! jtf-ta f) (apply f args)) ($apply-ds f args)))))   ; a tail call in boot.janet
  (define ($ev/sleep secs)
    (unless (real? secs) (jfail "bad slot #0, expected number, got ~a" ($describe secs)))
    (await (list 'sleep (ts-delta (now-ms) secs))))
  (define-cfun $ev/chan (0 1 (? nat))
    (case-lambda
      [() ($ev/chan 0)]
      [(cap) (make-jchan (if (eq? cap jnil) 0 cap) (q-new) (q-new) (q-new) #f)]))
  (define (chan-check who c) (unless (jchan? c) (jfail "bad slot #0, expected core/channel, got ~a" ($describe c))))
  (define (queue-push l x) (append l (list x)))
  (define ($ev/count c)
    (if (jtchan? c) (with-tchan c (q-count (jtchan-items c))) (begin (chan-check 'ev/count c) (q-count (jchan-items c)))))
  (define ($ev/capacity c)
    (if (jtchan? c) (jtchan-capacity c) (begin (chan-check 'ev/capacity c) (jchan-capacity c))))
  (define ($ev/full c) (>= ($ev/count c) ($ev/capacity c)))
  ;; Give: hand the value to a waiting taker, or queue it; a giver blocks while the queue
  ;; holds more than the capacity, and wakes when a taker makes room.
  ;; A task waiting in ev/select sits in the queues of every channel it names, as one `selw`
  ;; (holding the task, root-fiber, not the nested fiber that selects)
  ;; shared between them; the first give, take or close that reaches it completes it (marks
  ;; it done and wakes the task with the select result), and the others skip it.
  (define-record-type selw (fields fiber flag chan value) (sealed #t))   ; flag: a box shared by one select
  (define (selw-done? w) (unbox (selw-flag w)))
  (define (selw-complete! w result)
    (set-box! (selw-flag w) #t)
    (let* ([fb (selw-fiber w)] [req (jfiber-wait fb)])
      ;; A select that also polls thread channels leaves the pollers now.
      (when (and req (eq? (car req) 'mselect)) (set! pollers (remp (lambda (p) (eq? (car p) fb)) pollers)))
      (schedule! fb result)))
  ;; Pops the first waiter that is not a finished select, or #f.
  (define (q-pop-live! q)
    (let loop ()
      (cond [(q-empty? q) #f]
            [else (let ([x (q-pop! q)]) (if (and (selw? x) (selw-done? x)) (loop) x))])))
  (define (q-has-live? q) (exists (lambda (x) (not (and (selw? x) (selw-done? x)))) (q-list q)))
  ;; Give: hand the value to a waiting taker, or queue it; a giver blocks while the queue
  ;; holds more than the capacity, and wakes when a taker makes room.
  (define ($ev/give c v)
    (coerce-fail "give to channel")
    (cond [(jtchan? c) (tchan-give c v)]
          [(not (jchan? c)) (chan-check 'ev/give c)]
          [(jchan-closed? c) (jfail "cannot write to closed channel")]
          [(q-pop-live! (jchan-takers c))
           => (lambda (t)
                (if (selw? t) (selw-complete! t (vector ($kw "take") c v)) (schedule! t v))
                c)]
          [else
           (q-push! (jchan-items c) v)
           (if (> (q-count (jchan-items c)) (jchan-capacity c)) (await (list 'give c)) c)]))
  ;; Wakes one blocked giver after a take made room; a select giver's value joins the queue.
  (define (wake-giver! c)
    (let ([g (q-pop-live! (jchan-givers c))])
      (cond [(not g) (void)]
            [(selw? g) (q-push! (jchan-items c) (selw-value g)) (selw-complete! g (vector ($kw "give") c))]
            [else (schedule! g c)])))
  ;; ev/take always suspends, as in ev.c: a value that is ready (or nil, from a closed
  ;; channel) is handed back by scheduling the taker behind any writer it woke.
  (define ($ev/take c)
    (coerce-fail "take from channel")
    (cond [(jtchan? c) (tchan-take c)]
          [(not (jchan? c)) (chan-check 'ev/take c)]
          [(jchan-closed? c) (await (list 'now jnil))]
          [(not (q-empty? (jchan-items c)))
           (let ([v (q-pop! (jchan-items c))])
             (wake-giver! c)
             (await (list 'now v)))]
          [(let ([g (q-pop-live! (jchan-givers c))])
             ;; Only a select giver can wait on an empty queue (an unbuffered channel).
             (and g (selw? g) g))
           => (lambda (g) (selw-complete! g (vector ($kw "give") c)) (await (list 'now (selw-value g))))]
          [else (await (list 'take c))]))
  (define ($ev/chan-close c)
    (cond [(jtchan? c) (tchan-close c)]
          [else (chan-check 'ev/chan-close c) (close-chan! c)])
    c)
  (define (close-chan! c)
    (unless (jchan-closed? c)
      (jchan-closed?-set! c #t)
      (for-each (lambda (w)
                  (cond [(not (selw? w)) (schedule! w jnil)]
                        [(not (selw-done? w)) (selw-complete! w (vector ($kw "close") c))]))
                (append (q-list (jchan-takers c)) (q-list (jchan-givers c))))
      (q-reset! (jchan-takers c) '()) (q-reset! (jchan-givers c) '())))
  ;; (ev/select & clauses): each clause is a channel (take) or [channel value] (give). Returns
  ;; [:take chan value], [:give chan] or [:close chan] for the first clause that can proceed,
  ;; waiting until one can.
  (define ($ev/select . clauses)
    (define (give-clause? cl) (and ($tuple? cl) (let ([c ($get cl 0)]) (or (jchan? c) (jtchan? c)))))
    (define (threaded? cl) (jtchan? (if (jtchan? cl) cl ($get cl 0))))
    ;; As cfun_channel_choice: an indexed clause of length 2 has its channel checked as slot 0
    ;; of the clause, anything else as the channel in argument slot i.
    (let loop ([cs clauses] [i 0])
      (unless (null? cs)
        (let ([cl (car cs)])
          (unless (or (jchan? cl) (jtchan? cl) (give-clause? cl))
            (if (and (or ($tuple? cl) (jarray? cl)) (eqv? ($length cl) 2))
                (jfail "bad slot #0, expected core/channel, got ~a" ($describe ($get cl 0)))
                (jfail "bad slot #~a, expected core/channel, got ~a" i ($describe cl)))))
        (loop (cdr cs) (fx+ i 1))))
    (coerce-fail "select from channel")
    (cond
     [(and (pair? clauses) (for-all threaded? clauses)) (tchan-select clauses)]
     ;; Thread channels beside plain ones: try every clause; else wait in the plain channels'
     ;; queues as below, and poll the thread channels. Whichever completes first sets the flag.
     [(exists threaded? clauses)
      (or (exists (lambda (cl) (if (threaded? cl) (tchan-try-clause cl) (chan-try-clause cl))) clauses)
          (let ([flag (box #f)] [tcls (filter threaded? clauses)])
            (for-each (lambda (cl)
                        (cond [(threaded? cl) (void)]
                              [(jchan? cl) (q-push! (jchan-takers cl) (make-selw root-fiber flag cl #f))]
                              [else (q-push! (jchan-givers ($get cl 0)) (make-selw root-fiber flag ($get cl 0) ($get cl 1)))]))
                      clauses)
            (await (list 'mselect flag
                         (lambda ()
                           (cond [(unbox flag) 'stale]
                                 [(exists tchan-try-clause tcls) => (lambda (r) (set-box! flag #t) r)]
                                 [else #f]))))))]
     [else
    (let try ([cs clauses])
      (if (null? cs)
          ;; Nothing ready: wait on every clause at once.
          (let ([flag (box #f)])
            (for-each (lambda (cl)
                        (if (jchan? cl)
                            (q-push! (jchan-takers cl) (make-selw root-fiber flag cl #f))
                            (q-push! (jchan-givers ($get cl 0)) (make-selw root-fiber flag ($get cl 0) ($get cl 1)))))
                      clauses)
            (await (list 'select flag)))
          (let ([cl (car cs)])
            (if (jchan? cl)
                ;; A ready item, or room for one, is taken or given at once; a waiting task
                ;; on the other side is met by way of the event loop (cfun_channel_choice).
                (cond [(jchan-closed? cl) (vector ($kw "close") cl)]
                      [(not (q-empty? (jchan-items cl)))
                       (let ([v (q-pop! (jchan-items cl))]) (wake-giver! cl) (vector ($kw "take") cl v))]
                      [(q-has-live? (jchan-givers cl)) (vector ($kw "take") cl ($ev/take cl))]
                      [else (try (cdr cs))])
                (let ([c ($get cl 0)])
                  (cond [(jchan-closed? c) (vector ($kw "close") c)]
                        [(< (q-count (jchan-items c)) (jchan-capacity c)) ($ev/give c ($get cl 1)) (vector ($kw "give") c)]
                        [(q-has-live? (jchan-takers c)) ($ev/give c ($get cl 1)) (await (list 'now (vector ($kw "give") c)))]
                        [else (try (cdr cs))]))))))]))
  ;; One ev/select clause on a plain channel, without waiting: its result, or #f.
  (define (chan-try-clause cl)
    (if (jchan? cl)
        (cond [(jchan-closed? cl) (vector ($kw "close") cl)]
              [(not (q-empty? (jchan-items cl)))
               (let ([v (q-pop! (jchan-items cl))]) (wake-giver! cl) (vector ($kw "take") cl v))]
              [(let ([g (q-pop-live! (jchan-givers cl))]) (and g (selw? g) g))
               => (lambda (g) (selw-complete! g (vector ($kw "give") cl)) (vector ($kw "take") cl (selw-value g)))]
              [else #f])
        (let ([c ($get cl 0)] [v ($get cl 1)])
          (cond [(jchan-closed? c) (vector ($kw "close") c)]
                [(q-pop-live! (jchan-takers c))
                 => (lambda (t)
                      (if (selw? t) (selw-complete! t (vector ($kw "take") c v)) (schedule! t v))
                      (vector ($kw "give") c))]
                [(< (q-count (jchan-items c)) (jchan-capacity c)) (q-push! (jchan-items c) v) (vector ($kw "give") c)]
                [else #f]))))
  (define ($ev/rselect . clauses)
    ;; ev/select with the clauses tried in random order.
    (let ([v (list->vector clauses)])
      (do ([i (fx- (vector-length v) 1) (fx- i 1)]) ((fx< i 1))
        (let* ([j (random (fx+ i 1))] [t (vector-ref v i)]) (vector-set! v i (vector-ref v j)) (vector-set! v j t)))
      (apply $ev/select (vector->list v))))
  (define-cfun ($ev/cancel fb err) (2 2 fiber)
    (when (fx= (jfiber-sched fb) 0) (jfail "cannot cancel non-task fiber"))
    (let ([w (jfiber-wait fb)])
      (when w (unpark! fb w))
      (schedule! fb (make-cancel-token err))
      fb))
  (define (unpark! fb w)
    (case (car w)
      [(take) (q-remove! (jchan-takers (cadr w)) fb)]
      [(give) (q-remove! (jchan-givers (cadr w)) fb)]
      [(sleep) (void)]   ; its timer is stale now
      [(select) (set-box! (cadr w) #t)]
      [(poll) (set! pollers (remp (lambda (p) (eq? (car p) fb)) pollers))]
      [(mselect) (set-box! (cadr w) #t) (set! pollers (remp (lambda (p) (eq? (car p) fb)) pollers))]
      [else (void)]))
  (define (park! fb req)
    (unless (jfiber-wait fb) (set! parked (fx+ parked 1)))
    (jfiber-wait-set! fb req)
    (case (car req)
      [(sleep) (add-timer! (cadr req) (cons fb req))]
      [(take) (q-push! (jchan-takers (cadr req)) fb)]
      [(give) (q-push! (jchan-givers (cadr req)) fb)]
      [(select) (void)]   ; already queued on its channels
      [(poll) (set! pollers (cons (cons fb (cadr req)) pollers))]
      [(mselect) (set! pollers (cons (cons fb (caddr req)) pollers))]   ; also queued on its plain channels
      [(now) (schedule! fb (cadr req))]
      [(nothing) (void)]))
  ;; Runs a task until it waits or ends (ev.c janet_loop1). Errors in a top-level form end the
  ;; program; those in main and in other tasks are reported on stderr and the loop goes on.
  (define report-task-error
    (case-lambda
      [(v) (report-task-error v '())]
      [(v frames)
       (flush-output-port (current-output-port))
       (let ([e (current-error-port)])
         (display "error: " e) (display (error-text v) e) (newline e)
         (display-frames frames e) (flush-output-port e))]))
  (define (step! fb v root)
    (if (and (not (eq? fb root)) (memq (jfiber-status fb) terminal-statuses))
        ;; janet_loop1 resuming a finished task (one cancelled after it ended): the resume
        ;; fails without changing the fiber, and the error goes to its supervisor as usual.
        (let ([sup (jfiber-sup fb)] [msg (format "cannot resume fiber with status :~a" (jfiber-status fb))])
          (if (and sup (logbit? sig-error (jfiber-mask fb)))
              (chan-push-nowait! sup (supervisor-event fb sup sig-error))
              (begin (flush-output-port (current-output-port)) ($debug/stacktrace fb msg ""))))
        (step-live! fb v root)))
  (define (step-live! fb v root)
    (define (run) (resume-with fb v))
    (define (signal) (or (jfiber-sig fb) 0))
    (set! await-request #f)
    (if (eq? fb root)
        ;; shell.c: an error in main leaves the other tasks running; one in a top-level form
        ;; reaches the event loop's handler, which ends the program. resume-with would raise
        ;; both, and a handler for each step costs too much.
        (let ([r (resume-raw fb v)])
          (cond [(not (fx= (signal) sig-error)) (jfiber-last-set! fb r)]
                [main-call (report-root-error (jfiber-error fb)) (set! exit-status 1)]
                [else (raise (jfiber-error fb))])
          (unless (memv (signal) (list 0 sig-await sig-interrupt sig-error)) (root-signal! fb r))
          (cond [(fx= (signal) sig-await) (suspend! fb)]
                [(memq (jfiber-status fb) '(pending interrupted)) (schedule! fb jnil)]))
        (let* ([masked? (lambda (sig) (logbit? sig (jfiber-mask fb)))] [sup (jfiber-sup fb)]
               ;; The usual case: the task's mask stops its errors at resume-with, so no handler
               ;; (and no continuation capture) is needed per step.
               [r (if (masked? sig-error) (run) (guard (c [#t (jerror-value c)]) (run)))]
               [sig (signal)]
               ;; Such a task stays suspended until something schedules it (ev/cancel, a
               ;; deadline, what an await waits on), and keeps the loop alive.
               [suspended? (or (fx= sig sig-await) (fx= sig sig-yield) (fx= sig sig-interrupt))])
          (cond [(and sup (or (fx= sig 0) (masked? sig))) (chan-push-nowait! sup (supervisor-event fb sup sig))]
                [(or suspended? (and (fx= sig 0) (not (left? fb)))) (void)]
                [(fx= sig sig-error) (report-task-error r (chain-frames fb))]
                [else (flush-output-port (current-output-port)) ($debug/stacktrace fb r "")])
          (cond [(fx= sig sig-interrupt) (schedule! fb jnil)]   ; janet_loop
                [suspended? (suspend! fb)]))))
  (define (suspend! fb)
    (let ([req (or await-request '(nothing))]) (set! await-request #f) (park! fb req)))
  ;; A yield or another signal that nothing in the program caught. From a top-level form it ends
  ;; the program, as run-context and dofile do; from main it is reported, and the signal is the
  ;; exit status unless it was a yield (main.c).
  (define (root-signal! fb v)
    (flush-output-port (current-output-port))
    ($debug/stacktrace fb v "")
    (if main-call
        (unless (eq? (jfiber-status fb) 'pending) (set! exit-status (jfiber-sig fb)))
        (begin (flush-std-ports!) (exit (if (fx< (jfiber-sig fb) (sig-user 5)) 1 (jfiber-sig fb))))))
  (define exit-status 0)
  ;; Tasks waiting on the OS (a pipe to read, a process to end): (fiber . check), where check
  ;; returns #f while the task must keep waiting, or the value to resume it with.
  ;; Inside a task: the check's value, waiting (and letting other tasks run) until it has one.
  (define (await-poll check) (or (check) (await (list 'poll check))))
  (define (run-pollers!)
    (let ([waiting pollers])
      (set! pollers '())
      (for-each (lambda (p) (let ([v ((cdr p))])
                             (cond [(eq? v 'stale) (void)]   ; an ev/select finished by a plain channel
                                   [v (schedule! (car p) v)]
                                   [else (set! pollers (cons p pollers))])))
                (reverse waiting))))
  (define (sleep-seconds wait)
    (when (> wait 0)
      (sleep (make-time 'time-duration (exact (floor (* (- wait (floor wait)) 1e9))) (exact (floor wait))))))
  ;; A signal ends the sleep, but not one that comes just before it starts.
  (define (loop-sleep wait) (sleep-seconds (if signals? (min wait 0.05) wait)))
  (define (until-timer) (- (/ (timer-when) 1000.0) (now)))
  ;; janet_loop1 schedules every timer due by now, then runs the scheduled tasks.
  (define (wake-timers!)
    (let ([t (now-ms)])
      (let loop ()
        (when (and (timer-pending?) (<= (timer-when) t))
          (let ([x (timer-pop!)])
            (cond [(dline? x)
                   (when (fiber-unfinished? (dline-tocheck x)) ($ev/cancel (dline-tocancel x) "deadline expired"))]
                  [(eq? (jfiber-wait (car x)) (cdr x)) (schedule! (car x) jnil)]))
          (loop)))))
  (define (run-loop root)
    (let loop ()
      (cond [(and sig-interrupt? (signals-waiting?)) (take-signals!) (loop)]
            [(pair? ready)
             (let* ([e (car ready)] [fb (car e)])
               (set! ready (cdr ready))
               (jfiber-canceled?-set! fb #f)
               (when (fx= (cddr e) (jfiber-sched fb))
                 (step! fb (cadr e) root)
                 (unless (fiber-unfinished? fb) (active-task-remove! fb)))
               (loop))]
            [(signals-waiting?) (take-signals!) (loop)]
            [(begin (drop-stale-timers!) #f) (void)]
            [(pair? pollers)
             (run-pollers!)
             ;; A signal from before what they found is ahead of it in Janet's self-pipe.
             (when (signals-waiting?) (take-signals!))
             (when (null? ready)
               ;; Nothing became ready: wait a millisecond, or less if a timer is due sooner.
               (sleep-seconds (if (timer-pending?) (min 0.001 (until-timer)) 0.001)))
             (wake-timers!)
             (loop)]
            [(timer-pending?)
             (loop-sleep (until-timer))
             (wake-timers!)
             (loop)]
            ;; Only tasks waiting on channels remain, and nothing can wake them: Janet
            ;; waits forever here rather than exiting, and so does this loop.
            [(fx> parked 0) (loop-sleep 3600) (loop)]
            [else (void)])))
  ;; ---- threads ----------------------------------------------------------------------
  ;; ev/thread runs a task on a new OS thread with an event loop of its own. Janet threads
  ;; share no heap and pass values by marshalling; here the value given to the thread and
  ;; every value sent over a thread channel is deep-copied instead (arrays, tables, buffers,
  ;; tuples, structs). Functions, fibers and abstract values cannot be copied and are shared,
  ;; so state a thread function closes over is shared with the thread that made it.
  ;; Each thread writes through its own stdout and stderr ports, flushed whenever it hands
  ;; something to another thread, so output keeps the order the threads' messages impose.
  (define (thread-copy x)
    (let ([seen (make-eq-hashtable)])
      (let copy ([x x])
        (cond [(or (eq? x jnil) (boolean? x) (number? x) (string? x) (symbol? x) (jkw? x) (null? x)) x]
              [(hashtable-ref seen x #f)]
              [(vector? x)
               (let ([v (vector-map copy x)]) (if (immutable-vector? x) (vector->immutable-vector v) v))]
              [(pair? x) (cons (copy (car x)) (copy (cdr x)))]
              [(jarray? x)
               (let* ([n (jarray-count x)] [a (make-jarray (make-vector n jnil) n)])
                 (hashtable-set! seen x a)
                 (do ([i 0 (fx+ i 1)]) ((fx= i n) a)
                   (vector-set! (jarray-data a) i (copy (vector-ref (jarray-data x) i)))))]
              [(jbuffer? x) (let ([b (make-jbuffer (bytes-of 0 x) (jbuffer-len x))]) (hashtable-set! seen x b) b)]
              [(struct? x)
               (let ([s (struct-begin (dict-size x))])
                 (dict-each x (lambda (k v) (struct-put! s (copy k) (copy v) #t)))
                 (let ([p (jdict-proto x)]) (when p (jdict-proto-set! s (copy p))))
                 (struct-end s))]
              [(jdict? x)
               (let ([t (table-of-kind (jdict-kind x) (dict-size x))])
                 (hashtable-set! seen x t)
                 (let ([p (jdict-proto x)]) (when p (jdict-proto-set! t (copy p))))
                 (dict-each x (lambda (k v) (tset! t (copy k) (copy v))))
                 t)]
              ;; As janet_chanat_marshal: a plain channel arrives as a copy, holding copies of
              ;; its values, with no pending takers or givers.
              [(jchan? x)
               (let* ([q (q-new)] [c (make-jchan (jchan-capacity x) q (q-new) (q-new) (jchan-closed? x))])
                 (hashtable-set! seen x c)
                 (for-each (lambda (v) (q-push! q (copy v))) (jq-head (jchan-items x)))
                 c)]
              [else x]))))
  ;; Thread channels: a locked queue. A task waits on one by polling (see await-poll), so a
  ;; wakeup across threads takes up to a millisecond.
  (define-record-type jtchan (fields lock capacity items (mutable closed?)) (nongenerative janet-thread-channel))
  (define-cfun $ev/thread-chan (0 1 (? nat))
    (case-lambda
      [() ($ev/thread-chan 0)]
      [(cap) (make-jtchan (make-mutex) (if (eq? cap jnil) 0 cap) (q-new) #f)]))
  (define-syntax with-tchan
    (syntax-rules () [(_ c body ...) (with-mutex (jtchan-lock c) body ...)]))
  (define (tchan-push! c v)
    (with-tchan c
      (when (jtchan-closed? c) (jfail "cannot write to closed channel"))
      (q-push! (jtchan-items c) v)))
  (define (tchan-give c v)
    (let ([v (thread-copy v)])
      (flush-std-ports!)
      (tchan-push! c v)
      (await-poll (lambda () (with-tchan c (or (jtchan-closed? c) (<= (q-count (jtchan-items c)) (jtchan-capacity c))))))
      c))
  ;; Pops a value as (list v), or (list nil) from a closed channel, even one still holding
  ;; values (ev.c janet_channel_pop_with_lock); #f while there is none.
  (define (tchan-try-take c)
    (with-tchan c
      (cond [(jtchan-closed? c) (list jnil)]
            [(not (q-empty? (jtchan-items c))) (list (q-pop! (jtchan-items c)))]
            [else #f])))
  (define (tchan-take c)
    (flush-std-ports!)
    (car (await-poll (lambda () (tchan-try-take c)))))
  (define (tchan-close c) (with-tchan c (jtchan-closed?-set! c #t)) c)
  ;; ev/select over thread channels only: polls every clause until one can proceed. A give
  ;; clause proceeds while the queue holds fewer than (max capacity 1) values.
  (define (tchan-select clauses)
    (await-poll (lambda () (exists tchan-try-clause clauses))))
  ;; One ev/select clause on a thread channel, without waiting: its result, or #f.
  (define (tchan-try-clause cl)
    (if (jtchan? cl)
        (with-tchan cl
          (cond [(not (q-empty? (jtchan-items cl))) (vector ($kw "take") cl (q-pop! (jtchan-items cl)))]
                [(jtchan-closed? cl) (vector ($kw "close") cl)]
                [else #f]))
        (let ([c ($get cl 0)])
          (with-tchan c
            (cond [(jtchan-closed? c) (vector ($kw "close") c)]
                  [(< (q-count (jtchan-items c)) (max (jtchan-capacity c) 1))
                   (q-push! (jtchan-items c) (thread-copy ($get cl 1)))
                   (vector ($kw "give") c)]
                  [else #f])))))
  (define (reset-loop-state!) (reset-thread-locals!))
  ;; The new thread's body: runs main as the only task of a fresh event loop. done is a
  ;; thread channel that receives one value when the loop ends.
  (define (thread-main main value task-id? sup done)
    (reset-loop-state!)
    (open-std-ports!)
    (let ([fb (if (jfiber? main)
                  main
                  (make-jfiber main (apply bits sig-error (map sig-user '(0 1 2 3 4))) #f #f 'new #f jnil #f #f #f #f))])
      (unless (jfiber-env fb) (jfiber-env-set! fb (new-table)))
      (when task-id? (tset! (jfiber-env fb) ($kw "task-id") value))
      (when sup (jfiber-sup-set! fb sup))
      (run-event-loop (lambda () (schedule! fb value) #f)))
    (flush-std-ports!)
    (tchan-push! done #t))
  ;; (ev/thread main &opt value flags supervisor): flags :n (return nil at once instead of
  ;; waiting for the thread to end) and :t (value is also the task-id); :a and :c are accepted
  ;; and do nothing. The supervisor must be a thread channel.
  (define-cfun ($ev/thread main . opt) (1 4) (sandbox-assert sb-threads)
    (let* ([value (if (pair? opt) (car opt) jnil)]
           [flags (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) jnil)]
           [sup (if (and (pair? opt) (pair? (cdr opt)) (pair? (cddr opt))) (caddr opt) jnil)]
           [fl (if (and (pair? opt) (pair? (cdr opt))) (begin (arg:keyword 2 flags) (jkw-name flags)) "")])
      (cond [(procedure? main)
             (unless (logtest (jfn-mask main) 3) (jfail "function must take 0 or 1 arguments"))]
            [(not (jfiber? main)) (jfail "bad slot #0, expected fiber, got ~a" ($describe main))])
      (for-each (lambda (c) (unless (memv c '(#\n #\a #\c #\t)) (jfail "unexpected flag ~a, expected one of \"nact\"" c))) (string->list fl))
      (let ([sup (cond [(jtchan? sup) sup]
                       [(eq? sup jnil) (let ([s (and root-fiber (jfiber-sup root-fiber))]) (and (jtchan? s) s))]
                       [else (jfail "ev/thread: supervisor must be a thread channel (ev/thread-chan), got ~a" ($describe sup))])]
            [value (thread-copy value)]
            [done ($ev/thread-chan 1)])
        (flush-std-ports!)
        (fork-thread (lambda () (thread-main main value (memv #\t (string->list fl)) sup done)))
        (if (memv #\n (string->list fl))
            ;; A bare task waits for the thread, keeping this loop alive until it ends.
            (schedule! (make-jfiber (lambda () (tchan-take done) jnil) (bits sig-error) #f #f 'new #f jnil #f #f #f #f) jnil)
            (tchan-take done))
        jnil)))

  ;; ---- entry point ----------------------------------------------------------------
  (define (open-std-ports!)
    (current-output-port (transcoded-port (standard-output-port (buffer-mode block)) latin1))
    (current-error-port (transcoded-port (standard-error-port (buffer-mode block)) latin1)))
  (define (flush-std-ports!)
    (flush-output-port (current-output-port))
    (flush-output-port (current-error-port)))
  ;; Runs this thread's event loop until no task is left; start! schedules the first task and
  ;; returns the root task (whose errors end the program), or #f for none.
  (define (run-event-loop start!)
    (with-exception-handler fiber-error-handler
      (lambda ()
        ;; A full continuation, re-entered once per new fiber to run its body (see base-launch).
        (let ([job (call/cc (lambda (k) (set! base-launch k) #f))])
          (if job
              (let ([fb (car job)]) ((jfiber-caller fb) (fiber-body fb (cdr job))))
              (run-loop (start!)))))))
  ;; `file` is the source path given to janetc, which Janet's runner puts in :current-file
  ;; (boot.janet dofile); :executable is argv[0], as shell.c sets it.
  ;; The janet-compatible CLI janetc builds (janetc/cli/janet.janet) stands in for janet in
  ;; (dyn :executable): $JANETC_JANET when set, else the path the driver baked into the program
  ;; (set-janet-executable!) when that file exists, else argv[0].
  (define baked-janet #f)
  (define (set-janet-executable! p) (set! baked-janet p))
  (define (janet-executable)
    (let ([env (getenv "JANETC_JANET")])
      (cond [(and env (not (string=? env ""))) env]
            [(and baked-janet (file-exists? baked-janet)) baked-janet]
            [else #f])))
  ;; The dynamic bindings cli-main sets before it runs a program.
  (define (put-cli-dyns!)
    (define (set-dyn! k v) ($put $root-env ($kw k) v))
    (define (env-var name) (let ([v (getenv name)]) (and v (not (string=? v "")) (from-native v))))   ; getenv-alias
    (let ([color? (and (not (env-var "NO_COLOR")) (not (fx= 0 (c-isatty 1))) (not (fx= 0 (c-isatty 2))))])
      (set-dyn! "syspath" (default-syspath))
      (set-dyn! "profilepath" (or (env-var "JANET_PROFILE") jnil))
      (set-dyn! "pretty-format" (if color? "%.20Q" "%.20q"))
      (when color?
        (set-dyn! "err-color" #t)
        (set-dyn! "doc-color" #t))))
  ;; The call of the program's main function, set by its last top-level form, or #f.
  (define main-call #f)
  (define (jset-main! f) (set! main-call f))
  ;; Ends the program's top-level forms (lower.sls, exit-check).
  (define program-end #f)
  (define (jend-program!) (program-end jnil))
  (define (jmain thunk . file)
    (default-signals!)
    (open-std-ports!)
    (fill-core-registry!)
    (put-cli-dyns!)
    (let ([cl (command-line)])
      (when (and (pair? cl) (string? (car cl)))
        ;; In the root environment, as cli-main puts them, so modules see them too.
        ($put $root-env ($kw "executable") (or (janet-executable) (car cl)))
        ;; :args holds the program path and its arguments, as for a script run by janet.
        (let ([args (list->jarray (filter string? cl))])
          ($put $root-env ($kw "args") args)
          (tset! top-env ($kw "args") args))))
    (when (pair? file)
      (tset! top-env ($kw "source") (car file))
      (tset! top-env ($kw "current-file") (car file)))
    (run-event-loop
      (lambda ()
        (let ([root (make-jfiber (lambda ()
                                    (let ([r (call/1cc (lambda (k) (set! program-end k) (thunk)))])
                                      (if main-call (call/1cc (lambda (k) (jform-end! k) (main-call))) r))) 0 #f #f 'new #f jnil #f top-env #f #f)])
          (set! program-fiber root)
          (schedule! root jnil)
          root)))
    (flush-std-ports!)
    (unless (eqv? exit-status 0) (exit exit-status)))

  ;; ---- core library tail (C functions of Janet's corelib, math, array, buffer, table) -------
  (define ($cmp a b) (jcompare a b))
  ;; janet_next: keys in iteration order; nil starts and ends the walk.
  (define $next
    (case-lambda
      [(ds) ($next ds jnil)]
      [(ds k)
       (cond [(jfiber? ds) (if (fiber-step! ds) 0 jnil)]
             [(jdict? ds) (dict-next ds k)]
             [(jext? ds) (let ([f (jext-op ds 6)]) (if f (f ds k) jnil))]
             ;; capi.c janet_nextmethod: the names of an abstract's methods.
             [(abstract? ds)
              (let ([names (or (abstract-methods ds) '())] [n (and (jkw? k) (jkw-name k))])
                (let ([rest (if (eq? k jnil) names (let ([m (and n (member n names))]) (if m (cdr m) '())))])
                  (if (null? rest) jnil ($kw (car rest)))))]
             [(or (jarray? ds) (vector? ds) (list? ds) (string? ds) (jbuffer? ds) (symbol? ds) (jkw? ds))
              (let* ([k (jkey k)] [i (cond [(eq? k jnil) 0] [(and (fixnum? k) (fx<= -2147483648 k 2147483647)) (+ k 1)] [else -1])])
                (if (and (>= i 0) (< i ($length ds))) i jnil))]
             [else (not-iterable ds)])]))
  (define (flo who x) (num-check who x) (inexact x))
  ;; Math results are doubles; integral ones but -0.0 are kept exact within 2^53 so they print and
  ;; index like Janet's.
  (define (jnum x)
    (if (and (flonum? x) (fl< (flabs x) 9007199254740992.0))
        (let ([i (flonum->fixnum x)])
          (if (and (fl= (fixnum->flonum i) x) (not (and (eq? i 0) (eqv? x -0.0)))) i x))
        x))
  (define-syntax defmath
    (syntax-rules ()
      [(_ (name who) f) (define (name x) (jnum (f (flo 0 x))))]))
  ;; An integer is its own floor, ceiling...
  (define-syntax defround
    (syntax-rules ()
      [(_ name f) (define (name x) (if (fixnum? x) x (jnum (f (flo 0 x)))))]))
  (defround $math/floor flfloor)
  (defround $math/ceil flceiling)
  (defround $math/trunc fltruncate)
  (defround $math/round
    (lambda (x) (let ([t (fltruncate x)]) (if (fl>= (flabs (fl- x t)) 0.5) (if (fl< x 0.0) (fl- t 1.0) (fl+ t 1.0)) t))))
  (define ($math/abs x) (if (fixnum? x) (fxabs x) (jnum (flabs (flo 0 x)))))
  (defmath ($math/sqrt math/sqrt) flsqrt)
  (defmath ($math/exp math/exp) flexp)
  (defmath ($math/log math/log) fllog)
  (defmath ($math/sin math/sin) flsin)
  (defmath ($math/cos math/cos) flcos)
  (defmath ($math/tan math/tan) fltan)
  (defmath ($math/asin math/asin) flasin)
  (defmath ($math/acos math/acos) flacos)
  (defmath ($math/atan math/atan) flatan)
  ;; Arguments are checked left to right, as janet_getnumber is called in math.c.
  (define ($math/atan2 y x) (let* ([y (flo 0 y)] [x (flo 1 x)]) (jnum (flatan y x))))
  (define ($math/pow a b) (let* ([a (flo 0 a)] [b (flo 1 b)]) (jnum (flexpt a b))))
  ;; math.c janet_gcd: Euclid's algorithm on doubles with C's fmod, so any numbers work.
  ;; C's own fmod where the C library can be loaded, else its exact definition.
  (define fmod-proc #f)
  (define (c-fmod x y)
    (unless fmod-proc
      (set! fmod-proc (or (guard (c [#t #f]) (load-libm!) (foreign-procedure "fmod" (double double) double)) exact-fmod)))
    (fmod-proc x y))
  (define (exact-fmod x y)
    (let* ([ex (exact x)] [ey (exact y)] [r (- ex (* ey (truncate (/ ex ey))))])
      (if (= r 0) (if (or (fl< x 0.0) (eqv? x -0.0)) -0.0 0.0) (inexact r))))
  (define (fl-gcd x y)
    (cond [(or (flnan? x) (flnan? y)) $math/nan]
          [(or (flinfinite? x) (flinfinite? y)) +inf.0]
          [else (let loop ([x x] [y y]) (if (fl= y 0.0) x (loop y (c-fmod x y))))]))
  (define ($math/gcd a b) (let* ([x (flo 0 a)] [y (flo 1 b)]) (jnum (fl-gcd x y))))
  (define ($math/lcm a b) (let* ([x (flo 0 a)] [y (flo 1 b)]) (jnum (fl* (fl/ x (fl-gcd x y)) y))))
  ;; libm functions with no Chez equivalent, looked up on first use. On macOS and Windows
  ;; they live in the C library itself.
  (define libm-ready #f)
  (define (load-libm!)
    (unless libm-ready
      (load-libc!)
      (for-each (lambda (n) (guard (c [#t #f]) (load-shared-object n))) '("libm.so.6" "libm.so"))
      (set! libm-ready #t)))
  (define-syntax define-libm
    (syntax-rules ()
      [(_ name cname (type ...) ret)
       (define name (let ([p #f]) (lambda args (unless p (load-libm!) (set! p (foreign-procedure cname (type ...) ret))) (apply p args))))]))
  (define-libm c-acosh "acosh" (double) double)
  (define-libm c-asinh "asinh" (double) double)
  (define-libm c-atanh "atanh" (double) double)
  (define-libm c-erf "erf" (double) double)
  (define-libm c-erfc "erfc" (double) double)
  (define-libm c-nextafter "nextafter" (double double) double)
  (define-libm c-frexp "frexp" (double u8*) double)
  (define-libm c-ldexp "ldexp" (double int) double)
  (defmath ($math/acosh math/acosh) c-acosh)
  (defmath ($math/asinh math/asinh) c-asinh)
  (defmath ($math/atanh math/atanh) c-atanh)
  (defmath ($math/erf math/erf) c-erf)
  (defmath ($math/erfc math/erfc) c-erfc)
  ;; The C library's own results, which the approximations from exp and log missed by an ulp.
  (define-libm c-hypot "hypot" (double double) double)
  (define ($math/hypot a b) (let* ([a (flo 0 a)] [b (flo 1 b)]) (jnum (c-hypot a b))))
  (define-libm c-cbrt "cbrt" (double) double)
  (define-libm c-exp2 "exp2" (double) double)
  (define-libm c-expm1 "expm1" (double) double)
  (define-libm c-log10 "log10" (double) double)
  (define-libm c-log2 "log2" (double) double)
  (define-libm c-log1p "log1p" (double) double)
  (define-libm c-sinh "sinh" (double) double)
  (define-libm c-cosh "cosh" (double) double)
  (define-libm c-tanh "tanh" (double) double)
  (defmath ($math/cbrt math/cbrt) c-cbrt)
  (defmath ($math/exp2 math/exp2) c-exp2)
  (defmath ($math/expm1 math/expm1) c-expm1)
  (defmath ($math/log10 math/log10) c-log10)
  (defmath ($math/log2 math/log2) c-log2)
  (defmath ($math/log1p math/log1p) c-log1p)
  (defmath ($math/sinh math/sinh) c-sinh)
  (defmath ($math/cosh math/cosh) c-cosh)
  (defmath ($math/tanh math/tanh) c-tanh)
  (define ($math/next x y) (jnum (c-nextafter (flo 0 x) (flo 1 y))))
  (define ($math/frexp x)
    (let* ([e (make-bytevector 4 0)] [m (c-frexp (flo 0 x) e)])
      (vector (jnum m) (bytevector-s32-native-ref e 0))))
  (define-cfun ($math/ldexp m e) (2 2 number int)
    (jnum (c-ldexp (flo 0 m) e)))
  (define $math/pi (acos -1.0))
  (define $math/e (exp 1.0))
  (define $math/inf +inf.0)
  (define $math/-inf -inf.0)
  ;; C's NAN, with the sign bit clear: it prints as "nan", while 0/0 on x86 gives "-nan".
  (define $math/nan (let ([bv (make-bytevector 8)])
                       (bytevector-u64-set! bv 0 #x7ff8000000000000 (endianness big))
                       (bytevector-ieee-double-ref bv 0 (endianness big))))
  (define $math/int-min -9007199254740992)
  (define $math/int-max 9007199254740992)
  (define $math/int32-min -2147483648)
  (define $math/int32-max 2147483647)
  ;; JANET_CURRENT_CONFIG_BITS of a default 64-bit build: nanboxed, multi-threaded, no pointer shift.
  (define $janet/config-bits 1)
  ;; Janet's core/rng (math.c): Marsaglia's xorwow with Janet's seeding, so seeded sequences
  ;; match Janet's. The default generator behind math/random starts from seed 0 as in vm.c.
  (define-record-type jrng (fields (mutable a) (mutable b) (mutable c) (mutable d) (mutable counter))
    (nongenerative janet-rng))
  (define (u32 x) (bitwise-and x #xffffffff))
  (define (rng-u32! r)
    (let* ([t (jrng-d r)] [s (jrng-a r)])
      (jrng-d-set! r (jrng-c r))
      (jrng-c-set! r (jrng-b r))
      (jrng-b-set! r s)
      (let* ([t (bitwise-xor t (bitwise-arithmetic-shift-right t 2))]
             [t (u32 (bitwise-xor t (bitwise-arithmetic-shift-left t 1)))]
             [t (u32 (bitwise-xor t s (bitwise-arithmetic-shift-left s 4)))])
        (jrng-a-set! r t)
        (jrng-counter-set! r (u32 (+ (jrng-counter r) 362437)))
        (u32 (+ t (jrng-counter r))))))
  (define (rng-seed! r seed)
    (cond [(int-in? seed -2147483648 2147483647)
           (jrng-a-set! r (u32 (exact seed))) (jrng-b-set! r #x97654321) (jrng-c-set! r 123871873) (jrng-d-set! r #xf23f56c8)]
          [else
           (let ([bv (bytes-of 0 seed)] [st (make-bytevector 16 0)])
             (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv)))
               (let ([j (fxand i 15)]) (bytevector-u8-set! st j (fxxor (bytevector-u8-ref st j) (bytevector-u8-ref bv i)))))
             (jrng-a-set! r (let ([a (bytevector-u32-ref st 0 (endianness little))]) (if (= a 0) 1 a)))
             (jrng-b-set! r (bytevector-u32-ref st 4 (endianness little)))
             (jrng-c-set! r (bytevector-u32-ref st 8 (endianness little)))
             (jrng-d-set! r (bytevector-u32-ref st 12 (endianness little))))])
    (jrng-counter-set! r 0)
    (do ([i 0 (fx+ i 1)]) ((fx= i 16)) (rng-u32! r)))
  (define (rng-double! r)
    (let* ([hi (rng-u32! r)] [lo (rng-u32! r)])
      (jnum (inexact (/ (bitwise-arithmetic-shift-right (bitwise-ior lo (bitwise-arithmetic-shift-left hi 32)) 12) (expt 2 52))))))
  ;; Slot 0 in every caller (janet_getabstract(argv, 0, &janet_rng_type)); who is unused.
  (define (rng-check who r) (unless (jrng? r) (jfail "bad slot #0, expected core/rng, got ~a" ($describe r))))
  (define default-rng (let ([r (make-jrng 0 0 0 0 0)]) (rng-seed! r 0) r))
  (define $math/rng
    (case-lambda [() ($math/rng 0)] [(seed) (let ([r (make-jrng 0 0 0 0 0)]) (rng-seed! r seed) r)]))
  (define ($math/rng-uniform r) (rng-check 'math/rng-uniform r) (rng-double! r))
  (define $math/rng-int
    (case-lambda
      [(r) (rng-check 'math/rng-int r) (bitwise-arithmetic-shift-right (rng-u32! r) 1)]
      [(r m)
       (rng-check 'math/rng-int r)
       (unless (int-in? m 0 2147483647) (jfail "bad slot #1, expected non-negative 32 bit signed integer, got ~a" ($describe m)))
       (if (= m 0) 0
           (let ([maxword (- 2147483647 (mod 2147483647 m))])
             (let loop () (let ([w (bitwise-arithmetic-shift-right (rng-u32! r) 1)]) (if (> w maxword) (loop) (mod w m))))))]))
  (define-cfun $math/rng-buffer (2 3 rng nat (? buffer))
    (case-lambda
      [(r n) ($math/rng-buffer r n jnil)]
      [(r n buf)
       (let ([buf (if (eq? buf jnil) ($buffer/new n) buf)] [bv (make-bytevector (* 4 (quotient (+ n 3) 4)))])
         (do ([i 0 (+ i 4)]) ((>= i n)) (bytevector-u32-set! bv i (rng-u32! r) (endianness little)))
         ($buffer/push-string buf (bv->s (bv-sub bv 0 n)))
         buf)]))
  (define ($math/random) (rng-double! default-rng))
  (define ($math/seedrandom seed) (rng-seed! default-rng seed) jnil)
  ;; tgamma and lgamma by the Lanczos approximation (g = 7, 9 terms), with the reflection
  ;; formula below 1/2; about 15 significant digits.
  (define lanczos-coefs
    '(0.99999999999980993 676.5203681218851 -1259.1392167224028 771.32342877765313 -176.61502916214059
      12.507343278686905 -0.13857109526572012 9.9843695780195716e-6 1.5056327351493116e-7))
  (define (log-gamma+ x)   ; x >= 1/2
    (let* ([x (fl- x 1.0)]
           [a (let loop ([cs (cdr lanczos-coefs)] [i 1.0] [a (car lanczos-coefs)])
                (if (null? cs) a (loop (cdr cs) (fl+ i 1.0) (fl+ a (fl/ (car cs) (fl+ x i))))))]
           [t (fl+ x 7.5)])
      (fl+ (fl* 0.5 (fllog (fl* 2.0 $math/pi))) (fl- (fl* (fl+ x 0.5) (fllog t)) t) (fllog a))))
  (define (gamma x)
    (cond [(flnan? x) x]
          [(fl= x 0.0) (if (eqv? x -0.0) -inf.0 +inf.0)]
          [(and (fl< x 0.0) (flinteger? x)) $math/nan]
          [(fl< x 0.5) (fl/ $math/pi (fl* (flsin (fl* $math/pi x)) (gamma (fl- 1.0 x))))]
          [(fl> x 171.7) +inf.0]
          [else (flexp (log-gamma+ x))]))
  (define (log-gamma x)
    (cond [(flnan? x) x]
          [(and (fl<= x 0.0) (flinteger? x)) +inf.0]
          [(fl< x 0.5) (fl- (fllog (fl/ $math/pi (flabs (flsin (fl* $math/pi x))))) (log-gamma (fl- 1.0 x)))]
          [else (log-gamma+ x)]))
  ;; Janet calls the C library's tgamma and lgamma; their last digit differs from the series
  ;; above, so the C ones are used when the math library loads, the series otherwise.
  (define libm-gamma #f)
  (define (libm-proc name)
    (unless libm-gamma
      (set! libm-gamma
        (or (ormap (lambda (lib) (guard (c [#t #f]) (load-shared-object lib) #t))
                   (if windows? '("ucrtbase.dll" "msvcrt.dll") '("libm.so.6" "libm.so" "/usr/lib/libSystem.B.dylib")))
            'none)))
    (and (foreign-entry? name)
         (if (string=? name "tgamma")
             (foreign-procedure "tgamma" (double) double)
             (foreign-procedure "lgamma" (double) double))))
  (define c-tgamma #f)
  (define c-lgamma #f)
  (define ($math/gamma x)
    (unless c-tgamma (set! c-tgamma (or (libm-proc "tgamma") gamma)))
    (jnum (c-tgamma (flo 0 x))))
  (define ($math/log-gamma x)
    (unless c-lgamma (set! c-lgamma (or (libm-proc "lgamma") log-gamma)))
    (jnum (c-lgamma (flo 0 x))))
  (define ($nan? x) (and (flonum? x) (flnan? x)))

  ;; Arrays. Indices follow Janet's slice rule where Janet uses it (array/insert, array/slice).
  ;; The checked argument is slot 0 in every caller (janet_getarray(argv, 0)); who is unused.
  (define (array-check who a) (unless (jarray? a) (jfail "bad slot #0, expected array, got ~a" ($describe a))))
  (define-cfun ($array/new n) (1 1 int) (make-jarray (make-vector (max n 0) jnil) 0))
  (define-cfun ($array/new-filled n . v) (1 2 nat any)
    (make-jarray (make-vector n (if (pair? v) (car v) jnil)) n))
  (define ($array/clear a) (array-check 'array/clear a) (jarray-count-set! a 0) (jarray-data-set! a (make-vector 0)) a)
  (define-cfun ($array/ensure a cap growth) (3 3 array int int)
    (when (< cap 1) (jfail "expected positive integer"))
    (when (< growth 1) (jfail "expected positive integer for growth"))
    (jarray-reserve! a cap) a)
  (define (indexed-check who i x)
    (unless (or (jarray? x) (vector? x) (list? x))
      (jfail "expected indexed type for argument ~a, got ~a" i ($describe x))))
  (define ($array/join a . parts)
    (array-check 'array/join a)
    (let loop ([ps parts] [i 1])
      (unless (null? ps)
        (indexed-check 'array/join i (car ps))
        (jarray-append! a (car ps))
        (loop (cdr ps) (fx+ i 1))))
    a)
  (define ($array/trim a) (array-check 'array/trim a) (jarray-data-set! a (vector-piece (jarray-data a) 0 (jarray-count a))) a)
  (define-cfun ($array/fill a . v) (1 2 array any)
    (let ([x (if (pair? v) (car v) jnil)])
      (do ([i 0 (fx+ i 1)]) ((fx= i (jarray-count a)) a) (vector-set! (jarray-data a) i x))))
  (define ($array/insert a i0 . xs)
    (define i (z0 i0))
    (array-check 'array/insert a)
    (let* ([n (jarray-count a)] [at (let ([at (if (and (fixnum? i) (fx< i 0)) (fx+ n i 1) i)])
                 (unless (and (fixnum? i) (fx<= -2147483648 i 2147483647))
                   (jfail "bad slot #1, expected 32 bit signed integer, got ~a" ($describe i)))
                 (when (or (fx< at 0) (fx> at n)) (jfail "insertion index ~a out of range [0,~a]" at n))
                 at)] [k (length xs)])
      (jarray-reserve! a (fx+ n k))
      (let ([d (jarray-data a)])
        (vector-move! d at (fx+ at k) (fx- n at))
        (do ([xs xs (cdr xs)] [i at (fx+ i 1)]) ((null? xs)) (vector-set! d i (car xs))))
      (jarray-count-set! a (fx+ n k))
      a))
  (define-cfun ($array/remove a i . cnt) (2 3 array)
    (let* ([n (jarray-count a)] [i (int32-arg 1 i)] [at (if (fx< i 0) (fx+ n i) i)]
           [k (if (pair? cnt) (car cnt) 1)])
      (when (or (fx< at 0) (fx> at n)) (jfail "removal index ~a out of range [0,~a]" at n))
      (when (fx< (int32-arg 2 k) 0) (jfail "expected non-negative integer for argument n, got ~a" ($describe k)))
      (let* ([end (min n (fx+ at (z0 k)))] [left (fx- n (fx- end at))] [d (jarray-data a)])
        (vector-move! d end at (fx- n end))
        (do ([i left (fx+ i 1)]) ((fx= i n)) (vector-set! d i jnil))   ; past the count, all is nil
        (jarray-count-set! a left)
        a)))
  (define (slice-vector ds opt)
    (with-elements (v n) ds
      (let* ([from (slice-index "start" 1 (if (pair? opt) (car opt) jnil) n 0)]
             [to (slice-index "end" 2 (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) jnil) n n)])
        (vector-piece v from (fxmax from to)))))
  (define-cfun ($array/slice ds . opt) (first 1 3 indexed)
    (let ([v (slice-vector ds opt)]) (make-jarray v (vector-length v))))
  (define-cfun ($tuple/slice ds . opt) (first 1 3 indexed) (slice-vector ds opt))
  (define ($tuple/join . parts)
    (let loop ([ps parts] [i 0])
      (unless (null? ps) (indexed-check 'tuple/join i (car ps)) (loop (cdr ps) (fx+ i 1))))
    (list->vector (apply append (map $->list parts))))
  (define ($tuple/type t)
    (unless ($tuple? t) (jfail "bad slot #0, expected tuple, got ~a" ($describe t)))
    ($kw (if (bracket-tuple? t) "brackets" "parens")))
  ;; Tuples the reader builds carry its positions; others start at Janet's unset (-1 -1).
  (define tuple-maps (make-weak-eq-hashtable))
  (define tuple-maps-lock (make-mutex))   ; writers from several threads
  (define-cfun ($tuple/sourcemap t) (1 1 tuple)
    (let ([m (with-mutex tuple-maps-lock (hashtable-ref tuple-maps t #f))])
      (if m (vector (car m) (cdr m)) (vector -1 -1))))
  (define-cfun ($tuple/setmap t line col) (3 3 tuple int int)
    (with-mutex tuple-maps-lock (hashtable-set! tuple-maps t (cons line col)))
    t)
  (define-cfun ($slice ds . opt) (first 1 3 bytes-or-indexed)
    ;; corelib.c: any byte sequence slices to a string.
    (cond [(or (string? ds) (jbuffer? ds) (jkw? ds) (symbol? ds)) (apply $string/slice ds opt)]
          [else (slice-vector ds opt)]))
  (define ($reverse ds)
    ;; As boot.janet: bytes reverse into a buffer, anything else into an array.
    (cond [(or (string? ds) (jkw? ds) (symbol? ds)) ($reverse (string->jbuffer (to-string ds)))]
          [(jbuffer? ds) (string->jbuffer (list->string (reverse (string->list (jbuffer->string ds)))))]
          [else (list->jarray (reverse ($->list ds)))]))
  ;; In place, as boot.janet's swap loop: fewer than two elements are returned untouched, and a
  ;; longer immutable value fails at its first put.
  (define ($reverse! a)
    (cond [(jarray? a)
           (let ([v (jarray-data a)])
             (do ([i 0 (fx+ i 1)] [j (fx- (jarray-count a) 1) (fx- j 1)]) ((fx>= i j) a)
               (let ([t (vector-ref v i)]) (vector-set! v i (vector-ref v j)) (vector-set! v j t))))]
          [(jbuffer? a)
           (let ([b (jbuffer-bytes a)] [n (jbuffer-len a)])
             (do ([i 0 (fx+ i 1)] [j (fx- n 1) (fx- j 1)]) ((fx>= i j) a)
               (let ([t (bytevector-u8-ref b i)])
                 (bytevector-u8-set! b i (bytevector-u8-ref b j))
                 (bytevector-u8-set! b j t))))]
          [(< ($length a) 2) a]
          [else ($put a 0 ($in a (- ($length a) 1)))]))

  ;; Buffers.
  ;; Slot 0 in every caller (janet_getbuffer(argv, 0)); who is unused.
  (define (buffer-check who b) (unless (jbuffer? b) (jfail "bad slot #0, expected buffer, got ~a" ($describe b))))
  (define-cfun ($buffer/new n) (1 1 int) (make-jbuffer (make-bytevector (max n 4) 0) 0))
  (define-cfun ($buffer/new-filled n . b) (1 2 int int)
    (let ([n (max n 0)])
      (make-jbuffer (make-bytevector n (if (pair? b) (bitwise-and (car b) 255) 0)) n)))
  (define ($buffer . xs)
    (if (and (pair? xs) (null? (cdr xs)))
        (string->jbuffer (to-string (car xs)))
        (let ([b (make-jbuffer (make-bytevector 16) 0)])
          (for-each (lambda (x) (if (jbuffer? x) (jbuffer-append-buffer! b x) (jbuffer-append-string! b (to-string x)))) xs)
          b)))
  (define $buffer/push-byte
    (case-lambda
      [(b x) (buffer-check 'buffer/push-byte b) (jbuffer-append-byte! b (if (fixnum? x) x (int32-arg 1 x))) b]
      [(b . xs)
       (buffer-check 'buffer/push-byte b)
       (let loop ([xs xs] [i 1])
         (unless (null? xs) (jbuffer-append-byte! b (int32-arg i (car xs))) (loop (cdr xs) (fx+ i 1))))
       b]))
  (define $buffer/push
    (case-lambda
      [(b x) (buffer-check 'buffer/push b) (buffer-push-arg! b x 1) b]
      [(b x y) (buffer-check 'buffer/push b) (buffer-push-arg! b x 1) (buffer-push-arg! b y 2) b]
      [(b . xs) (buffer-check 'buffer/push b) (push-args! b xs 1)]))
  ;; buffer.c buffer_push_impl: the value x, argument i, and the values xs, the first being
  ;; argument i.
  (define (buffer-push-arg! b x i)
    (cond [(string? x) (jbuffer-append-string! b x)]
          [(number? x) (jbuffer-append-byte! b (int32-arg i x))]
          [(jbuffer? x) (jbuffer-append-buffer! b x)]
          [else (jbuffer-append-string! b (string-of i x))]))
  (define (push-args! b xs i)
    (let loop ([xs xs] [i i])
      (unless (null? xs) (buffer-push-arg! b (car xs) i) (loop (cdr xs) (fx+ i 1))))
    b)
  (define ($buffer/clear b) (buffer-check 'buffer/clear b) (jbuffer-len-set! b 0) b)
  (define ($buffer/popn b n)
    (buffer-check 'buffer/popn b)
    (let ([n (int32-arg 1 n)])
      (when (fx< n 0) (jfail "n must be non-negative"))
      (jbuffer-len-set! b (max 0 (fx- (jbuffer-len b) n)))) b)
  (define-cfun ($buffer/slice b . opt) (first 1 3 bytes)
    (if (jbuffer? b)
        (let* ([n (jbuffer-len b)]
               [from (slice-index "start" 1 (if (pair? opt) (car opt) jnil) n 0)]
               [to (slice-index "end" 2 (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) jnil) n n)]
               [k (if (fx< to from) 0 (fx- to from))] [out (make-bytevector k)])
          (bytevector-copy! (jbuffer-bytes b) from out 0 k)
          (make-jbuffer out k))
        (string->jbuffer (apply $string/slice b opt))))
  (define ($buffer/trim b) (buffer-check 'buffer/trim b) (check-unpinned b) (jbuffer-bytes-set! b (bv-sub (jbuffer-bytes b) 0 (jbuffer-len b))) b)
  (define-cfun ($buffer/fill b . opt) (1 2 buffer int)
    (let ([byte (if (pair? opt) (fxand (car opt) 255) 0)])
      (let ([bv (jbuffer-bytes b)])
        (do ([i 0 (fx+ i 1)]) ((fx= i (jbuffer-len b))) (bytevector-u8-set! bv i byte)))
      b))
  (define-cfun ($buffer/format b fmt . xs) (2 #f buffer string) (format-to b 1 fmt xs) b)
  ;; janet_getinteger(argv, i): the slot number counts from the first byte.
  (define ($buffer/from-bytes . xs)
    (let loop ([ys xs] [i 0])
      (unless (null? ys)
        (unless (and (number? (car ys)) (integer? (car ys)) (<= -2147483648 (car ys) 2147483647))
          (jfail "bad slot #~a, expected 32 bit signed integer, got ~a" i ($describe (car ys))))
        (loop (cdr ys) (fx+ i 1))))
    (let ([out ($buffer/new (length xs))]) (apply $buffer/push-byte out xs)))
  ;; Writes at `at` in place, as if the buffer ended there, keeping its old length when the
  ;; new data ends before it (buffer.c buffer/push-at and buffer/format-at).
  (define (write-at! b at thunk)
    (let ([old (jbuffer-len b)])
      (jbuffer-len-set! b at)
      (thunk)
      (when (fx< (jbuffer-len b) old) (jbuffer-len-set! b old))
      b))
  (define-cfun ($buffer/push-at b i . xs) (2 #f buffer int)
    (unless (fx<= 0 i (jbuffer-len b)) (jfail "index out of range [0, ~a)" (jbuffer-len b)))
    (write-at! b i (lambda () (push-args! b xs 2))))
  (define-cfun ($buffer/format-at b i . fmt+xs) (2 #f buffer int)
    (let* ([n (jbuffer-len b)] [at (if (fx< i 0) (fx+ i n 1) i)])
      (unless (fx<= 0 at n) (jfail "expected index at to be in range [0, ~a), got ~a" n at))
      (when (null? fmt+xs) (cfun-arity-fail 3 #f 2))
      (arg:string 2 (car fmt+xs))
      (write-at! b at (lambda () (format-to b 2 (car fmt+xs) (cdr fmt+xs))))))
  ;; janet_gethalfrange: negative indices count from the end, -1 being the length.
  (define (half-range slot who i0 n)
    (let* ([i (int32-arg slot i0)] [j (if (and (fixnum? i) (fx< i 0)) (fx+ i n 1) i)])
      (unless (and (fixnum? j) (fx>= j 0) (fx<= j n))
        (jfail "~a index ~a out of range [~a,~a]" who ($describe i) (fx- -1 n) n))
      j))
  (define-cfun ($buffer/blit dest src . opt) (2 5 buffer bytes)
    (buffer-check 'buffer/blit dest)
   (with-text (t sn) 1 src
    (let* ([arg (lambda (k) (if (fx> (length opt) k) (list-ref opt k) jnil))]
           [od (if (eq? (arg 0) jnil) 0 (half-range 2 "dest-start" (arg 0) (jbuffer-len dest)))]
           [os (if (eq? (arg 1) jnil) 0 (half-range 3 "src-start" (arg 1) sn))]
           [len (if (fx> (length opt) 2)
                    (max 0 (fx- (if (eq? (arg 2) jnil) sn (half-range 4 "src-end" (arg 2) sn)) os))
                    (fx- sn os))]
           ;; od is at most n, so all the bytes a growing dest gains are written.
           [n (jbuffer-len dest)] [bs (jbuffer-reserve! dest (fxmax 0 (fx- (fx+ od len) n)))])
      (if (string? t) (chars->bytes! t os bs od len) (bytevector-copy! t os bs od len))
      (jbuffer-len-set! dest (fxmax n (fx+ od len)))
      dest)))

  ;; Tables and structs.
  (define ($table/new n)
    (unless (and (fixnum? (jkey n)) (fx<= 0 (jkey n) 2147483647)) (jfail "bad slot #0, expected non-negative 32 bit signed integer, got ~a" ($string/format "%v" n)))
    (sized-table (jkey n)))
  (define (table-arg t)
    (unless (table? t) (jfail "bad slot #0, expected table, got ~a" ($describe t))))
  (define ($table/clone t) (table-arg t) (dict-clone t))
  (define ($table/clear t) (table-arg t) (dict-clear! t) t)
  (define ($table/rawget t k) (table-arg t) (tref t k jnil))
  ;; (table/to-struct tab &opt proto): the struct gets proto, a struct, as its prototype.
  (define-cfun ($table/to-struct t . opt) (1 2 table (? struct))
    (let ([s (dict->struct t)])
      ;; The prototype is set on the finished struct, whose hash leaves it out.
      (when (and (pair? opt) (not (eq? (car opt) jnil))) (struct-hash s) (jdict-proto-set! s (car opt)))
      s))
  ;; Slot 0 in every caller (janet_getstruct(argv, 0)); who is unused.
  (define (struct-check who s) (unless (struct? s) (jfail "bad slot #0, expected struct, got ~a" ($describe s))))
  (define ($struct/with-proto proto . kvs)
    (unless (or (eq? proto jnil) (struct? proto)) (jfail "bad slot #0, expected struct, got ~a" ($describe proto)))
    (unless (even? (length kvs)) (jfail "expected odd number of arguments"))
    (let ([s (apply $make-struct kvs)])
      (unless (eq? proto jnil) (jdict-proto-set! s proto))
      s))
  (define ($struct/getproto s) (struct-check 'struct/getproto s) (proto-or-nil s))
  (define ($struct/rawget s k) (struct-check 'struct/rawget s) (tref s k jnil))
  (define ($getproto d) (if (jdict? d) (proto-or-nil d) (jfail "expected struct or table, got ~a" ($string/format "%v" d))))
  (define-cfun ($struct/to-table s . rec) (1 2 struct)
    (let ([t (sized-table (dict-size s))] [p (and (pair? rec) (jtruthy (car rec)) (jdict-proto s))])
      (dict-each s (lambda (k v) (tset! t k v)))
      (when p (jdict-proto-set! t ($struct/to-table p #t)))
      t))
  ;; As in Janet, the program's environment inherits from the root environment.
  (define top-env-proto ($table/setproto top-env $root-env))
  ;; table.c janet_table_proto_flatten: from t outward, each key as first met.
  (define-cfun ($table/proto-flatten t) (1 1 table)
    (let ([out (new-table)])
      (let loop ([t t])
        (when t
          (dict-each t (lambda (k v) (unless (thas? out k) (tset! out k v))))
          (loop (jdict-proto t))))
      out))
  ;; struct.c cfun_struct_flatten.
  (define ($struct/proto-flatten st)
    (struct-check 'struct/proto-flatten st)
    (let* ([all (let loop ([s st]) (if s (cons s (loop (jdict-proto s))) '()))] [out (struct-begin (fold-left (lambda (n s) (fx+ n (dict-size s))) 0 all))])
      (for-each (lambda (s) (dict-each s (lambda (k v) (struct-put! out k v #f)))) all)
      (struct-end out)))
  (define ($hash x) (janet-hash x))
  (define ($abstract? x) (fx= (type-rank x) 14))
  (define-cfun ($bytes? x) (1 1 any) (byte-seq? x))
  (define-cfun ($indexed? x) (1 1 any) (indexed-seq? x))
  (define-cfun ($dictionary? x) (1 1 any) (jdict? x))
  (define-cfun ($lengthable? x) (1 1 any) (or (byte-seq? x) (indexed-seq? x) (jdict? x)))
  (define-cfun ($int? x) (1 1 any)
    (if (flonum? x) (and (flinteger? x) (fl<= -2147483648.0 x 2147483647.0)) (and (fixnum? x) (fx<= -2147483648 x 2147483647))))
  (define-cfun ($nat? x) (1 1 any)
    (if (flonum? x) (and (flinteger? x) (fl<= 0.0 x 2147483647.0)) (and (fixnum? x) (fx<= 0 x 2147483647))))
  (define-cfun $memcmp (2 5 bytes bytes (? nat) (? nat) (? nat))
    (case-lambda
      [(a b) ($memcmp a b jnil jnil jnil)]
      [(a b n) ($memcmp a b n jnil jnil)]
      [(a b n oa) ($memcmp a b n oa jnil)]
      [(a b n oa ob)
       (let* ([a (bytes-of 0 a)] [b (bytes-of 1 b)]
              [n (if (eq? n jnil) (min (bytevector-length a) (bytevector-length b)) n)]
              [oa (if (eq? oa jnil) 0 oa)] [ob (if (eq? ob jnil) 0 ob)])
         (when (> n (- (bytevector-length a) oa)) (jfail "invalid offset-a: ~a" oa))
         (when (> n (- (bytevector-length b) ob)) (jfail "invalid offset-b: ~a" ob))
         (let loop ([i 0])
           (if (= i n) 0
               (let ([x (bytevector-u8-ref a (+ oa i))] [y (bytevector-u8-ref b (+ ob i))])
                 (if (fx= x y) (loop (+ i 1)) (fx- x y))))))]))

  ;; (propagate x fiber): re-raise fiber's last signal with payload x in the current fiber.
  (define ($propagate x fb)
    (unless (jfiber? fb) (jfail "expected fiber, got ~a" ($describe fb)))
    (when (memq (jfiber-status fb) '(new alive))
      (jfail "cannot propagate from fiber with status ~a" ($describe ($fiber/status fb))))
    (let ([sig (or (jfiber-sig fb) 0)])
      (cond [(fx= sig 0)
             (cond [(and current-fiber (not (eq? current-fiber program-fiber))) (leave-fiber x)]
                   [form-end (form-end x)]
                   [else x])]
            [(fx= sig sig-error)
             ;; The propagated error's trace starts with fb's frames (vm.c, JOP_PROPAGATE).
             (let ([c (make-jerror x)])
               (when (pair? (jfiber-frames fb)) (set! failed-frames (cons c (chain-frames fb))))
               (raise c))]
            [else (uncancelled (signal-through fb sig x))])))
  ;; The signal of a finished fiber is ok, with which the current one ends where it stands, its
  ;; frames still there (vm.c, JOP_PROPAGATE). The program's own fiber only ends the form.
  (define form-end #f)   ; the end of the program's form that runs, or #f
  (define (jform-end! k) (set! form-end k))
  (define left-fibers (make-weak-eq-hashtable))
  (define (left? fb) (hashtable-ref left-fibers fb #f))
  (define (leave-fiber x)
    (let ([fb current-fiber])
      (jfiber-frames-set! fb (and tf-sites (list (make-tfk (call/cc (lambda (k) k)) (fiber-base fb) #f))))
      (hashtable-set! left-fibers fb #t)
      (jfiber-sig-set! fb 0) (jfiber-status-set! fb 'dead)
      ((jfiber-caller fb) x)))
  ;; The current fiber signals x, which came from fiber fb: in a trace fb's frames come first.
  (define (signal-through fb sig x)
    (when (and tf-sites current-fiber)
      (jfiber-frames-set! current-fiber (cons #f (signal-frames fb (fiber-frames-k fb #f)))))
    (let ([v (emit sig x)])
      (when current-fiber (jfiber-frames-set! current-fiber #f))
      v))
  ;; (walk f form): f applied to each element, the container kind preserved.
  (define ($walk f form)
    (cond [(pair? form)
           (let ([r (map-in-order (lambda (e) ($call f e)) form)] [m (with-mutex tuple-maps-lock (hashtable-ref tuple-maps form #f))])
             (when m (with-mutex tuple-maps-lock (hashtable-set! tuple-maps r m)))
             r)]
          ;; boot.janet keep-syntax!: a bracket tuple stays one, and keeps its source map.
          [(vector? form)
           (let ([v (list->vector (map-in-order (lambda (e) ($call f e)) (vector->list form)))])
             (if (bracket-tuple? form)
                 (let ([b (vector->immutable-vector v)] [m (with-mutex tuple-maps-lock (hashtable-ref tuple-maps form #f))])
                   (when m (with-mutex tuple-maps-lock (hashtable-set! tuple-maps b m)))
                   b)
                 v))]
          [(jarray? form) ($map f form)]
          [(jdict? form)
           (let ([t (new-table)])
             (each-entry form (lambda (k v) (let* ([k2 ($call f k)] [v2 ($call f (table-lookup form k jnil))]) ($put t k2 v2))))
             (if (table? form) t (dict->struct t)))]
          [else form]))
  (define-cfun ($string/check-set set s) (2 2 bytes bytes)
    (let ([allowed (string-of 0 set)])
      (with-text (t n) 1 s
        (let loop ([i 0])
          (or (fx= i n)
              (and (let ([c (integer->char (text-byte t i))])
                     (let find ([j 0]) (and (fx< j (string-length allowed)) (or (char=? (string-ref allowed j) c) (find (fx+ j 1))))))
                   (loop (fx+ i 1))))))))
  ;; buffer/push-uintN, -floatN: order is :le, :be or :native (buffer.c should_reverse_bytes); the
  ;; host is little-endian on every platform janetc targets.
  (define (byte-order who o)
    (cond [(not (jkw? o)) (jfail "bad slot #1, expected keyword, got ~a" ($describe o))]
          [(member (jkw-name o) '("le" "native")) (endianness little)]
          [(string=? (jkw-name o) "be") (endianness big)]
          [else (jfail "expected endianness :le, :be or :native, got ~a" ($describe o))]))
  (define (push-binary who size setter)
    (lambda (b order x)
      (buffer-check who b)
      (let ([e (byte-order who order)] [bv (make-bytevector size 0)])
        (setter bv x e)
        (jbuffer-append! b bv))
      b))
  ;; janet_getuinteger16 / janet_getuinteger: integral numbers in range, else a slot error.
  (define (get-uint who bits x)
    (unless (and (number? x) (integer? x) (<= 0 x (- (expt 2 bits) 1)))
      (jfail "bad slot #2, expected ~a bit unsigned integer, got ~a" bits ($describe x)))
    (exact x))
  (define (get-number x)
    (unless (number? x) (jfail "bad slot #2, expected number, got ~a" ($describe x)))
    x)
  (define $buffer/push-uint16 (push-binary 'buffer/push-uint16 2 (lambda (bv x e) (bytevector-u16-set! bv 0 (get-uint 'buffer/push-uint16 16 x) e))))
  (define $buffer/push-uint32 (push-binary 'buffer/push-uint32 4 (lambda (bv x e) (bytevector-u32-set! bv 0 (get-uint 'buffer/push-uint32 32 x) e))))
  (define $buffer/push-uint64 (push-binary 'buffer/push-uint64 8 (lambda (bv x e) (bytevector-u64-set! bv 0 (int-unwrap 'u64 x) e))))
  (define $buffer/push-float32 (push-binary 'buffer/push-float32 4 (lambda (bv x e) (bytevector-ieee-single-set! bv 0 (inexact (get-number x)) e))))
  (define $buffer/push-float64 (push-binary 'buffer/push-float64 8 (lambda (bv x e) (bytevector-ieee-double-set! bv 0 (inexact (get-number x)) e))))
  (define-cfun ($buffer/push-word b . xs) (1 #f buffer)
    (let loop ([xs xs] [i 1])
      (unless (null? xs)
        (let ([x (car xs)])
          (arg:number i x)
          (unless (and (integer? x) (<= 0 x 4294967295))
            (jfail "cannot convert ~a to machine word" ($describe x)))
          (let ([bs (jbuffer-reserve! b 4)] [n (jbuffer-len b)])
            (bytevector-u32-set! bs n (exact x) (endianness little))
            (jbuffer-len-set! b (fx+ n 4))))
        (loop (cdr xs) (fx+ i 1))))
    b)
  (define (bit-op who f)
    (lambda (b i0)
      (define i (z0 i0))
      (buffer-check who b)
      (num-check 1 i)
      ;; buffer.c bitloc: a non-negative integer whose byte lies in the buffer.
      (unless (and (fixnum? i) (fx>= i 0) (fx< (fxsrl i 3) (jbuffer-len b)))
        (jfail "invalid bit index ~a" ($describe i)))
      (f b (fxsrl i 3) (fxsll 1 (fxand i 7)))))
  (define $buffer/bit (bit-op 'buffer/bit (lambda (b byte bit) (not (fx= 0 (fxand bit (bytevector-u8-ref (jbuffer-bytes b) byte)))))))
  (define (bit-update who g)
    (bit-op who (lambda (b byte bit) (bytevector-u8-set! (jbuffer-bytes b) byte (g (bytevector-u8-ref (jbuffer-bytes b) byte) bit)) b)))
  (define $buffer/bit-set (bit-update 'buffer/bit-set (lambda (v bit) (fxior v bit))))
  (define $buffer/bit-clear (bit-update 'buffer/bit-clear (lambda (v bit) (fxand v (fxxor bit 255)))))
  (define $buffer/bit-toggle (bit-update 'buffer/bit-toggle (lambda (v bit) (fxxor v bit))))

  ;; ---- more of os/ ----------------------------------------------------------------
  (define-cfun ($os/sleep secs) (1 1 number)
    (when (< secs 0) (jfail "invalid argument to sleep"))
    (let ([end (+ (now) secs)])   ; a signal does not end it
      (let loop () (let ([left (- end (now))]) (when (> left 0) (sleep-seconds left) (loop)))))
    jnil)
  ;; (sandbox & forbidden-capabilities)
  (define ($sandbox . caps)
    (sandbox-assert sb-sandbox)
    (let loop ([cs caps] [i 0] [flags 0])
      (if (null? cs)
          (set! sandbox-flags (logor sandbox-flags flags))
          (let ([k (car cs)])
            (unless (jkw? k) (jfail "bad slot #~a, expected keyword, got ~a" i ($string/format "%v" k)))
            (let ([o (assoc (jkw-name k) sandbox-options)])
              (unless o (jfail "unknown capability ~a" ($string/format "%v" k)))
              (loop (cdr cs) (+ i 1) (logor flags (cdr o)))))))
    jnil)
  (define-cfun ($os/cd p) (1 1 string) (sandbox-assert (logor sb-fs-read sb-fs-write))
    (load-libc!)
    (unless (fx= 0 ((foreign-procedure (if windows? "_chdir" "chdir") (string) int) (jnative p)))
      (jfail "~a: ~a" (last-errno-string) p))
    jnil)
  (define ($os/getpid) (sandbox-assert sb-subprocess)
    (if windows?
        (begin (load-shared-object "kernel32.dll") ((foreign-procedure "GetCurrentProcessId" () unsigned-32)))
        (begin (load-libc!) ((foreign-procedure "getpid" () int)))))
  (define-cfun ($os/touch p . times) (1 3 string number number) (sandbox-assert sb-fs-write)
    ;; struct utimbuf (_utimbuf on Windows): two 64-bit times.
    (let ([buf (make-bytevector 16)] [secs (lambda (t) (if (integer? t) (exact t) (exact (truncate t))))])
      (when (pair? times)
        (bytevector-s64-native-set! buf 0 (secs (car times)))
        (bytevector-s64-native-set! buf 8 (secs (car (last-pair times)))))
      (load-libc!)
      (when (fx= -1 (if (pair? times)
                        ((foreign-procedure (if windows? "_utime64" "utime") (string u8*) int) (jnative p) buf)
                        ((foreign-procedure (if windows? "_utime64" "utime") (string void*) int) (jnative p) 0)))
        (jfail "~a" (last-errno-string)))
      jnil))
  (define-cfun ($os/chmod p mode) (2 2 string) (sandbox-assert sb-fs-write)
    (let ([m (unix-mode 1 mode)])
      (path-op p (lambda (q) (chmod q m)))
      jnil))
  (define-cfun ($os/link old new . opt) (2 3 string string)
    (sandbox-assert sb-fs-write)
    (when windows? (jfail "not supported on Windows or Plan 9"))
    (load-libc!)
    (let* ([o (jnative (to-string old))] [n (jnative (to-string new))]
           [r ((foreign-procedure (if (and (pair? opt) (jtruthy (car opt))) "symlink" "link") (string string) int) o n)])
      (when (fx= r -1) (jfail "~a: ~a -> ~a" (last-errno-string) o n))
      jnil))
  (define-cfun ($os/symlink old new) (2 2 string string) (sandbox-assert sb-fs-write) ($os/link old new #t))
  (define-cfun ($os/readlink p) (1 1 string)
    (sandbox-assert sb-fs-read)
    (when windows? (jfail "not supported on Windows"))
    (load-libc!)
    (let* ([path (jnative (to-string p))] [buf (make-bytevector 4096 0)]
           [n ((foreign-procedure "readlink" (string u8* size_t) ssize_t) path buf 4096)])
      (when (or (< n 0) (>= n 4096)) (jfail "~a: ~a" (last-errno-string) path))
      (from-native (utf8->string (let ([b (make-bytevector n)]) (bytevector-copy! buf 0 b 0 n) b)))))
  (define ($os/umask mask)
    (sandbox-assert sb-fs-write)
    (load-libc!)
    ((foreign-procedure (if windows? "_umask" "umask") (int) int) (unix-mode 0 mask)))
  (define-cfun ($os/setlocale . opt) (0 2 (? string)) (sandbox-assert sb-locale)
    (load-libc!)
    (let* ([name (if (or (null? opt) (eq? (car opt) jnil)) #f (jnative (car opt)))]
           [cat (if (or (fx< (length opt) 2) (eq? (cadr opt) jnil)) "all"
                    (let ([c (cadr opt)])
                      (if (and (jkw? c) (member (jkw-name c) '("all" "collate" "ctype" "monetary" "numeric" "time")))
                          (jkw-name c)
                          (jfail "expected one of :all, :collate, :ctype, :monetary, :numeric, or :time, got ~a" ($describe c)))))]
           ;; The LC_* constants of glibc, macOS and the BSDs, and Windows.
           [n (cdr (assoc cat (cond [macos? '(("all" . 0) ("collate" . 1) ("ctype" . 2) ("monetary" . 3) ("numeric" . 4) ("time" . 5))]
                                    [windows? '(("all" . 0) ("collate" . 1) ("ctype" . 2) ("monetary" . 3) ("numeric" . 4) ("time" . 5))]
                                    [else '(("all" . 6) ("collate" . 3) ("ctype" . 0) ("monetary" . 4) ("numeric" . 1) ("time" . 2))])))]
           [r ((foreign-procedure "setlocale" (int void*) void*) n
               (if name (let* ([b (string->utf8 name)] [m (foreign-alloc (fx+ 1 (bytevector-length b)))])
                          (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length b))) (foreign-set! 'unsigned-8 m i (bytevector-u8-ref b i)))
                          (foreign-set! 'unsigned-8 m (bytevector-length b) 0)
                          m)
                   0))])
      (if (eqv? r 0) jnil
          (let loop ([i 0])
            (if (fx= 0 (foreign-ref 'unsigned-8 r i))
                (let ([b (make-bytevector i)])
                  (do ([j 0 (fx+ j 1)]) ((fx= j i)) (bytevector-u8-set! b j (foreign-ref 'unsigned-8 r j)))
                  (from-native (utf8->string b)))
                (loop (fx+ i 1)))))))
  ;; (os/posix-fork): nil in the child, else a core/process for the child's pid. Program
  ;; output is flushed first, so the child does not repeat buffered text.
  (define ($os/posix-fork)
    (sandbox-assert sb-subprocess)
    (when windows? (jfail "not supported on Windows"))
    (load-libc!)
    (flush-output-port (current-output-port))
    (flush-output-port (current-error-port))
    (let loop ()
      (let ([r ((foreign-procedure "fork" () int))])
        (cond [(and (fx= r -1) (eqv? (last-errno) 4)) (loop)]
              [(fx= r -1) (jfail "~a" (last-errno-string))]
              [(fx= r 0) jnil]
              [else (make-jproc r jnil jnil jnil #f #f #f #f)]))))
  (define ($os/posix-chroot dir)
    (sandbox-assert sb-chroot)
    (when windows? (jfail "not supported on Windows or Plan 9"))
    (load-libc!)
    (let ([d (jnative (to-string dir))])
      (let loop ()
        (let ([r ((foreign-procedure "chroot" (string) int) d)])
          (cond [(and (fx= r -1) (eqv? (last-errno) 4)) (loop)]
                [(fx= r -1) (jfail "~a" (last-errno-string))]
                [else jnil])))))
  ;; The ISA and C compiler of the Chez build running the program, in os.c's names.
  (define ($os/arch)
    (let ([mt (symbol->string (machine-type))])
      ($kw (cond [(string-search mt "a6") "x64"] [(string-search mt "i3") "x86"]
                 [(string-search mt "arm64") "aarch64"] [(string-search mt "arm32") "arm"]
                 [(string-search mt "rv64") "riscv64"] [(string-search mt "ppc32") "ppc"]
                 [else "unknown"]))))
  (define ($os/compiler) ($kw (if windows? "msvc" (if macos? "clang" "gcc"))))
  (define ($os/cpu-count . dflt)
    (if (fx> (length dflt) 1) (jfail "arity mismatch, expected at most 1, got ~a" (length dflt)))
    (cond [windows? (let ([v (getenv "NUMBER_OF_PROCESSORS")]) (or (and v (string->number v)) (if (pair? dflt) (car dflt) jnil)))]
          [else
           (load-libc!)
           ;; sysconf(_SC_NPROCESSORS_ONLN): 84 on Linux, 58 on macOS and the BSDs.
           (let ([n ((foreign-procedure "sysconf" (int) long) (if (string=? (jkw-name (os-name)) "linux") 84 58))])
             (if (> n 0) n (if (pair? dflt) (car dflt) jnil)))]))
  (define ($os/realpath p) (sandbox-assert sb-fs-read)
    (unless (string? p) (jfail "bad slot #0, expected string, got ~a" ($describe p)))
    (if windows?
        (from-native (let ([q (jnative (to-string p))]) (if (path-absolute? q) q (string-append (current-directory) "\\" q))))
        (begin
          (load-libc!)
          (let* ([buf (make-bytevector 4096 0)]
                 [r ((foreign-procedure "realpath" (string u8*) void*) (jnative (to-string p)) buf)])
            (when (eqv? r 0) (jfail "~a: ~a" (last-errno-string) p))
            (let loop ([n 0]) (if (fx= 0 (bytevector-u8-ref buf n))
                                  (from-native (utf8->string (let ([b (make-bytevector n)]) (bytevector-copy! buf 0 b 0 n) b)))
                                  (loop (fx+ n 1))))))))
  ;; os/stat subset: :mode, :size, :modified, :accessed, :changed; nil when the path is missing.
  ;; os/lstat reports a symbolic link itself; os/stat follows it.
  (define-cfun ($os/stat p . opt) (1 2 string keyword-or-table) (sandbox-assert sb-fs-read) (stat-path #t p opt))
  (define-cfun ($os/lstat p . opt) (1 2 string keyword-or-table) (sandbox-assert sb-fs-read) (stat-path #f p opt))
  ;; stat(2)'s struct: the byte size of each field and its offset on this system.
  (define stat-fields
    (cond [windows? '((dev 4 . 0) (inode 2 . 4) (mode 2 . 6) (nlink 2 . 8) (uid 2 . 10) (gid 2 . 12) (rdev 4 . 16)
                      (size 8 . 24) (accessed 8 . 32) (modified 8 . 40) (changed 8 . 48))]   ; struct __stat64
          [macos? '((dev 4 . 0) (mode 2 . 4) (nlink 2 . 6) (inode 8 . 8) (uid 4 . 16) (gid 4 . 20) (rdev 4 . 24)
                    (accessed 8 . 32) (modified 8 . 48) (changed 8 . 64) (size 8 . 96) (blocks 8 . 104) (blocksize 4 . 112))]
          [(memq (machine-type) '(a6le ta6le))
           '((dev 8 . 0) (inode 8 . 8) (nlink 8 . 16) (mode 4 . 24) (uid 4 . 28) (gid 4 . 32) (rdev 8 . 40) (size 8 . 48)
             (blocksize 8 . 56) (blocks 8 . 64) (accessed 8 . 72) (modified 8 . 88) (changed 8 . 104))]
          [else   ; the layout of Linux on arm64 and riscv64
           '((dev 8 . 0) (inode 8 . 8) (mode 4 . 16) (nlink 4 . 20) (uid 4 . 24) (gid 4 . 28) (rdev 8 . 32) (size 8 . 48)
             (blocksize 4 . 56) (blocks 8 . 64) (accessed 8 . 72) (modified 8 . 88) (changed 8 . 104))]))
  ;; Fills buf with the struct for path: whether that worked. On macOS x64 the plain names are of
  ;; an older struct, and glibc before 2.33 has the calls under other names.
  (define (stat! path follow? buf)
    (load-libc!)
    (fx= 0
      (cond [windows? ((foreign-procedure "_wstat64" (u8* u8*) int) (string->utf16 (string-append path "\x0;") 'little) buf)]
            [follow?
             (cond [(foreign-entry? "stat$INODE64") ((foreign-procedure "stat$INODE64" (string u8*) int) path buf)]
                   [(foreign-entry? "stat") ((foreign-procedure "stat" (string u8*) int) path buf)]
                   [else ((foreign-procedure "__xstat" (int string u8*) int) (if (memq (machine-type) '(a6le ta6le)) 1 0) path buf)])]
            [(foreign-entry? "lstat$INODE64") ((foreign-procedure "lstat$INODE64" (string u8*) int) path buf)]
            [(foreign-entry? "lstat") ((foreign-procedure "lstat" (string u8*) int) path buf)]
            [else ((foreign-procedure "__lxstat" (int string u8*) int) (if (memq (machine-type) '(a6le ta6le)) 1 0) path buf)])))
  (define (stat-path follow? p opt)
    (let ([buf (make-bytevector 256 0)])
      (if (not (stat! (jnative (to-string p)) follow? buf))
          jnil
          (let* ([field (lambda (name)
                          (let ([f (assq name stat-fields)])
                            (cond [(not f) 0]
                                  [(memq name '(size accessed modified changed)) (bytevector-s64-native-ref buf (cddr f))]
                                  [else (bytevector-uint-ref buf (cddr f) (native-endianness) (cadr f))])))]
                 [bits (field 'mode)]
                 [perm (if windows?   ; os.c janet_perm_to_unix
                           (fxlogor (if (fxlogtest bits #o100) #o111 0) (if (fxlogtest bits #o200) #o222 0) (if (fxlogtest bits #o400) #o444 0))
                           (fxlogand bits #o777))]
                 [value (lambda (name)
                          (case name
                            [(mode) ($kw (case (fxsrl bits 12) [(8) "file"] [(4) "directory"] [(1) "fifo"] [(6) "block"]
                                           [(12) "socket"] [(10) "link"] [(2) "character"] [else "other"]))]
                            [(int-permissions) perm]
                            [(permissions) ($os/perm-string perm)]
                            [else (jnorm (field name))]))]
                 [names '(dev inode mode int-permissions permissions uid gid nlink rdev size blocks blocksize accessed
                          modified changed)]
                 [key (and (pair? opt) (car opt))])
            (cond [(jkw? key)
                   (let ([n (string->symbol (jkw-name key))])
                     (if (memq n names) (value n) (jfail "unexpected keyword ~a" ($describe key))))]
                  [else (let ([t (or key (new-table))])
                          (for-each (lambda (n) ($put t ($kw (symbol->string n)) (value n))) names)
                          t)])))))
  ;; (os/date &opt time local): a struct of the broken-down time, 0-indexed as os.c.
  (define (seconds->date secs local?)
    (let ([t (make-time 'time-utc 0 secs)])
      (cond [(not local?) (time-utc->date t 0)]
            ;; Chez takes the -1 of mktime for a failure: that second has its neighbour's offset.
            [(= secs -1) (time-utc->date t (date-zone-offset (seconds->date 0 #t)))]
            [else (time-utc->date t)])))
  (define-cfun ($os/date . opt) (0 2)
    (let* ([secs (if (and (pair? opt) (not (eq? (car opt) jnil))) (int-unwrap 's64 (car opt)) ($os/time))]
           [local? (and (pair? opt) (pair? (cdr opt)) (jtruthy (cadr opt)))]
           [d (seconds->date secs local?)])
      ($make-struct ($kw "seconds") (date-second d) ($kw "minutes") (date-minute d) ($kw "hours") (date-hour d)
                    ($kw "month-day") (- (date-day d) 1) ($kw "month") (- (date-month d) 1)
                    ($kw "year") (date-year d) ($kw "week-day") (date-week-day d)
                    ($kw "year-day") (date-year-day d) ($kw "dst") (and local? (date-dst? d)))))
  ;; (os/strftime fmt &opt time local): the C locale conversions of ISO C89 strftime, which
  ;; os.c accepts ("aAbBcdHIjmMpSUwWxXyYZ%"); a result of 250 bytes or more yields "" as there.
  (define-cfun $os/strftime (1 3 string)
    (let ([days '#("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday")]
          [months '#("January" "February" "March" "April" "May" "June" "July" "August"
                     "September" "October" "November" "December")])
      (lambda (fmt . opt)
        (no-nuls fmt)
        (let* ([n (string-length fmt)]
               [secs (lambda () (if (and (pair? opt) (not (eq? (car opt) jnil))) (int-unwrap 's64 (car opt)) ($os/time)))]
               [local? (and (pair? opt) (pair? (cdr opt)) (jtruthy (cadr opt)))])
          (let check ([i 0])
            (when (< i n)
              (if (char=? (string-ref fmt i) #\%)
                  (cond [(= (+ i 1) n) (jfail "invalid conversion specifier")]
                        [(not (memv (string-ref fmt (+ i 1)) (string->list "aAbBcdHIjmMpSUwWxXyYZ%")))
                         (jfail "invalid conversion specifier '%~a'" (string-ref fmt (+ i 1)))]
                        [else (check (+ i 2))])
                  (check (+ i 1)))))
          (let* ([d (seconds->date (secs) local?)]
                 [wd (date-week-day d)] [yd (date-year-day d)] [h (date-hour d)]
                 [p2 (lambda (x) (if (< x 10) (format "0~a" x) (number->string x)))]
                 [p3 (lambda (x) (cond [(< x 10) (format "00~a" x)] [(< x 100) (format "0~a" x)] [else (number->string x)]))]
                 [h12 (let ([x (mod h 12)]) (if (= x 0) 12 x))]
                 [abbr (lambda (s) (substring s 0 3))]
                 [md (lambda () (format "~a/~a/~a" (p2 (date-month d)) (p2 (date-day d)) (p2 (mod (date-year d) 100))))]
                 [hms (lambda () (format "~a:~a:~a" (p2 h) (p2 (date-minute d)) (p2 (date-second d))))]
                 [conv (lambda (c)
                         (case c
                           [(#\a) (abbr (vector-ref days wd))] [(#\A) (vector-ref days wd)]
                           [(#\b) (abbr (vector-ref months (- (date-month d) 1)))]
                           [(#\B) (vector-ref months (- (date-month d) 1))]
                           [(#\c) (format "~a ~a ~a ~a ~a" (abbr (vector-ref days wd))
                                          (abbr (vector-ref months (- (date-month d) 1)))
                                          (let ([x (date-day d)]) (if (< x 10) (format " ~a" x) x))
                                          (hms) (date-year d))]
                           [(#\d) (p2 (date-day d))] [(#\H) (p2 h)] [(#\I) (p2 h12)] [(#\j) (p3 (+ yd 1))]
                           [(#\m) (p2 (date-month d))] [(#\M) (p2 (date-minute d))]
                           [(#\p) (if (< h 12) "AM" "PM")] [(#\S) (p2 (date-second d))]
                           [(#\U) (p2 (quotient (+ yd 7 (- wd)) 7))]
                           [(#\W) (p2 (quotient (+ yd 7 (- (mod (+ wd 6) 7))) 7))]
                           [(#\w) (number->string wd)] [(#\x) (md)] [(#\X) (hms)]
                           [(#\y) (p2 (mod (date-year d) 100))] [(#\Y) (number->string (date-year d))]
                           [(#\Z) (if local? (or (date-zone-name d) "") "GMT")]
                           [else "%"]))]
                 [out (let loop ([i 0] [acc '()])
                        (cond [(>= i n) (apply string-append (reverse acc))]
                              [(char=? (string-ref fmt i) #\%) (loop (+ i 2) (cons (conv (string-ref fmt (+ i 1))) acc))]
                              [else (loop (+ i 1) (cons (string (string-ref fmt i)) acc))]))])
            (if (>= (string-length out) 250) "" out))))))
  ;; (os/cryptorand n &opt buf): n bytes from the OS random source, appended to buf.
  (define-cfun ($os/cryptorand n . opt) (1 2 int)
    (when (< n 0) (jfail "expected positive integer"))
    (let ([buf (if (pair? opt) (begin (arg:buffer 1 (car opt)) (car opt)) (make-jbuffer (make-bytevector 0) 0))]
          [bv (make-bytevector n 0)])
      (if windows?
          (begin (load-shared-object "advapi32.dll")
                 (when (fx= 0 ((foreign-procedure "SystemFunction036" (u8* unsigned-32) int) bv n))
                   (jfail "unable to get sufficient random data")))
          (let ([p (open-file-input-port "/dev/urandom")])
            (let ([r (if (eqv? n 0) bv (get-bytevector-n p n))]) (close-port p)
              (unless (and (bytevector? r) (= (bytevector-length r) n)) (jfail "unable to get sufficient random data"))
              (set! bv r))))
      (jbuffer-append! buf bv)
      buf))
  ;; os.c os_get_unix_mode, on argument number slot.
  (define (unix-mode slot x0)
    (define x (z0 x0))
    (cond [(and (fixnum? x) (fx<= 0 x #o777)) x]
          [(and (fixnum? x) (fx<= -2147483648 x 2147483647))
           (jfail "bad slot #~a, expected integer in range [0, 8r777], got ~a" slot ($describe x))]
          [else (arg:bytes slot x)
                (let ([s (to-string x)])
                  (unless (= (string-length s) 9)
                    (jfail "bad slot #~a: expected byte sequence of length 9, got ~a" slot ($describe x)))
                  (let loop ([i 0] [m 0])
                    (if (= i 9) m
                        (loop (+ i 1) (if (char=? (string-ref s i) (string-ref "rwxrwxrwx" i))
                                          (fxior m (fxsll 1 (- 8 i))) m)))))]))
  (define-cfun ($os/perm-int x) (1 1) (unix-mode 0 x))
  (define-cfun ($os/perm-string x) (1 1)
    (let ([m (unix-mode 0 x)])
      (list->string (map (lambda (i) (if (fxlogbit? (- 8 i) m) (string-ref "rwxrwxrwx" i) #\-)) (iota 9)))))
  ;; The C library's mktime or timegm on a struct tm, which takes fields out of their ranges.
  (define-cfun ($os/mktime ds . opt) (1 2 dictionary)
    (load-libc!)
    (let ([tm (make-bytevector 64 0)] [dst ($get ds ($kw "dst"))])
      (for-each
        (lambda (key i more)
          (let* ([v ($get ds ($kw key))] [x (z0 v)])
            (unless (or (eq? v jnil) (if windows? (and (fixnum? x) (fx<= -2147483648 x 2147483647)) (and (integer? x) (exact? x))))
              (jfail "bad slot #~a, expected ~a bit signed integer, got ~a" key (if windows? 32 64) ($describe v)))
            (bytevector-u32-native-set! tm (fx* 4 i) (logand (+ (if (eq? v jnil) 0 x) more) #xffffffff))))
        '("seconds" "minutes" "hours" "month-day" "month" "year") '(0 1 2 3 4 5) '(0 0 0 1 0 -1900))
      (bytevector-s32-native-set! tm 32 (cond [(eq? dst jnil) -1] [(jtruthy dst) 1] [else 0]))
      (let ([t (let ([local? (and (pair? opt) (jtruthy (car opt)))])
                 ((foreign-procedure (cond [windows? (if local? "_mktime64" "_mkgmtime64")] [local? "mktime"] [else "timegm"])
                                     (u8*) integer-64) tm))])
        (when (eqv? t -1) (jfail "~a" (last-errno-string)))
        t)))
  ;; (os/posix-exec args &opt flags env): replace this process (POSIX).
  (define-cfun ($os/posix-exec args . opt) (1 3)
    (sandbox-assert sb-subprocess)
    (when windows? (jfail "not supported on Windows"))
    (launching args opt
      (lambda (argv has env dir)
        (load-libc!)
        (let ([cargv (c-string-array! argv)])
          (flush-output-port (current-output-port))
          (flush-output-port (current-error-port))
          (when (has #\e)
            (let ([envp (car (c-string-array! (if env (env-items env) '())))])
              (if (foreign-entry? "_NSGetEnviron")
                  (foreign-set! 'void* ((foreign-procedure "_NSGetEnviron" () void*)) 0 envp)
                  (foreign-set! 'void* (foreign-entry "environ") 0 envp))))
          ((if (has #\p)
               (foreign-procedure "execvp" (string void*) int)
               (foreign-procedure "execv" (string void*) int))
           (car argv) (car cargv))
          (let ([text (last-errno-string)])
            (free-c-array! cargv)
            (launch-fail argv text))))))

  ;; ---- weak tables, GC, locks ---------------------------------------------------
  ;; A table with weak keys holds them through weak pairs (jdict's kind `weak`): the collector
  ;; drops them at any collection. Weak values and weak arrays (array/weak) are weak only across
  ;; gccollect: it swaps each such slot for a weak pair, collects, and puts back the survivors (a
  ;; dead array slot becomes nil, a dead table value removes its entry), as Janet's sweep does.
  ;; weak-valued has each weak container it is to do that for.
  (define weak-valued (make-weak-eq-hashtable))
  (define weak-valued-lock (make-mutex))
  (define (weak-register! x) (with-mutex weak-valued-lock (hashtable-set! weak-valued x #t)) x)
  (define (weak-array? a) (with-mutex weak-valued-lock (hashtable-contains? weak-valued a)))
  (define (weak-table n keys? values?)
    (let ([t (sized-table n)])
      (jdict-kind-set! t (make-weak keys? values? 0))
      (if values? (weak-register! t) t)))
  ;; A new table with room for n entries, weak as one of that kind is.
  (define (table-of-kind kind n) (if (weak? kind) (weak-table n (weak-keys? kind) (weak-values? kind)) (sized-table n)))
  (define-cfun ($table/weak n) (1 1 nat) (weak-table n #t #t))
  (define-cfun ($table/weak-keys n) (1 1 nat) (weak-table n #t #f))
  (define-cfun ($table/weak-values n) (1 1 nat) (weak-table n #f #t))
  (define-cfun ($array/weak n) (1 1 int) (weak-register! ($array/new n)))
  ;; Values that the collector can reclaim; numbers and immediates stay strong.
  (define (weakable? v) (not (or (number? v) (char? v) (boolean? v) (eq? v jnil) (symbol? v))))
  (define (weak-box v) (if (weakable? v) (weak-cons v '()) v))
  (define (weak-unbox b)
    (if (weak-pair? b) (let ([v (car b)]) (if (bwp-object? v) #f (list v))) (list b)))
  (define ($gccollect)
    ;; f gives an array's new element or a table's new value, or #f to drop it.
    (define (each-slot! x f)
      (if (jarray? x)
          (let ([d (jarray-data x)])
            (do ([i 0 (fx+ i 1)]) ((fx= i (jarray-count x)))
              (let ([r (f (vector-ref d i))]) (vector-set! d i (if r (car r) jnil)))))
          (let ([d (dict-data x)])
            (do ([i 0 (fx+ i 2)]) ((fx= i (vector-length d)))
              (unless (eq? (vector-ref d i) jnil)
                (let ([r (f (slot-value d i))]) (if r (slot-value-set! d i (car r)) (remove-slot! x d i))))))))
    ;; Held weakly themselves: one that is garbage goes, with what it holds.
    (let ([containers (map (lambda (x) (weak-cons x '())) (with-mutex weak-valued-lock (vector->list (hashtable-keys weak-valued))))])
      (define (each-container! f)
        (for-each (lambda (p) (let ([x (car p)]) (unless (bwp-object? x) (each-slot! x f)))) containers))
      (each-container! (lambda (v) (list (weak-box v))))
      (collect (collect-maximum-generation))
      (each-container! weak-unbox))
    jnil)
  (define gc-interval 0)
  (define ($gcinterval) gc-interval)
  (define-cfun ($gcsetinterval n) (1 1 size) (set! gc-interval n) jnil)
  ;; Locks are shared between threads. A task waiting for a lock another thread holds polls
  ;; for it (see await-poll). ev/lock is recursive (abstract.c: PTHREAD_MUTEX_RECURSIVE, or a
  ;; critical section): its own thread, whichever task, takes it again, and depth counts how
  ;; often. An rwlock is not: one held for writing by its own thread cannot be released while
  ;; that thread waits (Janet blocks the whole thread), so acquiring it again is an error.
  (define-record-type jlock (fields type m (mutable owner) (mutable depth) (mutable readers)) (nongenerative janet-lock-2))
  (define ($ev/lock) (make-jlock "core/lock" (make-mutex) #f 0 0))
  (define ($ev/rwlock) (make-jlock "core/rwlock" (make-mutex) #f 0 0))
  (define (lock-check type l)
    (unless (and (jlock? l) (string=? (jlock-type l) type)) (jfail "bad slot #0, expected ~a, got ~a" type ($describe l))))
  (define ($ev/acquire-lock l)
    (lock-check "core/lock" l)
    (let ([me (get-thread-id)])
      (await-poll (lambda () (with-mutex (jlock-m l)
                               (and (or (not (jlock-owner l)) (eqv? (jlock-owner l) me))
                                    (begin (jlock-owner-set! l me) (jlock-depth-set! l (fx+ (jlock-depth l) 1)) #t)))))
      l))
  (define ($ev/release-lock l)
    (lock-check "core/lock" l)
    (unless (with-mutex (jlock-m l)
              (and (eqv? (jlock-owner l) (get-thread-id))
                   (begin
                     (jlock-depth-set! l (fx- (jlock-depth l) 1))
                     (when (fx= (jlock-depth l) 0) (jlock-owner-set! l #f))
                     #t)))
      (jfail "cannot release lock"))
    l)
  (define ($ev/acquire-wlock l)
    (lock-check "core/rwlock" l)
    (let ([me (get-thread-id)])
      (when (with-mutex (jlock-m l) (eqv? (jlock-owner l) me))
        (jfail "ev/acquire-wlock: lock is held by this thread"))
      (await-poll (lambda () (with-mutex (jlock-m l)
                               (and (not (jlock-owner l)) (fx= (jlock-readers l) 0) (begin (jlock-owner-set! l me) #t)))))
      l))
  (define ($ev/release-wlock l)
    (lock-check "core/rwlock" l)
    (with-mutex (jlock-m l) (jlock-owner-set! l #f))
    l)
  (define ($ev/acquire-rlock l)
    (lock-check "core/rwlock" l)
    (let ([me (get-thread-id)])
      (when (with-mutex (jlock-m l) (eqv? (jlock-owner l) me))
        (jfail "ev/acquire-rlock: lock is held for writing by this thread"))
      (await-poll (lambda () (with-mutex (jlock-m l)
                               (and (not (jlock-owner l)) (begin (jlock-readers-set! l (fx+ (jlock-readers l) 1)) #t)))))
      l))
  (define ($ev/release-rlock l)
    (lock-check "core/rwlock" l)
    (with-mutex (jlock-m l) (jlock-readers-set! l (max 0 (fx- (jlock-readers l) 1))))
    l)

  ;; ---- reader ------------------------------------------------------------------
  ;; The Janet reader lives here so that compiled programs can call `parse`; (janetc reader)
  ;; wraps it for the compiler. Form encoding is documented there. `fail-with` receives the
  ;; error message and must not return.
  (define (long-string-post s indent)
    (let* ([n (string-length s)]
           [crlf? (lambda (i) (and (< (+ i 1) n) (char=? (string-ref s i) #\return) (char=? (string-ref s (+ i 1)) #\newline)))]
           [reindent?
            (let scan ([r 0])
              (cond [(>= r n) #t]
                    [(char=? (string-ref s r) #\newline)
                     (let col ([r (+ r 1)] [j 0])
                       (cond [(or (>= r n) (char=? (string-ref s r) #\newline) (>= j indent)) (scan r)]
                             [(char=? (string-ref s r) #\space) (col (+ r 1) (+ j 1))]
                             [(crlf? r) (scan r)]
                             [else #f]))]
                    [else (scan (+ r 1))]))]
           [s (if (not reindent?) s
                  (let ([out (open-output-string)])
                    (let loop ([r 0])
                      (cond [(>= r n) (get-output-string out)]
                            [(char=? (string-ref s r) #\newline)
                             (write-char #\newline out)
                             (let skip ([r (+ r 1)] [j 0])
                               (if (and (< r n) (not (char=? (string-ref s r) #\newline)) (< j indent))
                                   (skip (+ r 1) (+ j 1))
                                   (if (crlf? r) (begin (write-char #\return out) (loop (+ r 1))) (loop r))))]
                            [else (write-char (string-ref s r) out) (loop (+ r 1))]))))]
           [n (string-length s)]
           [a (cond [(and (> n 1) (char=? (string-ref s 0) #\return) (char=? (string-ref s 1) #\newline)) 2]
                    [(and (> n 0) (char=? (string-ref s 0) #\newline)) 1]
                    [else 0])]
           [len (- n a)]
           [b (cond [(and (> len 1) (char=? (string-ref s (- n 2)) #\return) (char=? (string-ref s (- n 1)) #\newline)) 2]
                    [(and (> len 0) (char=? (string-ref s (- n 1)) #\newline)) 1]
                    [else 0])])
      (substring s a (- n b))))

  ;; Port of strtod.c's janet_scan_number: [-+]R[rR]I.F[eE&][-+]X with `_` separators after the
  ;; first digit, `0x` hex, `&` exponents in the radix, and `p` binary exponents for hex. Returns
  ;; #f when tok is not a number. Literals with a point or exponent are flonums, as before.
  (define janet-scan-number
    (case-lambda [(tok) (janet-scan-number tok 0)] [(tok base) (or (scan-plain-number tok base) (scan-any-number tok base))]))
  ;; The common numbers, or #f: a sign, and digits that make less than 2^53, in base 10 with a
  ;; point. Both parts of a quotient by at most 10^18 are doubles exactly, so dividing them as
  ;; doubles rounds once; it cannot be a tie, where strtod.c rounds otherwise.
  (define (scan-plain-number tok base0)
    (let* ([n (string-length tok)] [base (if (eqv? base0 0) 10 base0)] [c0 (if (fx> n 0) (string-ref tok 0) #\nul)]
           [neg? (char=? c0 #\-)] [start (if (or neg? (char=? c0 #\+)) 1 0)])
      (and (fixnum? base) (fx<= 2 base 36)
           (let loop ([i start] [m 0] [places #f])   ; places: how many digits follow the point
             (if (fx= i n)
                 (and (fx> (fx- n start) (if places 1 0))
                      (if places
                          (and (fx<= places 18)
                               (let ([x (fl/ (fixnum->flonum m) (fixnum->flonum (ten^ places)))]) (if neg? (fl- x) x)))
                          (cond [(not neg?) m] [(fx= m 0) -0.0] [else (fx- m)])))
                 (let* ([c (char->integer (string-ref tok i))]
                        [d (cond [(fx<= 48 c 57) (fx- c 48)] [(fx<= 97 c 122) (fx- c 87)] [(fx<= 65 c 90) (fx- c 55)] [else 99])])
                   (cond [(and (fx< d base) (fx<= m 250000000000000)) (loop (fx+ i 1) (fx+ (fx* m base) d) (and places (fx+ places 1)))]
                         [(and (fx= c 46) (fx= base 10) (not places)) (loop (fx+ i 1) m 0)]
                         [else #f])))))))
  (define (scan-any-number tok base0)
    (let ([n (string-length tok)])
      (define (digit c)
        (cond [(char<=? #\0 c #\9) (- (char->integer c) 48)]
              [(char<=? #\a (char-downcase c) #\z) (+ 10 (- (char->integer (char-downcase c)) 97))]
              [else 99]))
      (call/cc
        (lambda (k)
          (define (bad) (k #f))
          (when (or (= n 0) (> n 1000)) (bad))
          (let* ([i 0] [neg #f] [base base0] [mant 0] [ex 0] [seenpoint #f] [seendigit #f] [foundexp #f] [exp-base 0] [inexact? #f])
            (define (ch j) (string-ref tok j))
            (cond [(char=? (ch 0) #\-) (set! neg #t) (set! i 1)] [(char=? (ch 0) #\+) (set! i 1)])
            (cond [(not (= base 0))]
                  [(and (< (+ i 1) n) (char=? (ch i) #\0) (char=? (ch (+ i 1)) #\x)) (set! base 16) (set! i (+ i 2))]
                  [(and (< (+ i 1) n) (char-numeric? (ch i)) (char=? (ch (+ i 1)) #\r)) (set! base (digit (ch i))) (set! i (+ i 2))]
                  [(and (< (+ i 2) n) (char-numeric? (ch i)) (char-numeric? (ch (+ i 1))) (char=? (ch (+ i 2)) #\r))
                   (set! base (+ (* 10 (digit (ch i))) (digit (ch (+ i 1)))))
                   (unless (<= 2 base 36) (bad))
                   (set! i (+ i 3))])
            (when (= base 0) (set! base 10))
            (set! exp-base base)
            (let loop ()
              (when (and (< i n) (memv (ch i) '(#\0 #\.)))
                (when seenpoint (set! ex (- ex 1)))
                (if (char=? (ch i) #\.)
                    (begin (when seenpoint (bad)) (set! seenpoint #t))
                    (set! seendigit #t))
                (set! i (+ i 1))
                (loop)))
            (let loop ()
              (when (< i n)
                (let ([c (ch i)])
                  (cond [(char=? c #\.) (when seenpoint (bad)) (set! seenpoint #t) (set! i (+ i 1)) (loop)]
                        [(char=? c #\&) (set! foundexp #t)]
                        [(and (= base 16) (memv c '(#\P #\p)))
                         (set! foundexp #t) (set! exp-base 10) (set! base 2) (set! ex (* ex 4))]
                        [(and (= base 10) (memv c '(#\E #\e))) (set! foundexp #t)]
                        [(char=? c #\_) (unless seendigit (bad)) (set! i (+ i 1)) (loop)]
                        [else
                         (let ([d (digit c)])
                           (when (>= d base) (bad))
                           (when seenpoint (set! ex (- ex 1)))
                           (set! mant (+ (* mant base) d))
                           (set! seendigit #t)
                           (set! i (+ i 1))
                           (loop))]))))
            (unless seendigit (bad))
            (when (and (< i n) foundexp)
              (let ([eneg #f] [ee 0])
                (set! seendigit #f)
                (set! i (+ i 1))
                (when (>= i n) (bad))
                (cond [(char=? (ch i) #\-) (set! eneg #t) (set! i (+ i 1))] [(char=? (ch i) #\+) (set! i (+ i 1))])
                (let loop ()
                  (when (< i n)
                    (let ([d (digit (ch i))])
                      (when (>= d exp-base) (bad))
                      (when (< ee 53687091) (set! ee (+ (* exp-base ee) d)))
                      (set! seendigit #t)
                      (set! i (+ i 1))
                      (loop))))
                (set! ex (if eneg (- ex ee) (+ ex ee)))))
            (unless seendigit (bad))
            (let* ([mag (cond [(= mant 0) 0]
                              [(> (abs ex) 2000) (if (> ex 0) +inf.0 0.0)]
                              [else (* mant (expt base ex))])]
                   [v (if neg (- mag) mag)])
              ;; strtod.c negates the double result, so -0, -0.0 and -0x0 read as negative zero.
              (let ([r (cond [(and neg (eqv? mag 0)) -0.0]
                             [(or seenpoint foundexp (not (integer? v))) (inexact v)]
                             [else (jnorm v)])])
                ;; The exact value above is correctly rounded; strtod.c's convert is not always
                ;; (2^53+1 reads as 2^53+2), so its double wins where the two differ.
                (if (or (eqv? r -0.0) (= mant 0)) r
                    (let ([d (strtod-convert neg mant base ex)])
                      (if (= (inexact r) d) r d))))))))))

  ;; Port of strtod.c's convert and bignat_extract on an exact natural mant (a BigNat of
  ;; base-2^31 digits, least significant first). Division truncates at each step as bignat_div
  ;; does, and only the top three digits feed the 54-bit rounding, so results match Janet's.
  (define (strtod-convert neg mant base ex)
    (define (ndigits v) (if (< v #x80000000) 0 (quotient (- (bitwise-length v) 1) 31)))
    (let* ([approx (+ (* 32 (ndigits mant)) 16 (exact (floor (* (/ (log base) (log 2.0)) ex))))]
           [mag (cond
                  [(> approx 1176) +inf.0]
                  [(< approx -1175) 0.0]
                  [else
                   (let-values ([(v e2)
                                 (if (>= ex 0)
                                     (values (* mant (expt base ex)) 0)
                                     (let ([shamt (- 5 (quotient ex 4))])
                                       (values (quotient (bitwise-arithmetic-shift-left mant (* 31 shamt))
                                                         (expt base (- ex)))
                                               (* -31 shamt))))])
                     (let ([n (ndigits v)])
                       (if (= n 0)
                           (inexact (* v (expt 2 e2)))
                           (let* ([nbits (- (bitwise-length v) (* 31 n))]
                                  [t (bitwise-arithmetic-shift v (- 62 (* 31 n)))]
                                  [t54 (bitwise-arithmetic-shift-right t (+ 8 nbits))]
                                  [t53 (bitwise-arithmetic-shift-right (if (odd? t54) (+ t54 1) t54) 1)]
                                  [big (> t53 #x1FFFFFFFFFFFFF)]
                                  [t53 (if big (bitwise-arithmetic-shift-right t53 1) t53)]
                                  [e2 (+ e2 (if big 1 0) (- nbits 53) (* 31 n))])
                             (inexact (* t53 (expt 2 e2)))))))])])
      (if neg (- mag) mag)))

  ;; parse and parse-all as boot.janet: reading errors and a missing value raise Janet errors.
  (define (parse-forms who str)
    (let ([src (if (string? str) str (bv->s (bytes-of 1 str)))])
      (janet-read src "" (lambda (msg) (jerror-raise (or (parse-error-message src) msg))))))
  ;; The error boot.janet's parse-all raises for src, from the parse.c port, or #f when it
  ;; parses there. janetc reads source with its own reader, whose messages differ.
  ;; The first parse error of src as the parser reports it to bad-parse: (line column message),
  ;; or #f.
  (define (parse-error-place src)
    (let ([p ($parser/new)])
      (define (place) (let ([w ($parser/where p)]) (list (vector-ref w 0) (vector-ref w 1) ($parser/error p))))
      ;; As run-context, by chunks: a chunk's forms are taken before the next is parsed.
      ($parser/consume p src)
      (let loop () (when ($parser/has-more p) ($parser/produce p) (loop)))
      (if (eq? (parser-status p) 'error)
          (place)
          (begin ($parser/eof p) (and (eq? (parser-status p) 'error) (place))))))
  (define (parse-error-message src)
    (let ([p ($parser/new)])
      ($parser/consume p src)
      (if (eq? (parser-status p) 'error)
          ($parser/error p)
          (begin
            ($parser/eof p)
            (let loop () (when ($parser/has-more p) ($parser/produce p) (loop)))
            (and (eq? (parser-status p) 'error) ($parser/error p))))))
  (define ($parse str)
    (let ([fs (parse-forms 'parse str)])
      (if (null? fs) (jerror-raise "no value") (car fs))))
  (define ($parse-all str) (list->jarray (parse-forms 'parse-all str)))

  ;; ---- core/parser: a port of parse.c ----------------------------------------------
  ;; The incremental byte-driven parser behind parser/*. States are records on a list (top
  ;; first); each names its consumer as a symbol. Values are built in this runtime's model:
  ;; ( ) tuples are lists, [ ] tuples immutable (bracket) vectors.
  (define-record-type jparser
    (fields (mutable states) (mutable args) (mutable argcount) (mutable buf) (mutable bufcount)
            (mutable error) (mutable generated?) (mutable lookback) (mutable line) (mutable column)
            (mutable pending) (mutable dead?))
    (nongenerative janet-parser))
  (define-record-type pstate
    (fields (mutable counter) (mutable argn) (mutable flags) (mutable consumer) line column)
    (nongenerative janet-parse-state))
  (define PF-CONTAINER #x100) (define PF-BUFFER #x200) (define PF-PARENS #x400)
  (define PF-SQR #x800) (define PF-CURLY #x1000) (define PF-STRING #x2000)
  (define PF-LONGSTRING #x4000) (define PF-READERMAC #x8000) (define PF-ATSYM #x10000)
  (define PF-COMMENT #x20000) (define PF-TOKEN #x40000) (define PF-INSTRING #x100000)
  (define PF-END-CANDIDATE #x200000)
  (define (pflag? s f) (not (fx= 0 (fxand (pstate-flags s) f))))
  (define (parser-init)
    (let ([p (make-jparser '() (make-vector 8) 0 (make-bytevector 16) 0 #f #f -1 1 0 0 #f)])
      (pushstate! p 'root PF-CONTAINER)
      p))
  (define (pushstate! p consumer flags)
    (jparser-states-set! p (cons (make-pstate 0 0 flags consumer (jparser-line p) (jparser-column p)) (jparser-states p))))
  (define (statecount p) (length (jparser-states p)))
  (define (drop-state! p) (jparser-states-set! p (cdr (jparser-states p))))
  (define (push-buf! p b)
    (let ([n (jparser-bufcount p)] [bv (jparser-buf p)])
      (when (fx= n (bytevector-length bv))
        (let ([nb (make-bytevector (fx* 2 (fx+ n 1)))]) (bytevector-copy! bv 0 nb 0 n) (jparser-buf-set! p nb)))
      (bytevector-u8-set! (jparser-buf p) n b)
      (jparser-bufcount-set! p (fx+ n 1))))
  (define (push-arg! p v)
    (let ([n (jparser-argcount p)] [a (jparser-args p)])
      (when (fx= n (vector-length a))
        (let ([na (make-vector (fx* 2 (fx+ n 1)))]) (do ([i 0 (fx+ i 1)]) ((fx= i n)) (vector-set! na i (vector-ref a i))) (jparser-args-set! p na)))
      (vector-set! (jparser-args p) n v)
      (jparser-argcount-set! p (fx+ n 1))))
  (define (pop-args! p k)
    (let* ([n (jparser-argcount p)] [a (jparser-args p)]
           [xs (let loop ([i (fx- n 1)] [acc '()]) (if (fx< i (fx- n k)) acc (loop (fx- i 1) (cons (vector-ref a i) acc))))])
      (jparser-argcount-set! p (fx- n k))
      xs))
  (define (buf-string p start end)
    (let ([bv (jparser-buf p)] [s (make-string (fx- end start))])
      (do ([i start (fx+ i 1)]) ((fx= i end) s) (string-set! s (fx- i start) (integer->char (bytevector-u8-ref bv i))))))
  (define (readermac-name c)
    (case (integer->char c) [(#\') 'quote] [(#\,) 'unquote] [(#\;) 'splice] [(#\|) 'short-fn] [(#\~) 'quasiquote] [else '<unknown>]))
  (define (popstate! p val)
    (let loop ([val val])
      (let ([top (car (jparser-states p))])
      (drop-state! p)
      ;; Each tuple's place, for tuple/sourcemap (the empty one is one object in Chez).
      (when (or (pair? val) (and (vector? val) (fx> (vector-length val) 0)))
        ($tuple/setmap val (pstate-line top) (pstate-column top)))
      (let ([newtop (car (jparser-states p))])
        (cond [(pflag? newtop PF-CONTAINER)
               (pstate-argn-set! newtop (fx+ 1 (pstate-argn newtop)))
               (if (null? (cdr (jparser-states p)))
                   ;; As janet_parser's popstate: the wrapper (parser/produce p true) returns
                   ;; carries the value's starting line and column.
                   (let ([w (list val)])
                     ($tuple/setmap w (pstate-line top) (pstate-column top))
                     (jparser-pending-set! p (fx+ 1 (jparser-pending p))) (push-arg! p w))
                   (push-arg! p val))]
              [(pflag? newtop PF-READERMAC)
               (loop (list (readermac-name (fxand (pstate-flags newtop) #xff)) val))]
              [else (void)])))))
  (define (delim-open-string s)
    (cond [(pflag? s PF-PARENS) "("] [(pflag? s PF-SQR) "["] [(pflag? s PF-CURLY) "{"]
          [(pflag? s PF-STRING) "\""] [(pflag? s PF-LONGSTRING) (make-string (pstate-argn s) #\`)] [else ""]))
  ;; stack_index counts from the bottom (0 is the root frame), as parse.c's delim_error.
  (define (delim-error! p idx c msg)
    (let ([s (list-ref (reverse (jparser-states p)) idx)])
      (jparser-error-set! p
        (string-append msg (if c (string (integer->char c)) "")
                       (if (fx> idx 0)
                           (format ", ~a opened at line ~a, column ~a" (delim-open-string s) (pstate-line s) (pstate-column s))
                           "")))
      (jparser-generated?-set! p #t)))
  (define (to-hex c)
    (cond [(fx<= 48 c 57) (fx- c 48)] [(fx<= 65 c 70) (fx- c 55)] [(fx<= 97 c 102) (fx- c 87)] [else -1]))
  (define (check-escape c)
    (case (integer->char c)
      [(#\x #\u #\U) 1] [(#\n) 10] [(#\t) 9] [(#\r) 13] [(#\0 #\z) 0] [(#\f) 12] [(#\v) 11]
      [(#\a) 7] [(#\b) 8] [(#\') 39] [(#\?) 63] [(#\e) 27] [(#\") 34] [(#\\) 92] [else -1]))
  ;; The UTF-8 bytes of a code point; as parse.c's write_codepoint, those of a surrogate too.
  (define (codepoint-bytes cp)
    (define (tail shift) (fxior #x80 (fxand (fxsrl cp shift) #x3f)))
    (cond [(fx<= cp #x7f) (list cp)]
          [(fx<= cp #x7ff) (list (fxior #xc0 (fxsrl cp 6)) (tail 0))]
          [(fx<= cp #xffff) (list (fxior #xe0 (fxsrl cp 12)) (tail 6) (tail 0))]
          [else (list (fxior #xf0 (fxsrl cp 18)) (tail 12) (tail 6) (tail 0))]))
  (define (parser-whitespace? c) (memv c '(32 9 10 13 0 11 12)))
  ;; parse.c's symchars table: A-Z a-z 0-9 !$%&*+-./:<=>?@^_ and every byte above 127.
  (define (parser-symbol-char? c)
    (or (fx> c 127) (fx<= 65 c 90) (fx<= 97 c 122) (fx<= 48 c 57)
        (memv c '(33 36 37 38 42 43 45 46 47 58 60 61 62 63 64 94 95))))
  (define (valid-utf8? bv start end)
    (let loop ([i start])
      (if (fx>= i end) #t
          (let* ([c (bytevector-u8-ref bv i)]
                 [nexti (cond [(fx< c #x80) (fx+ i 1)] [(fx= (fxsrl c 5) 6) (fx+ i 2)]
                              [(fx= (fxsrl c 4) #xe) (fx+ i 3)] [(fx= (fxsrl c 3) #x1e) (fx+ i 4)] [else #f])])
            (and nexti (fx<= nexti end)
                 (let tl ([j (fx+ i 1)]) (or (fx>= j nexti) (and (fx= (fxsrl (bytevector-u8-ref bv j) 6) 2) (tl (fx+ j 1)))))
                 (not (and (fx= nexti (fx+ i 2)) (fx< c #xc2)))
                 (not (and (fx= c #xe0) (fx< (bytevector-u8-ref bv (fx+ i 1)) #xa0)))
                 (not (and (fx= c #xf0) (fx< (bytevector-u8-ref bv (fx+ i 1)) #x90)))
                 (loop nexti))))))
  ;; janet_scan_numeric: a :s, :u or :n suffix reads an int/s64, an int/u64 or a number.
  (define (scan-numeric tok)
    (let ([n (string-length tok)])
      (if (and (>= n 2) (char=? (string-ref tok (- n 2)) #\:))
          (let ([body (substring tok 0 (- n 2))])
            (case (string-ref tok (- n 1))
              [(#\n) (janet-scan-number body)]
              [(#\s) (let ([v (scan-int 's64 body)]) (and v (make-jint 's64 v)))]
              [(#\u) (let ([v (scan-int 'u64 body)]) (and v (make-jint 'u64 v)))]
              [else #f]))
          (janet-scan-number tok))))
  (define (string-end! p s)
    (let* ([raw (buf-string p 0 (jparser-bufcount p))]
           [str (if (pflag? s PF-LONGSTRING) (long-string-post raw (fx- (pstate-column s) 1)) raw)])
      (jparser-bufcount-set! p 0)
      (popstate! p (if (pflag? s PF-BUFFER) (string->jbuffer str) str))))
  (define (token-end! p s)
    (let* ([blen (jparser-bufcount p)] [bv (jparser-buf p)] [tok (buf-string p 0 blen)]
           [b0 (bytevector-u8-ref bv 0)]
           [start-dig (fx<= 48 b0 57)]
           [start-num (or start-dig (memv b0 '(45 43 46)))]
           [ascii? (fx= 0 (pstate-argn s))])
      (define (done v) (jparser-bufcount-set! p 0) (popstate! p v))
      (cond [(fx= b0 58)
             (if (or ascii? (valid-utf8? bv 1 blen))
                 (done ($kw (substring tok 1 blen)))
                 (jparser-error-set! p "invalid utf-8 in keyword"))]
            [(and start-num (scan-numeric tok)) => done]
            [(string=? tok "nil") (done jnil)]
            [(string=? tok "false") (done #f)]
            [(string=? tok "true") (done #t)]
            [start-dig (jparser-error-set! p "symbol literal cannot start with a digit")]
            [(or ascii? (valid-utf8? bv 0 blen)) (done (string->symbol tok))]
            [else (jparser-error-set! p "invalid utf-8 in symbol")])))
  (define (close-container! p s c)
    (let ([argn (pstate-argn s)])
      (cond [(or (and (fx= c 41) (pflag? s PF-PARENS)) (and (fx= c 93) (pflag? s PF-SQR)))
             (let ([xs (pop-args! p argn)])
               (popstate! p (cond [(pflag? s PF-ATSYM) (list->jarray xs)] [(fx= c 93) (vector->immutable-vector (list->vector xs))] [else xs])))]
            [(and (fx= c 125) (pflag? s PF-CURLY))
             (if (odd? argn)
                 (jparser-error-set! p "struct and table literals expect even number of arguments")
                 (let ([xs (pop-args! p argn)])
                   (popstate! p (apply (if (pflag? s PF-ATSYM) $make-table $make-struct) xs))))]
            [else (delim-error! p (fx- (statecount p) 1) c "mismatched delimiter ")])))
  ;; One consumer step; returns #t when the byte was consumed.
  (define (parser-step! p s c)
    (case (pstate-consumer s)
      [(root)
       (cond [(memv c '(39 44 59 126 124)) (pushstate! p 'root (fxior PF-READERMAC c)) #t]
             [(fx= c 34) (pushstate! p 'string PF-STRING) #t]
             [(fx= c 35) (pushstate! p 'comment PF-COMMENT) #t]
             [(fx= c 64) (pushstate! p 'atsign PF-ATSYM) #t]
             [(fx= c 96) (pushstate! p 'longstring PF-LONGSTRING) #t]
             [(memv c '(41 93 125))
              (if (fx= (statecount p) 1)
                  (delim-error! p 0 c "unexpected closing delimiter ")
                  (close-container! p s c))
              #t]
             [(fx= c 40) (pushstate! p 'root (fxior PF-CONTAINER PF-PARENS)) #t]
             [(fx= c 91) (pushstate! p 'root (fxior PF-CONTAINER PF-SQR)) #t]
             [(fx= c 123) (pushstate! p 'root (fxior PF-CONTAINER PF-CURLY)) #t]
             [(parser-whitespace? c) #t]
             [(not (parser-symbol-char? c)) (jparser-error-set! p "unexpected character") #t]
             [else (pushstate! p 'token PF-TOKEN) #f])]
      [(token)
       (if (parser-symbol-char? c)
           (begin (push-buf! p c) (when (fx> c 127) (pstate-argn-set! s 1)) #t)
           (begin (token-end! p s) #f))]
      [(string)
       (cond [(fx= c 92) (pstate-consumer-set! s 'escape1)]
             [(fx= c 34) (string-end! p s)]
             [(not (memv c '(10 13))) (push-buf! p c)])
       #t]
      [(escape1)
       (let ([e (check-escape c)])
         (cond [(fx< e 0) (jparser-error-set! p "invalid string escape sequence")]
               [(fx= c 120) (pstate-counter-set! s 2) (pstate-argn-set! s 0) (pstate-consumer-set! s 'escapeh)]
               [(memv c '(117 85)) (pstate-counter-set! s (if (fx= c 117) 4 6)) (pstate-argn-set! s 0) (pstate-consumer-set! s 'escapeu)]
               [else (push-buf! p e) (pstate-consumer-set! s 'string)]))
       #t]
      [(escapeh escapeu)
       (let ([d (to-hex c)] [u? (eq? (pstate-consumer s) 'escapeu)])
         (if (fx< d 0)
             (jparser-error-set! p (if u? "invalid hex digit in unicode escape" "invalid hex digit in hex escape"))
             (begin
               (pstate-argn-set! s (+ (* 16 (pstate-argn s)) d))
               (pstate-counter-set! s (fx- (pstate-counter s) 1))
               (when (fx= 0 (pstate-counter s))
                 (cond [(not u?) (push-buf! p (fxand (pstate-argn s) #xff)) (pstate-argn-set! s 0) (pstate-consumer-set! s 'string)]
                       [(> (pstate-argn s) #x10ffff) (jparser-error-set! p "invalid unicode codepoint")]
                       [else (for-each (lambda (b) (push-buf! p b)) (codepoint-bytes (pstate-argn s))) (pstate-argn-set! s 0) (pstate-consumer-set! s 'string)])))))
       #t]
      [(comment)
       (if (fx= c 10) (begin (drop-state! p) (jparser-bufcount-set! p 0)) (push-buf! p c))
       #t]
      [(longstring)
       (cond [(pflag? s PF-INSTRING)
              (if (fx= c 96)
                  (begin (pstate-flags-set! s (fxand (fxior (pstate-flags s) PF-END-CANDIDATE) (fxnot PF-INSTRING)))
                         (pstate-counter-set! s 1))
                  (push-buf! p c))
              #t]
             [(pflag? s PF-END-CANDIDATE)
              (cond [(fx= (pstate-counter s) (pstate-argn s)) (string-end! p s) #f]
                    [(and (fx= c 96) (fx< (pstate-counter s) (pstate-argn s))) (pstate-counter-set! s (fx+ 1 (pstate-counter s))) #t]
                    [else (do ([i 0 (fx+ i 1)]) ((fx= i (pstate-counter s))) (push-buf! p 96))
                          (push-buf! p c)
                          (pstate-counter-set! s 0)
                          (pstate-flags-set! s (fxior (fxand (pstate-flags s) (fxnot PF-END-CANDIDATE)) PF-INSTRING))
                          #t])]
             [else
              (pstate-argn-set! s (fx+ 1 (pstate-argn s)))
              (unless (fx= c 96) (pstate-flags-set! s (fxior (pstate-flags s) PF-INSTRING)) (push-buf! p c))
              #t])]
      [(atsign)
       (drop-state! p)
       (case (integer->char c)
         [(#\{) (pushstate! p 'root (fxior PF-CONTAINER PF-CURLY PF-ATSYM)) #t]
         [(#\") (pushstate! p 'string (fxior PF-BUFFER PF-STRING)) #t]
         [(#\`) (pushstate! p 'longstring (fxior PF-BUFFER PF-LONGSTRING)) #t]
         [(#\[) (pushstate! p 'root (fxior PF-CONTAINER PF-SQR PF-ATSYM)) #t]
         [(#\() (pushstate! p 'root (fxior PF-CONTAINER PF-PARENS PF-ATSYM)) #t]
         [else (pushstate! p 'token PF-TOKEN) (push-buf! p 64) #f])]
      [else (jfail "parser: bad state")]))
  (define (parser-check-dead p)
    (when (jparser-dead? p) (jfail "parser is dead, cannot consume"))
    (when (jparser-error p) (jfail "parser has unchecked error, cannot consume")))
  (define (parser-consume-byte! p c)
    (parser-check-dead p)
    (cond [(fx= c 13) (jparser-line-set! p (+ 1 (jparser-line p))) (jparser-column-set! p 0)]
          [(fx= c 10) (jparser-column-set! p 0) (unless (eqv? (jparser-lookback p) 13) (jparser-line-set! p (+ 1 (jparser-line p))))]
          [else (jparser-column-set! p (+ 1 (jparser-column p)))])
    (let loop ()
      (unless (jparser-error p)
        (unless (parser-step! p (car (jparser-states p)) c) (loop))))
    (jparser-lookback-set! p c))
  (define (parser-status p)
    (cond [(jparser-error p) 'error] [(jparser-dead? p) 'dead] [(fx> (statecount p) 1) 'pending] [else 'root]))
  (define (parser-flush! p)
    (jparser-argcount-set! p 0)
    (jparser-states-set! p (last-pair (jparser-states p)))
    (jparser-bufcount-set! p 0)
    (jparser-pending-set! p 0)
    (pstate-argn-set! (car (jparser-states p)) 0))
  (define (parser-arg who p)
    (unless (jparser? p) (jfail "bad slot #0, expected core/parser, got ~a" ($describe p))) p)
  (define (parser-int who x)
    (arg:int 1 x)
    (z0 x))
  (define (bytes-view who x)
    (cond [(string? x) (s->bv x)]
          [(jbuffer? x) (let ([b (make-bytevector (jbuffer-len x))]) (bytevector-copy! (jbuffer-bytes x) 0 b 0 (jbuffer-len x)) b)]
          [(symbol? x) (s->bv (symbol->string x))]
          [(jkw? x) (s->bv (jkw-name x))]
          [else (jfail "bad slot #1, expected bytes, got ~a" ($describe x))]))
  (define ($parser/new) (parser-init))
  (define-cfun ($parser/consume p bytes . opt) (2 3 parser bytes int)
    (let* ([bv (bytes-view 'parser/consume bytes)] [len (bytevector-length bv)]
           [off (if (pair? opt) (parser-int 'parser/consume (car opt)) 0)])
      (when (or (< off 0) (> off len)) (jfail "invalid offset ~a out of range [0,~a]" off len))
      (let loop ([i off])
        (if (fx= i len) (fx- i off)
            (begin (parser-consume-byte! p (bytevector-u8-ref bv i))
                   (if (memq (parser-status p) '(root pending)) (loop (fx+ i 1)) (fx- (fx+ i 1) off)))))))
  (define ($parser/byte p b)
    (parser-arg 'parser/byte p)
    (parser-consume-byte! p (fxand #xff (parser-int 'parser/byte b)))
    p)
  (define ($parser/eof p)
    (parser-arg 'parser/eof p)
    (parser-check-dead p)
    (let ([oldline (jparser-line p)] [oldcol (jparser-column p)])
      (parser-consume-byte! p 10)
      (when (fx> (statecount p) 1) (delim-error! p (fx- (statecount p) 1) #f "unexpected end of source"))
      (jparser-line-set! p oldline)
      (jparser-column-set! p oldcol)
      (jparser-dead?-set! p #t))
    p)
  (define ($parser/insert p v)
    (parser-arg 'parser/insert p)
    (when (eq? (pstate-consumer (car (jparser-states p))) 'token)
      (parser-consume-byte! p 32)
      (jparser-column-set! p (- (jparser-column p) 1)))
    (let* ([sts (jparser-states p)]
           [sts (if (pflag? (car sts) PF-COMMENT) (cdr sts) sts)]
           [s (car sts)])
      (cond [(pflag? s PF-CONTAINER)
             (pstate-argn-set! s (fx+ 1 (pstate-argn s)))
             (if (null? (cdr sts))
                 (begin (jparser-pending-set! p (fx+ 1 (jparser-pending p))) (push-arg! p (list v)))
                 (push-arg! p v))]
            [(pflag? s (fxior PF-STRING PF-LONGSTRING))
             (for-each (lambda (b) (push-buf! p b)) (bytevector->u8-list (s->bv ($string v))))]
            [else (jfail "cannot insert value into parser")]))
    p)
  (define ($parser/has-more p) (parser-arg 'parser/has-more p) (fx> (jparser-pending p) 0))
  (define ($parser/status p) (parser-arg 'parser/status p) ($kw (symbol->string (parser-status p))))
  (define ($parser/error p)
    (parser-arg 'parser/error p)
    (if (eq? (parser-status p) 'error)
        (let ([e (jparser-error p)])
          (jparser-error-set! p #f)
          (jparser-generated?-set! p #f)
          (parser-flush! p)
          e)
        jnil))
  (define-cfun ($parser/produce p . opt) (1 2 parser)
    (if (fx= 0 (jparser-pending p)) jnil
        (let* ([a (jparser-args p)] [n (jparser-argcount p)] [w (vector-ref a 0)])
          (do ([i 1 (fx+ i 1)]) ((fx= i n)) (vector-set! a (fx- i 1) (vector-ref a i)))
          (jparser-pending-set! p (fx- (jparser-pending p) 1))
          (jparser-argcount-set! p (fx- n 1))
          (let ([root (car (last-pair (jparser-states p)))]) (pstate-argn-set! root (fx- (pstate-argn root) 1)))
          (if (and (pair? opt) (jtruthy (car opt))) w (car w)))))
  (define ($parser/flush p) (parser-arg 'parser/flush p) (parser-flush! p) p)
  (define-cfun ($parser/where p . opt) (1 3 parser int int)
    (when (pair? opt)
      (let ([line (parser-int 'parser/where (car opt))])
        (when (< line 1) (jfail "invalid line number ~a" line))
        (jparser-line-set! p line))
      (when (pair? (cdr opt))
        (let ([col (parser-int 'parser/where (cadr opt))])
          (when (< col 0) (jfail "invalid column number ~a" col))
          (jparser-column-set! p col))))
    (vector (jparser-line p) (jparser-column p)))
  (define ($parser/clone p)
    (parser-arg 'parser/clone p)
    (let ([bv (make-bytevector (max 1 (jparser-bufcount p)))] [av (make-vector (max 1 (jparser-argcount p)))])
      (bytevector-copy! (jparser-buf p) 0 bv 0 (jparser-bufcount p))
      (do ([i 0 (fx+ i 1)]) ((fx= i (jparser-argcount p))) (vector-set! av i (vector-ref (jparser-args p) i)))
      (make-jparser (map (lambda (s) (make-pstate (pstate-counter s) (pstate-argn s) (pstate-flags s) (pstate-consumer s) (pstate-line s) (pstate-column s)))
                         (jparser-states p))
                    av (jparser-argcount p) bv (jparser-bufcount p) (jparser-error p) (jparser-generated? p)
                    (jparser-lookback p) (jparser-line p) (jparser-column p) (jparser-pending p) (jparser-dead? p))))
  (define (parse-state-frame s args buf)
    (let ([t (new-table)] [buffer? #f])
      (define (put! k v) (tset! t ($kw k) v))
      (when (pflag? s PF-CONTAINER) (put! "args" (list->jarray args)))
      (put! "type"
        ($kw (cond [(or (pflag? s PF-PARENS) (pflag? s PF-SQR)) (if (pflag? s PF-ATSYM) "array" "tuple")]
                   [(pflag? s PF-CURLY) (if (pflag? s PF-ATSYM) "table" "struct")]
                   [(or (pflag? s PF-STRING) (pflag? s PF-LONGSTRING)) (set! buffer? #t) (if (pflag? s PF-BUFFER) "buffer" "string")]
                   [(pflag? s PF-COMMENT) (set! buffer? #t) "comment"]
                   [(pflag? s PF-TOKEN) (set! buffer? #t) "token"]
                   [(pflag? s PF-ATSYM) "at"]
                   [(pflag? s PF-READERMAC)
                    (case (integer->char (fxand (pstate-flags s) #xff))
                      [(#\') "quote"] [(#\,) "unquote"] [(#\;) "splice"] [(#\~) "quasiquote"] [else "<reader>"])]
                   [else "root"])))
      (when buffer? (put! "buffer" buf))
      (put! "line" (pstate-line s))
      (put! "column" (pstate-column s))
      t))
  (define (parser-frames p)
    (let ([buf (buf-string p 0 (jparser-bufcount p))])
      ;; Walk from the top frame down, taking each container's args off the end of the stack.
      (let loop ([sts (jparser-states p)] [end (jparser-argcount p)] [acc '()])
        (if (null? sts) (list->jarray acc)
            (let* ([s (car sts)]
                   [k (if (pflag? s PF-CONTAINER) (pstate-argn s) 0)]
                   [args (let collect ([i (fx- end 1)] [xs '()]) (if (fx< i (fx- end k)) xs (collect (fx- i 1) (cons (vector-ref (jparser-args p) i) xs))))])
              (loop (cdr sts) (fx- end k) (cons (parse-state-frame s args buf) acc)))))))
  (define (parser-delimiters p)
    (apply string-append (map delim-open-string (reverse (jparser-states p)))))
  (define-cfun ($parser/state p . opt) (1 2 parser keyword)
    (if (pair? opt)
        (let ([k (car opt)])
          (cond [(string=? (jkw-name k) "frames") (parser-frames p)]
                [(string=? (jkw-name k) "delimiters") (parser-delimiters p)]
                [else (jfail "unexpected keyword ~a" ($describe k))]))
        ($make-table ($kw "frames") (parser-frames p) ($kw "delimiters") (parser-delimiters p))))
  (define (parser-method name)
    (cond [(assoc name `(("byte" . ,$parser/byte) ("clone" . ,$parser/clone) ("consume" . ,$parser/consume)
                         ("eof" . ,$parser/eof) ("error" . ,$parser/error) ("flush" . ,$parser/flush)
                         ("has-more" . ,$parser/has-more) ("insert" . ,$parser/insert) ("produce" . ,$parser/produce)
                         ("state" . ,$parser/state) ("status" . ,$parser/status) ("where" . ,$parser/where)))
           => cdr]
          [else jnil]))


  ;; ---- filewatch: filewatch.c's three backends ------------------------------------------
  ;; Linux (inotify): the descriptor is non-blocking; filewatch/listen starts a task that polls
  ;; it with read(2) and gives one struct per event to the channel, as watcher_callback_read.
  ;; macOS, FreeBSD, OpenBSD (kqueue): each path is open(2)ed and registered as EVFILT_VNODE on
  ;; one kqueue; the listening task polls it with a zero-timeout kevent(2), one struct per
  ;; NOTE_* bit set. Windows (ReadDirectoryChangesW): each path is a directory handle opened
  ;; for overlapped I/O; one task per path keeps a read in flight and polls it with
  ;; GetOverlappedResult (no wait), one struct per FILE_NOTIFY_INFORMATION record.
  ;; NetBSD (whose struct kevent differs and is versioned) raises filewatch.c's own "filewatch
  ;; not supported on this platform", as every other platform without a backend.
  (define-record-type jwatcher
    (fields (mutable fd) wds chan default-flags (mutable watching?) (mutable cookie))
    (nongenerative janet-filewatch))
  (define (watch-backend)
    (let ([os (jkw-name (os-name))])
      (cond [(string=? os "linux") 'inotify]
            [(member os '("macos" "freebsd" "openbsd")) 'kqueue]
            [(string=? os "windows") 'windows]
            [else #f])))
  (define linux-watch-flags
    '(("access" . #x1) ("all" . #xfff) ("attrib" . #x4) ("close-nowrite" . #x10) ("close-write" . #x8)
      ("create" . #x100) ("delete" . #x200) ("delete-self" . #x400) ("ignored" . #x8000) ("modify" . #x2)
      ("move-self" . #x800) ("moved-from" . #x40) ("moved-to" . #x80) ("open" . #x20)
      ("q-overflow" . #x4000) ("unmount" . #x2000)))
  ;; <sys/event.h> NOTE_* values: the common ones are the same on every BSD; filewatch.c adds
  ;; each optional one under #ifdef, so the table follows the host. Sorted by name, "all" first
  ;; (event decoding skips it, as watcher_callback_read starts at index 1).
  (define kqueue-watch-flags
    (let* ([os (jkw-name (os-name))]
           [extra (cond [(string=? os "macos") '(("funlock" . #x100))]
                        [(string=? os "freebsd") '(("close" . #x100) ("close-write" . #x200) ("open" . #x80) ("read" . #x400))]
                        [(string=? os "openbsd") '(("truncate" . #x80))]
                        [else '()])]
           [common '(("attrib" . #x8) ("delete" . #x1) ("extend" . #x4) ("link" . #x10)
                     ("rename" . #x20) ("revoke" . #x40) ("write" . #x2))]
           [named (list-sort (lambda (a b) (string<? (car a) (car b))) (append common extra))])
      (cons (cons "all" (fold-left (lambda (acc e) (logor acc (cdr e))) 0 named)) named)))
  ;; <winnt.h> FILE_NOTIFY_CHANGE_*, plus filewatch.c's own WATCHFLAG_RECURSIVE bit.
  (define windows-watch-recursive #x100000)
  (define windows-watch-flags
    `(("all" . ,(logor #x4 #x40 #x2 #x1 #x20 #x10 #x100 #x8 #x100000))
      ("attributes" . #x4) ("creation" . #x40) ("dir-name" . #x2) ("file-name" . #x1)
      ("last-access" . #x20) ("last-write" . #x10) ("recursive" . #x100000) ("security" . #x100)
      ("size" . #x8)))
  (define windows-watch-actions '#("unknown" "added" "removed" "modified" "renamed-old" "renamed-new"))
  (define (filewatch-check-platform)
    (unless (watch-backend) (jfail "filewatch not supported on this platform")))
  (define (errno-location)
    ((foreign-procedure (cond [(member (jkw-name (os-name)) '("macos" "freebsd")) "__error"]
                              [(string=? (jkw-name (os-name)) "openbsd") "__errno"]
                              [windows? "_errno"]
                              [else "__errno_location"]) () void*)))
  (define (last-errno) (foreign-ref 'int (errno-location) 0))
  (define (last-errno-string) ((foreign-procedure "strerror" (int) string) (last-errno)))
  ;; (os/isatty &opt file), os.c: file defaults to stdout.
  ;; Named wrappers around each foreign procedure (Chez 10.3 fasl rule, see win-overlapped-result).
  (define (c-isatty fd) (load-libc!) ((foreign-procedure (if windows? "_isatty" "isatty") (int) int) fd))
  (define (c-tcgetattr fd t) ((foreign-procedure "tcgetattr" (int u8*) int) fd t))
  (define (c-tcsetattr fd how t) ((foreign-procedure "tcsetattr" (int int u8*) int) fd how t))
  (define (c-read-byte fd b) ((foreign-procedure "read" (int u8* size_t) ssize_t) fd b 1))
  ;; ioctl is variadic in its third argument, as fcntl is (see fcntl-proc).
  (define-syntax ioctl-proc
    (lambda (x)
      (if (call-with-values scheme-version-number (lambda (major . rest) (>= major 10)))
          #'(foreign-procedure (__varargs_after 2) "ioctl" (int unsigned-long u8*) int)
          #'(foreign-procedure "ioctl" (int unsigned-long u8*) int))))
  (define (c-ioctl-winsize fd req ws) ((ioctl-proc) fd req ws))
  (define (c-getpid) ((foreign-procedure "getpid" () int)))
  (define (c-kill pid sig) ((foreign-procedure "kill" (int int) int) pid sig))
  (define (jfile-fd who f)
    (cond [(eq? f $stdin) 0] [(eq? f $stdout) 1] [(eq? f $stderr) 2]
          [(and (jfile? f) (or (jfile-in f) (jfile-out f)))
           => (lambda (p) (guard (c [#t (jfail "~a: not a valid stream" who)]) (port-file-descriptor p)))]
          [else (jfail "~a: expected core/file" who)]))
  (define-cfun ($os/isatty . f) (0 1 file)
    (not (fx= 0 (c-isatty (jfile-fd 'os/isatty (if (pair? f) (car f) $stdout))))))
  ;; (janetc/tty op ...): the terminal primitives of the CLI's line editor, after shell.c (POSIX
  ;; only; on Windows :raw answers nil and the editor falls back to plain line reading).
  ;;   :raw         stdin to raw mode as shell.c's rawmode; the saved termios (a buffer), or nil
  ;;   :restore t   restore a termios :raw returned
  ;;   :read        one byte from fd 0, unbuffered; nil at end of input or on error
  ;;   :cols        the terminal width (TIOCGWINSZ), 80 when unknown
  ;;   :signal sig  raise :int or :stop on this process (shell.c's ctrl-c and ctrl-z)
  (define ($janetc/tty op . args)
    (let ([op (if (jkw? op) (jkw-name op) "")] [linux? (string=? (jkw-name (os-name)) "linux")])
      (cond
        [(string=? op "raw")
         (if (not (or linux? macos?)) jnil
             (let ([saved (make-bytevector 128 0)])
               (load-libc!)
               (if (or (fx= 0 (c-isatty 0)) (not (fx= 0 (c-tcgetattr 0 saved)))) jnil
                   (let* ([t (bytevector-copy saved)]
                          [w (if linux? 4 8)]
                          [ref (lambda (i) (if linux? (bytevector-u32-native-ref t (* i w)) (bytevector-u64-native-ref t (* i w))))]
                          [set (lambda (i v) (if linux? (bytevector-u32-native-set! t (* i w) v) (bytevector-u64-native-set! t (* i w) v)))]
                          ;; BRKINT ICRNL INPCK ISTRIP IXON; CS8; ECHO ICANON IEXTEN ISIG
                          [iflags (if linux? (logior 2 #x100 #x10 #x20 #x400) (logior 2 #x100 #x10 #x20 #x200))]
                          [cs8 (if linux? #x30 #x300)]
                          [lflags (if linux? (logior 8 2 #x8000 1) (logior 8 #x100 #x400 #x80))]
                          [cc (if linux? 17 32)])
                     (set 0 (logand (ref 0) (lognot iflags)))
                     (set 2 (logior (ref 2) cs8))
                     (set 3 (logand (ref 3) (lognot lflags)))
                     (bytevector-u8-set! t (+ cc (if linux? 6 16)) 1)   ; VMIN
                     (bytevector-u8-set! t (+ cc (if linux? 5 17)) 0)   ; VTIME
                     (if (fx< (c-tcsetattr 0 1 t) 0) jnil (make-jbuffer saved 128))))))]
        [(string=? op "restore")
         (when (and (pair? args) (jbuffer? (car args)) (or linux? macos?))
           (c-tcsetattr 0 1 (jbuffer-bytes (car args))))
         jnil]
        [(string=? op "read")
         (let ([b (make-bytevector 1 0)])
           (let loop ()
             (let ([n (c-read-byte 0 b)])
               (cond [(fx= n 1) (bytevector-u8-ref b 0)]
                     [(and (fx< n 0) (= 4 (last-errno))) (loop)]
                     [else jnil]))))]
        [(string=? op "cols")
         (if (not (or linux? macos?)) 80
             (let ([ws (make-bytevector 8 0)])
               (load-libc!)
               (if (and (fx= 0 (c-ioctl-winsize 1 (if linux? #x5413 #x40087468) ws))
                        (> (bytevector-u16-native-ref ws 2) 0))
                   (bytevector-u16-native-ref ws 2)
                   80)))]
        [(string=? op "signal")
         (when (or linux? macos?)
           (load-libc!)
           (c-kill (c-getpid) (if (and (pair? args) (jkw? (car args)) (string=? (jkw-name (car args)) "stop"))
                                  (if linux? 19 17) 2)))
         jnil]
        [else (jfail "janetc/tty: unknown operation ~a" ($describe op))])))
  ;; janet_ev_lasterr on Windows: FormatMessage's text for GetLastError().
  (define (win-last-error-string)
    (load-kernel32!)
    (let* ([code ((foreign-procedure "GetLastError" () unsigned-32))]
           [buf (make-bytevector 256 0)]
           [n ((foreign-procedure "FormatMessageA" (unsigned-32 uptr unsigned-32 unsigned-32 u8* unsigned-32 uptr) unsigned-32)
               (logor #x1000 #x200) 0 code 0 buf 256 0)])
      (let trim ([n n])
        (if (and (fx> n 0) (memv (bytevector-u8-ref buf (fx- n 1)) '(10 13 32 46)))
            (trim (fx- n 1))
            (let ([b (make-bytevector n)]) (bytevector-copy! buf 0 b 0 n) (bv->s b))))))
  (define (decode-watch-flags opts)
    (let-values ([(table what) (case (watch-backend)
                                 [(kqueue) (values kqueue-watch-flags "unknown bsd flag")]
                                 [(windows) (values windows-watch-flags "unknown windows filewatch flag")]
                                 [else (values linux-watch-flags "unknown linux flag")])])
      (fold-left (lambda (acc o)
                   (unless (jkw? o) (jfail "expected keyword, got ~a" ($describe o)))
                   (let ([e (assoc (jkw-name o) table)])
                     (unless e (jfail "~a ~a" what ($describe o)))
                     (logor acc (cdr e))))
                 0 opts)))
  (define (watcher-arg w) (unless (jwatcher? w) (jfail "bad slot #0, expected filewatch/watcher, got ~a" ($describe w))) w)
  (define (event-struct pairs)
    (apply $make-struct (apply append (map (lambda (p) (list ($kw (car p)) (cdr p))) pairs))))

  ;; kqueue. struct kevent (64-bit): uintptr_t ident @0; int16 filter @8; uint16 flags @10;
  ;; uint32 fflags @12; intptr_t data @16; void *udata @24 -- 32 bytes on macOS and OpenBSD,
  ;; FreeBSD 12+ appends uint64_t ext[4] (64 bytes). struct timespec: two 8-byte fields.
  (define kevent-size (if (string=? (jkw-name (os-name)) "freebsd") 64 32))
  (define evfilt-vnode -4)
  (define ev-add+enable+clear (logor #x1 #x4 #x20))
  (define (kevent-proc) (foreign-procedure "kevent" (int u8* int u8* int u8*) int))
  (define (kqueue-add w path fl)
    (let ([fd (let retry () (let ([fd ((foreign-procedure "open" (string int) int) (jnative path) 0)])
                              (if (and (fx< fd 0) (eqv? (last-errno) 4)) (retry) fd)))])
      (when (fx< fd 0) (jfail "failed to open: ~a" (last-errno-string)))
      (let ([kev (make-bytevector kevent-size 0)])
        (bytevector-u64-native-set! kev 0 fd)
        (bytevector-s16-native-set! kev 8 evfilt-vnode)
        (bytevector-u16-native-set! kev 10 ev-add+enable+clear)
        (bytevector-u32-native-set! kev 12 fl)
        (let ([st (let retry () (let ([st ((kevent-proc) (jwatcher-fd w) kev 1 (make-bytevector 0) 0 (make-bytevector 0))])
                                  (if (and (fx< st 0) (eqv? (last-errno) 4)) (retry) st)))])
          (when (fx< st 0)
            (let ([msg (last-errno-string)])
              ((foreign-procedure "close" (int) int) fd)
              (jfail "failed to listen: ~a" msg)))))
      (tset! (jwatcher-wds w) path fd)
      (tset! (jwatcher-wds w) fd path)))
  (define (kqueue-remove w path)
    (let ([wd (tref (jwatcher-wds w) path #f)])
      (unless (number? wd) (jfail "bad watch descriptor"))
      (when (fx< ((foreign-procedure "close" (int) int) wd) 0) (jfail "~a" (last-errno-string)))
      (tdelete! (jwatcher-wds w) path)
      (tdelete! (jwatcher-wds w) wd)))
  ;; The events of n kevents in bv, as the READ case of filewatch.c's kqueue callback. A
  ;; directory is told by the watched path (filewatch.c fstats the descriptor).
  (define (kqueue-events w bv n)
    (let loop ([i 0] [acc '()])
      (if (fx= i n) (reverse acc)
          (let* ([off (fx* i kevent-size)]
                 [ident (bytevector-u64-native-ref bv off)]
                 [fflags (bytevector-u32-native-ref bv (fx+ off 12))]
                 [path (tref (jwatcher-wds w) ident #f)])
            (jwatcher-cookie-set! w (logand (+ (jwatcher-cookie w) 6700417) #xffffffff))
            (if (not (string? path)) (loop (fx+ i 1) acc)
                (let* ([dir? (file-directory? (jnative path))]
                       [slash (let s ([k (fx- (string-length path) 1)]) (cond [(fx< k 1) #f] [(char=? (string-ref path k) #\/) k] [else (s (fx- k 1))]))]
                       [names (cond [dir? (list (cons "file-name" "") (cons "dir-name" path))]
                                    [slash (list (cons "dir-name" (substring path 0 slash))
                                                 (cons "file-name" (substring path (fx+ slash 1) (string-length path))))]
                                    [else (list (cons "dir-name" ".") (cons "file-name" path))])]
                       [evs (fold-left (lambda (acc e)
                                         (if (fx= 0 (logand fflags (cdr e))) acc
                                             (cons (event-struct (append (list (cons "wd" ident) (cons "wd-path" path)
                                                                               (cons "cookie" (jwatcher-cookie w)) (cons "type" ($kw (car e))))
                                                                         names))
                                                   acc)))
                                       acc (cdr kqueue-watch-flags))])
                  (loop (fx+ i 1) evs)))))))
  (define (kqueue-listen w)
    (let ([buf (make-bytevector (* 64 kevent-size))] [zero (make-bytevector 16 0)] [kev (kevent-proc)])
      ($ev/go
        (lambda ()
          (let loop ()
            (let ([n (await-poll (lambda ()
                                   (cond [(not (jwatcher-watching? w)) 'closed]
                                         [else (let ([n (kev (jwatcher-fd w) (make-bytevector 0) 0 buf 64 zero)])
                                                 (cond [(fx> n 0) n]
                                                       [(fx= n 0) #f]
                                                       [(eqv? (last-errno) 4) #f]
                                                       [else 'closed]))])))])
              (unless (eq? n 'closed)
                (for-each (lambda (ev) ($ev/give (jwatcher-chan w) ev)) (kqueue-events w buf n))
                (loop))))
          jnil))))

  ;; Windows. One record per watched directory. OVERLAPPED (x64): ULONG_PTR Internal @0,
  ;; InternalHigh @8; DWORD Offset @16, OffsetHigh @20; HANDLE hEvent @24 -- 32 bytes.
  ;; FILE_NOTIFY_INFORMATION: DWORD NextEntryOffset @0, Action @4, FileNameLength @8 (bytes);
  ;; WCHAR FileName[] @12. The buffer is malloc'd, so DWORD aligned and fixed in place while
  ;; the kernel writes to it.
  (define-record-type wwatch
    (fields path (mutable handle) ov buf flags (mutable pending?))
    (nongenerative janet-filewatch-windows))
  (define win-info-size (* 4096 4))
  (define win-invalid-handle #xFFFFFFFFFFFFFFFF)
  (define (win-read-changes! ww)
    (unless (fx= 0 ((foreign-procedure "ReadDirectoryChangesW" (uptr uptr unsigned-32 int unsigned-32 uptr uptr uptr) int)
                    (wwatch-handle ww) (wwatch-buf ww) win-info-size
                    (if (fx= 0 (logand (wwatch-flags ww) windows-watch-recursive)) 0 1)
                    (logand (wwatch-flags ww) (lognot windows-watch-recursive)) 0 (wwatch-ov ww) 0))
      (wwatch-pending?-set! ww #t))
    (unless (wwatch-pending? ww) (jfail "~a" (win-last-error-string))))
  (define (win-close-watch! ww)
    (let ([h (wwatch-handle ww)])
      (when h
        (wwatch-handle-set! ww #f)
        (when (wwatch-pending? ww)
          ;; Wait for the cancelled read, so the kernel is done with ov and buf before free.
          ((foreign-procedure "CancelIoEx" (uptr uptr) int) h (wwatch-ov ww))
          (let ([n (make-bytevector 4 0)])
            ((foreign-procedure "GetOverlappedResult" (uptr uptr u8* int) int) h (wwatch-ov ww) n 1))
          (wwatch-pending?-set! ww #f))
        ((foreign-procedure "CloseHandle" (uptr) int) (foreign-ref 'uptr (wwatch-ov ww) 24))
        ((foreign-procedure "CloseHandle" (uptr) int) h)
        (foreign-free (wwatch-ov ww))
        (foreign-free (wwatch-buf ww)))))
  (define (win-events ww n)
    (let loop ([off 0] [acc '()])
      (let* ([p (+ (wwatch-buf ww) off)]
             [next (foreign-ref 'unsigned-32 p 0)]
             [action (foreign-ref 'unsigned-32 p 4)]
             [len (foreign-ref 'unsigned-32 p 8)]
             [name (let ([b (make-bytevector len)])
                     (do ([i 0 (fx+ i 1)]) ((fx= i len)) (bytevector-u8-set! b i (foreign-ref 'unsigned-8 p (fx+ 12 i))))
                     (from-native (utf16->string b 'little)))]
             [ev (event-struct (list (cons "type" ($kw (vector-ref windows-watch-actions (if (< action 6) action 0))))
                                     (cons "file-name" name) (cons "dir-name" (wwatch-path ww))))])
        (if (or (fx= next 0) (> (+ off next) n)) (reverse (cons ev acc)) (loop (+ off next) (cons ev acc))))))
  ;; Named wrappers: Chez 10.3 at optimize-level 2 fails to fasl-write the library ("invalid
  ;; fasl object #<procedure>") when these foreign-procedure forms sit inline in the poll thunk.
  (define (win-overlapped-result h ov nb)
    ((foreign-procedure "GetOverlappedResult" (uptr uptr u8* int) int) h ov nb 0))
  (define (win-last-error) ((foreign-procedure "GetLastError" () unsigned-32)))
  (define (win-start-listening! w ww)
    (win-read-changes! ww)
    ($ev/go
      (lambda ()
        (let loop ()
          (let ([n (await-poll (lambda ()
                                 (cond [(not (wwatch-handle ww)) 'closed]
                                       [else (let ([nb (make-bytevector 4 0)])
                                               (if (fx= 0 (win-overlapped-result (wwatch-handle ww) (wwatch-ov ww) nb))
                                                   (if (eqv? (win-last-error) 996) #f 'failed)
                                                   (bytevector-u32-native-ref nb 0)))])))])
            (cond [(eq? n 'closed) (void)]
                  [(eq? n 'failed) (wwatch-pending?-set! ww #f) (win-close-watch! ww)
                                   (tdelete! (jwatcher-wds w) (wwatch-path ww))]
                  [(not (jwatcher-watching? w)) (wwatch-pending?-set! ww #f) (win-close-watch! ww)]
                  [else (wwatch-pending?-set! ww #f)
                        ;; 0 bytes: the buffer overflowed and the changes are lost.
                        (unless (eqv? n 0)
                          (for-each (lambda (ev) ($ev/give (jwatcher-chan w) ev)) (win-events ww n)))
                        (win-read-changes! ww)
                        (loop)])))
        jnil)))
  (define (win-add w path fl)
    (load-kernel32!)
    (let* ([wp (string->utf16 (string-append (jnative path) (string #\nul)) 'little)]
           [h ((foreign-procedure "CreateFileW" (u8* unsigned-32 unsigned-32 uptr unsigned-32 unsigned-32 uptr) uptr)
               wp (logor #x1 #x80000000) 7 0 3 (logor #x40000000 #x02000000) 0)])
      (when (eqv? h win-invalid-handle) (jfail "~a" (win-last-error-string)))
      (let ([ov (foreign-alloc 32)] [buf (foreign-alloc win-info-size)])
        (do ([i 0 (fx+ i 8)]) ((fx= i 32)) (foreign-set! 'uptr ov i 0))
        (foreign-set! 'uptr ov 24 ((foreign-procedure "CreateEventA" (uptr int int uptr) uptr) 0 0 0 0))
        (let ([ww (make-wwatch path h ov buf fl #f)])
          (tset! (jwatcher-wds w) path ww)
          (when (jwatcher-watching? w) (win-start-listening! w ww))))))
  (define (win-remove w path)
    (let ([ww (tref (jwatcher-wds w) path #f)])
      (unless ww (jfail "path ~a is not being watched" ($describe path)))
      (tdelete! (jwatcher-wds w) path)
      (win-close-watch! ww)))

  (define ($filewatch/new chan . flags)
    (sandbox-assert sb-fs-read)
    (chan-check 'filewatch/new chan)
    (let ([dflags (decode-watch-flags flags)])
      (filewatch-check-platform)
      (load-libc!)
      (case (watch-backend)
        [(inotify)
         (let ([fd ((foreign-procedure "inotify_init1" (int) int) (logor #x800 #x80000))])
           (when (fx< fd 0) (jfail "~a" (last-errno-string)))
           (make-jwatcher fd (new-table) chan dflags #f 0))]
        [(kqueue)
         (let ([fd ((foreign-procedure "kqueue" () int))])
           (when (fx< fd 0) (jfail "~a" (last-errno-string)))
           (make-jwatcher fd (new-table) chan dflags #f 0))]
        [else (make-jwatcher #f (new-table) chan dflags #f 0)])))
  (define ($filewatch/add w path . flags)
    (sandbox-assert sb-fs-read)
    (filewatch-check-platform)
    (watcher-arg w)
    (unless (string? path) (jfail "bad slot #1, expected string, got ~a" ($describe path)))
    (let ([fl (logor (jwatcher-default-flags w) (decode-watch-flags flags))])
      (case (watch-backend)
        [(inotify)
         (let* ([cp (c-string! (jnative path))]
                [wd ((foreign-procedure "inotify_add_watch" (int uptr unsigned-32) int) (jwatcher-fd w) cp fl)])
           (foreign-free cp)
           (when (fx< wd 0) (jfail "~a" (last-errno-string)))
           (tset! (jwatcher-wds w) path wd)
           (tset! (jwatcher-wds w) wd path))]
        [(kqueue) (kqueue-add w path fl)]
        [else (win-add w path fl)])
      w))
  (define ($filewatch/remove w path)
    (filewatch-check-platform)
    (watcher-arg w)
    (case (watch-backend)
      [(inotify)
       (let ([wd (tref (jwatcher-wds w) path #f)])
         (unless (number? wd) (jfail "bad watch descriptor"))
         (when (fx< ((foreign-procedure "inotify_rm_watch" (int int) int) (jwatcher-fd w) wd) 0)
           (jfail "~a" (last-errno-string))))]
      [(kqueue) (kqueue-remove w path)]
      [else (win-remove w path)])
    w)
  ;; One struct per inotify_event (int wd; uint32 mask, cookie, len; char name[len]).
  (define (watcher-events w bv n)
    (let loop ([i 0] [acc '()])
      (if (fx> (fx+ i 16) n) (reverse acc)
          (let* ([wd (bytevector-s32-native-ref bv i)] [mask (bytevector-u32-native-ref bv (fx+ i 4))]
                 [cookie (bytevector-u32-native-ref bv (fx+ i 8))] [len (bytevector-u32-native-ref bv (fx+ i 12))]
                 [name (and (> len 0)
                            (let ([end (let z ([j (fx+ i 16)]) (if (or (fx= j (fx+ i 16 len)) (fx= 0 (bytevector-u8-ref bv j))) j (z (fx+ j 1))))])
                              (let ([s (make-string (fx- end (fx+ i 16)))])
                                (do ([j (fx+ i 16) (fx+ j 1)]) ((fx= j end) s) (string-set! s (fx- j (fx+ i 16)) (integer->char (bytevector-u8-ref bv j)))))))]
                 [path (tref (jwatcher-wds w) wd jnil)]
                 [t (new-table)])
            (define (put! k v) (unless (eq? v jnil) (tset! t ($kw k) v)))
            (put! "wd" wd)
            (put! "wd-path" path)
            (if name
                (begin (put! "dir-name" path) (put! "file-name" name))
                ;; A file watched directly: split its path into dirname and basename.
                (let ([slash (and (string? path) (let s ([k (fx- (string-length path) 1)]) (cond [(fx< k 1) #f] [(char=? (string-ref path k) #\/) k] [else (s (fx- k 1))])))])
                  (if slash
                      (begin (put! "dir-name" (substring path 0 slash)) (put! "file-name" (substring path (fx+ slash 1) (string-length path))))
                      (put! "dir-name" path))))
            (put! "cookie" cookie)
            (for-each (lambda (e) (when (= (logand mask (cdr e)) (cdr e)) (put! "type" ($kw (car e))))) linux-watch-flags)
            (loop (fx+ i 16 len) (cons (dict->struct t) acc))))))
  (define (inotify-listen w)
    (let ([buf (make-bytevector 4096)] [rd (foreign-procedure "read" (int u8* size_t) ssize_t)])
      ($ev/go
        (lambda ()
          (let loop ()
            (let ([n (await-poll (lambda ()
                                   (cond [(not (jwatcher-watching? w)) 'closed]
                                         [else (let ([n (rd (jwatcher-fd w) buf (bytevector-length buf))])
                                                 (cond [(fx>= n 0) n]
                                                       [(memv (last-errno) '(4 11)) #f]
                                                       [else 'closed]))])))])
              (unless (eq? n 'closed)
                (for-each (lambda (ev) ($ev/give (jwatcher-chan w) ev)) (watcher-events w buf n))
                (loop))))
          jnil))))
  (define ($filewatch/listen w)
    (filewatch-check-platform)
    (watcher-arg w)
    (when (jwatcher-watching? w) (jfail "already watching"))
    (jwatcher-watching?-set! w #t)
    (case (watch-backend)
      [(inotify) (inotify-listen w)]
      [(kqueue) (kqueue-listen w)]
      [else (for-each (lambda (ww) (win-start-listening! w ww))
                      (filter wwatch? (dict-values (jwatcher-wds w))))])
    jnil)
  (define ($filewatch/unlisten w)
    (filewatch-check-platform)
    (watcher-arg w)
    (when (jwatcher-watching? w)
      (jwatcher-watching?-set! w #f)
      (case (watch-backend)
        [(windows)
         (for-each (lambda (ww) (when (wwatch? ww) (win-close-watch! ww))) (dict-values (jwatcher-wds w)))
         (dict-clear! (jwatcher-wds w))]
        [else
         ((foreign-procedure "close" (int) int) (jwatcher-fd w))
         ;; As janet_stream_close: the handle becomes -1, so later calls fail with EBADF.
         (jwatcher-fd-set! w -1)]))
    jnil)

  (define (symbol-char? c) (parser-symbol-char? (char->integer c)))

  ;; The reader of whole sources. Its own messages say only that a source is malformed: the caller
  ;; takes Janet's text and place for them from the parser (parse-error-place).
  ;; done, when given, is a box that holds the forms read so far, newest first.
  (define (janet-read src name fail-with . done)
    (let ([n (string-length src)] [pos 0] [line 1] [col 0])
      (define (fail msg) (fail-with (format "~a:~a: ~a" name line msg)))
      (define (peek) (if (< pos n) (string-ref src pos) #f))
      (define (next!)
        (let ([c (string-ref src pos)])
          (set! pos (+ pos 1))
          (if (char=? c #\newline) (begin (set! line (+ line 1)) (set! col 0)) (set! col (+ col 1)))
          c))
      ;; A tuple records where its opening bracket is (parse.c: line, and column counted
      ;; from 1), for tuple/sourcemap; but the empty one, which is one object in Chez.
      (define (mapped l c t)
        (with-mutex tuple-maps-lock (hashtable-set! tuple-maps t (cons l c)))
        t)
      (define (skip-ws!)
        (let ([c (peek)])
          (cond [(not c) (void)]
                [(parser-whitespace? (char->integer c)) (next!) (skip-ws!)]
                [(char=? c #\#) (let loop () (let ([c (peek)]) (when (and c (not (char=? c #\newline))) (next!) (loop)))) (skip-ws!)]
                [else (void)])))
      (define (read-seq close)
        (let loop ([acc '()])
          (skip-ws!)
          (let ([c (peek)])
            (cond [(not c) (fail (format "unterminated form, expected ~a" close))]
                  [(char=? c close) (next!) (reverse acc)]
                  [else (loop (cons (read-form) acc))]))))
      (define (read-string-lit)
        (let ([out (open-output-string)])
          (let loop ()
            (let ([c (if (< pos n) (next!) (fail "unterminated string"))])
              (cond [(char=? c #\") (get-output-string out)]
                    [(char=? c #\\)
                     (let ([e (if (< pos n) (next!) (fail "unterminated string"))])
                       (case e
                         [(#\n) (write-char #\newline out)] [(#\t) (write-char #\tab out)]
                         [(#\r) (write-char #\return out)] [(#\0) (write-char #\nul out)]
                         [(#\e) (write-char (integer->char 27) out)] [(#\f) (write-char (integer->char 12) out)]
                         [(#\v) (write-char (integer->char 11) out)] [(#\a) (write-char (integer->char 7) out)]
                         [(#\b) (write-char (integer->char 8) out)] [(#\z) (write-char #\nul out)]
                         [(#\') (write-char #\' out)] [(#\?) (write-char #\? out)]
                         [(#\") (write-char #\" out)] [(#\\) (write-char #\\ out)]
                         [(#\x) (write-char (integer->char (hex-digits 2)) out)]
                         ;; \u and \U name a code point; the string holds its UTF-8 bytes.
                         [(#\u) (codepoint! (hex-digits 4) out)]
                         [(#\U) (codepoint! (hex-digits 6) out)]
                         [else (fail (format "bad escape \\~a" e))])
                       (loop))]
                    [else (write-char c out) (loop)])))))
      (define (hex-digits k)
        (let loop ([k k] [v 0])
          (if (= k 0)
              v
              (let ([d (if (< pos n) (to-hex (char->integer (next!))) -1)])
                (if (< d 0) (fail "bad hex escape") (loop (- k 1) (+ (* v 16) d)))))))
      (define (codepoint! cp out)
        (when (> cp #x10ffff) (fail "bad code point"))
        (for-each (lambda (b) (write-char (integer->char b) out)) (codepoint-bytes cp)))
      ;; `...` long strings: the opening run of backticks must be matched exactly. As parse.c's
      ;; stringend, the body is reindented by the opening backtick's column when every line holds
      ;; only spaces up to that column, then one leading and one trailing EOL are dropped.
      (define (read-long-string)
        (let* ([col (let loop ([i (- pos 1)]) (if (or (< i 0) (memv (string-ref src i) '(#\newline #\return))) (- pos i 1) (loop (- i 1))))]
               [ticks (let loop ([k 0]) (if (eqv? (peek) #\`) (begin (next!) (loop (+ k 1))) k))])
          (let ([delim (make-string ticks #\`)] [start pos])
            (let loop ()
              (cond [(> (+ pos ticks) n) (fail "unterminated long string")]
                    [(string=? (substring src pos (+ pos ticks)) delim)
                     (let ([s (substring src start pos)])
                       (do ([i 0 (+ i 1)]) ((= i ticks)) (next!))
                       (long-string-post s col))]
                    [else (next!) (loop)])))))
      (define (read-token)
        (let ([start pos])
          (let loop () (let ([c (peek)]) (when (and c (symbol-char? c)) (next!) (loop))))
          (substring src start pos)))
      (define (utf8? tok)
        (let ([k (string-length tok)])
          (or (let ascii? ([i 0]) (or (fx= i k) (and (char<? (string-ref tok i) #\x80) (ascii? (fx+ i 1)))))
              (valid-utf8? (s->bv tok) 0 k))))
      ;; parse.c tokenchar: only a token that starts so is scanned as a number.
      (define (number-start? tok)
        (and (fx> (string-length tok) 0)
             (let ([c (string-ref tok 0)]) (or (char<=? #\0 c #\9) (memv c '(#\- #\+ #\.))))))
      (define (parse-atom tok)
        (cond
          [(string=? tok "true") #t]
          [(string=? tok "false") #f]
          [(string=? tok "nil") jnil]
          [(and (> (string-length tok) 0) (char=? (string-ref tok 0) #\:) (utf8? tok))
           ($kw (substring tok 1 (string-length tok)))]
          [(and (number-start? tok) (parse-number tok))]
          [(and (fx> (string-length tok) 0) (char<=? #\0 (string-ref tok 0) #\9)) (fail "symbol literal cannot start with a digit")]
          [(utf8? tok) (string->symbol tok)]
          [else (fail "bad symbol")]))
      ;; janet_scan_numeric: a :s, :u or :n suffix reads an int/s64, an int/u64 or a number.
      (define (parse-number tok)
        (let ([n (string-length tok)])
          (if (and (>= n 2) (char=? (string-ref tok (- n 2)) #\:))
              (let ([body (substring tok 0 (- n 2))])
                (case (string-ref tok (- n 1))
                  [(#\n) (janet-scan-number body)]
                  [(#\s) (let ([v (scan-int 's64 body)]) (and v (make-jint 's64 v)))]
                  [(#\u) (let ([v (scan-int 'u64 body)]) (and v (make-jint 'u64 v)))]
                  [else #f]))
              (janet-scan-number tok))))
      ;; 'x and the like are tuples too, at their mark.
      (define (prefixed tag) (let* ([l line] [c (+ col 1)]) (next!) (mapped l c (list tag (read-form)))))
      (define (dict make items)
        (when (odd? (length items)) (fail "struct/table literal needs an even number of forms"))
        (apply make items))
      (define (read-form)
        (skip-ws!)
        (let ([c (peek)])
          (cond
            [(not c) (fail "unexpected end of input")]
            [(char=? c #\() (next!) (let* ([l line] [c col]) (let ([s (read-seq #\))]) (if (null? s) (vector) (mapped l c s))))]
            [(char=? c #\[) (next!) (let* ([l line] [c col]) (let ([v (apply $tuple/brackets (read-seq #\]))]) (if (fx= (vector-length v) 0) v (mapped l c v))))]
            [(char=? c #\{) (next!) (dict $make-struct (read-seq #\}))]
            [(char=? c #\") (next!) (read-string-lit)]
            [(char=? c #\`) (read-long-string)]
            [(char=? c #\') (prefixed 'quote)]
            [(char=? c #\~) (prefixed 'quasiquote)]
            [(char=? c #\,) (prefixed 'unquote)]
            [(char=? c #\;) (prefixed 'splice)]
            [(char=? c #\|) (prefixed 'short-fn)]
            [(char=? c #\@)
             (next!)
             (let ([d (peek)])
               (case d
                 [(#\[) (next!) (list->jarray (read-seq #\]))]
                 [(#\() (next!) (list->jarray (read-seq #\)))]
                 [(#\{) (next!) (dict $make-table (read-seq #\}))]
                 [(#\") (next!) (string->jbuffer (read-string-lit))]
                 [(#\`) (string->jbuffer (read-long-string))]
                 [else (set! pos (- pos 1)) (parse-atom (read-token))]))]
            [(memv c '(#\) #\] #\})) (fail (format "unexpected ~a" c))]
            [(symbol-char? c) (parse-atom (read-token))]
            [else (fail (format "unexpected character ~s" c))])))
      (let loop ([acc '()])
        (skip-ws!)
        (when (pair? done) (set-box! (car done) acc))
        (if (peek)
            ;; The token of a leading @ starts at the character after it (parse.c, atsign).
            (let* ([at? (char=? (peek) #\@)]
                   [eol? (and at? (< (+ pos 1) n) (char=? (string-ref src (+ pos 1)) #\newline))]
                   [l (if eol? (+ line 1) line)] [c (cond [eol? 0] [at? (+ col 2)] [else (+ col 1)])] [x (read-form)])
              (loop (cons (if (or (null? done) (and (pair? x) (hashtable-ref tuple-maps x #f))) x (list '|janetc at| (cons l c) x)) acc)))
            (reverse acc)))))


  ;; ---- marshal / unmarshal: a port of marsh.c ------------------------------------
  ;; The byte format is Janet's: the same lead bytes (LB_REAL = 200 ... LB_ARRAY_WEAK = 232),
  ;; the same 1/2/5-byte integer encoding, reals as 8 little-endian IEEE bytes (marsh.c swaps
  ;; on big-endian hosts, so the wire order is little-endian everywhere), and the same
  ;; reference numbering (strings, reals, buffers, arrays and tables when first seen; tuples
  ;; and structs after their contents), so bytes written here unmarshal in Janet and back.
  ;; Two differences: table and struct entries come out in this runtime's hash order, not
  ;; Janet's (the decoded value is the same); core functions travel by name through a
  ;; reverse-lookup table, closures as Janet bytecode compiled from their recorded source
  ;; forms (see closure-parts), and fibers (and closures with no compilable source) by
  ;; identity within one program image (see live-objects). Abstract types: core/channel uses
  ;; Janet's layout; core/peg is written as peg.c peg_marshal writes it (see peg->bytecode)
  ;; and read back through peg_unmarshal's verification (see peg-verify).
  (define LB-REAL 200) (define LB-NIL 201) (define LB-FALSE 202) (define LB-TRUE 203)
  (define LB-FIBER 204) (define LB-INTEGER 205) (define LB-STRING 206) (define LB-SYMBOL 207)
  (define LB-KEYWORD 208) (define LB-ARRAY 209) (define LB-TUPLE 210) (define LB-TABLE 211)
  (define LB-TABLE-PROTO 212) (define LB-STRUCT 213) (define LB-BUFFER 214) (define LB-FUNCTION 215)
  (define LB-REGISTRY 216) (define LB-ABSTRACT 217) (define LB-REFERENCE 218)
  (define LB-STRUCT-PROTO 223) (define LB-TABLE-WEAKK 226) (define LB-TABLE-WEAKV 227)
  (define LB-TABLE-WEAKKV 228) (define LB-TABLE-WEAKK-PROTO 229) (define LB-TABLE-WEAKV-PROTO 230)
  (define LB-TABLE-WEAKKV-PROTO 231) (define LB-ARRAY-WEAK 232)
  ;; Janet PEG bytecode (peg.c). marshal writes a core/peg as Janet does: the bytecode length,
  ;; the constant count, the bytecode words and the constants, with the bytecode produced by
  ;; this port of peg_compile1. unmarshal checks the bytecode (as peg_unmarshal verifies it)
  ;; and turns it back into a pattern: a grammar with one rule per instruction it reaches,
  ;; and keywords :tagN for the capture tags.
  (define peg-op-names
    '#(literal nchar notnchar range set look choice sequence if if-not not between gettag
       capture position argument constant accumulate group replace matchtime error drop
       backmatch to thru lenprefix readint line column unref capture-num sub til split nth
       only-tags matchsplice debug))
  (define (peg-op x) (let loop ([i 0]) (if (eq? (vector-ref peg-op-names i) x) i (loop (fx+ i 1)))))
  (define (peg->bytecode pat defaults)   ; pat has been through peg-compile, which reports its errors and gives defaults
    (define (pfail fmt . args) (apply jfail (string-append "peg: " fmt) args))
    (let ([bc (make-vector 16 0)] [n 0] [consts '()] [nconst 0]
          [tags (new-table)] [nexttag 1] [depth 1024]
          [root (cons (new-table) #f)])
      (define (push! w)
        (when (fx= n (vector-length bc))
          (let ([v (make-vector (fx* 2 n) 0)]) (do ([i 0 (fx+ i 1)]) ((fx= i n)) (vector-set! v i (vector-ref bc i))) (set! bc v)))
        (vector-set! bc n (bitwise-and w #xffffffff)) (set! n (fx+ n 1)))
      (define (reserve k) (let ([i n]) (do ([j 0 (fx+ j 1)]) ((fx= j k) i) (push! 0))))
      (define (emit! i op . args)
        (vector-set! bc i (peg-op op))
        (let loop ([j (fx+ i 1)] [as args])
          (unless (null? as) (vector-set! bc j (bitwise-and (car as) #xffffffff)) (loop (fx+ j 1) (cdr as)))))
      (define (const! c) (let ([i nconst]) (set! consts (cons c consts)) (set! nconst (fx+ i 1)) i))
      (define (tag! t)
        (unless (jkw? t) (pfail "expected keyword for capture tag, got ~a" ($describe t)))
        (or (tref tags t #f)
            (let ([k nexttag])
              (when (fx> k 255) (pfail "too many tags - up to 255 tags are supported per peg"))
              (set! nexttag (fx+ k 1)) (tset! tags t k) k)))
      (define (int x)
        (cond [(fixnum? x) x]
              [(and (flonum? x) (flinteger? x) (fl<= -2147483648.0 x 2147483647.0)) (exact x)]
              [else (pfail "expected integer, got ~a" ($describe x))]))
      (define (nat x) (let ([i (int x)]) (when (< i 0) (pfail "expected non-negative integer, got ~a" ($describe x))) i))
      (define (arity a lo hi)
        (let ([k (length a)])
          (unless (and (fx<= lo k) (or (fx< hi 0) (fx<= k hi)))
            (pfail "arity mismatch, expected ~a to ~a arguments, got ~a" lo hi k))))
      (define (opt-tag a k) (if (fx> (length a) k) (tag! (list-ref a k)) 0))
      (define (range-of s)
        (unless (and (string? s) (fx= (string-length s) 2)) (pfail "expected string of length 2 for range"))
        (values (char->integer (string-ref s 0)) (char->integer (string-ref s 1))))
      (define (bitmap! i chars)
        (let ([bm (make-vector 8 0)])
          (for-each (lambda (c) (let ([w (fxsra c 5)]) (vector-set! bm w (bitwise-ior (vector-ref bm w) (bitwise-arithmetic-shift-left 1 (fxand c 31)))))) chars)
          (apply emit! i 'set (vector->list bm))))
      (define (bytes! bv)
        (let ([len (bytevector-length bv)])
          (push! (peg-op 'literal)) (push! len)
          (do ([k 0 (fx+ k 4)]) ((fx>= k len))
            (push! (let loop ([j 3] [w 0])
                     (if (fx< j 0) w
                         (loop (fx- j 1) (bitwise-ior (bitwise-arithmetic-shift-left w 8)
                                                      (if (fx< (fx+ k j) len) (bytevector-u8-ref bv (fx+ k j)) 0)))))))))
      (define (lookup-chain g k)
        (let loop ([g g]) (cond [(not g) #f] [(tref (car g) k #f) => (lambda (v) (cons v g))] [else (loop (cdr g))])))
      (define (grammar-of tab g)
        (let ([h (new-table)])
          (dict-each tab (lambda (k v) (when (jkw? k) (tset! h k v))))
          (cons h g)))
      (define (spec h a g)
        (define (sub x) (c1 x g))
        (define (variadic op)
          (let ([i n] [k (length a)])
            (push! (peg-op op)) (push! k) (reserve k)
            (let loop ([j 0] [a a]) (unless (null? a) (let ([r (sub (car a))]) (vector-set! bc (fx+ i 2 j) r)) (loop (fx+ j 1) (cdr a))))))
        (define (onerule op) (arity a 1 1) (let ([r (reserve 2)]) (emit! r op (sub (car a)))))
        (define (cap1 op) (arity a 1 2) (let* ([r (reserve 3)] [t (opt-tag a 1)]) (emit! r op (sub (car a)) t)))
        (define (branch op) (arity a 2 2) (let* ([r (reserve 3)] [x (sub (car a))] [y (sub (cadr a))]) (emit! r op x y)))
        (define (between lo hi x) (let* ([r (reserve 4)] [lo (lo)] [hi (hi)] [s (sub x)]) (emit! r 'between lo hi s)))
        (define (tag1 op) (arity a 0 1) (let ([r (reserve 2)]) (emit! r op (opt-tag a 0))))
        (define (matchtime op)
          (arity a 2 3)
          (let* ([r (reserve 4)] [s (sub (car a))] [t (opt-tag a 2)] [ci (const! (cadr a))]) (emit! r op s ci t)))
        (define (readint mask)
          (arity a 1 2)
          (let* ([r (reserve 3)] [t (opt-tag a 1)] [w (nat (car a))])
            (when (fx> w 8) (pfail "width must be between 0 and 8, got ~a" w))
            (emit! r 'readint (fxior mask w) t)))
        (case h
          [(range)
           (arity a 1 -1)
           (if (fx= (length a) 1)
               (let ([r (reserve 2)]) (let-values ([(lo hi) (range-of (car a))]) (emit! r 'range (fxior lo (fxsll hi 16)))))
               (let ([r (reserve 9)])
                 (bitmap! r (apply append (map (lambda (s) (let-values ([(lo hi) (range-of s)]) (iota* lo hi))) a)))))]
          [(set) (arity a 1 1) (let ([r (reserve 9)]) (bitmap! r (map char->integer (string->list (car a)))))]
          [(look >)
           (arity a 1 2)
           (let* ([r (reserve 3)] [two? (fx= (length a) 2)] [off (if two? (int (car a)) 0)] [s (sub (if two? (cadr a) (car a)))])
             (emit! r 'look off s))]
          [(choice +) (variadic 'choice)]
          [(sequence *) (variadic 'sequence)]
          [(if) (branch 'if)] [(if-not) (branch 'if-not)] [(lenprefix) (branch 'lenprefix)]
          [(between) (arity a 3 3) (between (lambda () (nat (car a))) (lambda () (nat (cadr a))) (caddr a))]
          [(some any) (arity a 1 1) (between (lambda () (if (eq? h 'some) 1 0)) (lambda () #xffffffff) (car a))]
          [(at-least) (arity a 2 2) (between (lambda () (nat (car a))) (lambda () #xffffffff) (cadr a))]
          [(at-most) (arity a 2 2) (between (lambda () 0) (lambda () (nat (car a))) (cadr a))]
          [(opt ?) (arity a 1 1) (between (lambda () 0) (lambda () 1) (car a))]
          [(repeat) (arity a 2 2) (between (lambda () (nat (car a))) (lambda () (nat (car a))) (cadr a))]
          [(not !) (onerule 'not)]
          [(error)
           (if (null? a) (let ([r (reserve 2)]) (emit! r 'error (sub 0))) (onerule 'error))]
          [(to) (onerule 'to)] [(thru) (onerule 'thru)] [(drop) (onerule 'drop)] [(only-tags) (onerule 'only-tags)]
          [(capture <- quote) (cap1 'capture)] [(accumulate %) (cap1 'accumulate)]
          [(group) (cap1 'group)] [(unref) (cap1 'unref)]
          [(nth)
           (arity a 2 3)
           (let* ([r (reserve 4)] [k (nat (car a))] [s (sub (cadr a))] [t (opt-tag a 2)]) (emit! r 'nth k s t))]
          [(number)
           (arity a 1 3)
           (let* ([r (reserve 4)]
                  [base (if (and (fx>= (length a) 2) (not (eq? (cadr a) jnil))) (int (cadr a)) 0)]
                  [t (opt-tag a 2)] [s (sub (car a))])
             (emit! r 'capture-num s base t))]
          [(backref ->)
           (arity a 1 2)
           (let* ([r (reserve 3)] [s (tag! (car a))] [t (opt-tag a 1)]) (emit! r 'gettag s t))]
          [(position $) (tag1 'position)] [(line) (tag1 'line)] [(column) (tag1 'column)]
          [(backmatch) (tag1 'backmatch)]
          [(argument)
           (arity a 1 2)
           (let* ([r (reserve 3)] [t (opt-tag a 1)] [k (nat (car a))]) (emit! r 'argument k t))]
          [(constant)
           (arity a 1 2)
           (let* ([r (reserve 3)] [t (opt-tag a 1)] [ci (const! (car a))]) (emit! r 'constant ci t))]
          [(debug ??) (arity a 0 0) (emit! (reserve 1) 'debug)]
          [(replace /)
           (arity a 2 3)
           (let* ([r (reserve 4)] [s (sub (car a))] [ci (const! (cadr a))] [t (opt-tag a 2)]) (emit! r 'replace s ci t))]
          [(cmt) (matchtime 'matchtime)] [(cms) (matchtime 'matchsplice)]
          [(sub) (branch 'sub)] [(til) (branch 'til)] [(split) (branch 'split)]
          [(uint) (readint 0)] [(int) (readint #x10)] [(uint-be) (readint #x20)] [(int-be) (readint #x30)]
          [else (pfail "unknown special ~a" h)]))
      (define (c1 peg g)
        (let resolve ([peg peg] [g g] [k 1024])
          (cond
            [(fx= k 0) (pfail "reference chain too deep")]
            [(jkw? peg)
             (let ([found (lookup-chain g peg)])
               (if found
                   (resolve (car found) (cdr found) (fx- k 1))
                   (resolve (cdr (assq peg defaults)) g (fx- k 1))))]
            [else
             (let* ([tuple? (or (pair? peg) (vector? peg) (null? peg))]
                    [cached (if tuple? (tref (car g) peg #f) (let ([f (lookup-chain g peg)]) (and f (car f))))])
               (if (fixnum? cached)
                   cached
                   (begin
                     (when (fx= depth 0) (pfail "peg grammar recursed too deeply"))
                     (set! depth (fx- depth 1))
                     (let ([rule n])
                       (unless (struct? peg)
                         (tset! (car (if tuple? g (let up ([g g]) (if (cdr g) (up (cdr g)) g)))) peg rule))
                       (let ([rule
                              (cond
                                [(eq? peg #t) (emit! (reserve 2) 'nchar 0) rule]
                                [(eq? peg #f) (emit! (reserve 2) 'notnchar 0) rule]
                                [(number? peg)
                                 (let ([i (int peg)] [r (reserve 2)])
                                   (cond [(fx>= i 0) (emit! r 'nchar i)]
                                         [(= i -2147483648) (emit! r 'nchar 0)]
                                         [else (emit! r 'notnchar (- i))])
                                   rule)]
                                [(string? peg) (bytes! (s->bv peg)) rule]
                                [(jbuffer? peg)
                                 (let ([bv (make-bytevector (jbuffer-len peg))])
                                   (bytevector-copy! (jbuffer-bytes peg) 0 bv 0 (jbuffer-len peg)) (bytes! bv) rule)]
                                [(jdict? peg)
                                 (let* ([g2 (grammar-of peg g)] [main (tref (car g2) ($kw "main") #f)])
                                   (unless main (pfail "grammar requires :main rule"))
                                   (c1 main g2))]
                                [tuple?
                                 (let ([t (if (vector? peg) (vector->list peg) peg)])
                                   (when (null? t) (pfail "tuple in grammar must have non-zero length"))
                                   (cond [(or (fixnum? (car t)) (and (flonum? (car t)) (flinteger? (car t))))
                                          (spec 'repeat t g)]
                                         [(symbol? (car t)) (spec (car t) (cdr t) g)]
                                         [else (pfail "expected grammar command, found ~a" ($describe (car t)))])
                                   rule)]
                                [else (pfail "unexpected peg source")])])
                         (set! depth (fx+ depth 1))
                         rule)))))])))
      (c1 pat root)
      (values (let ([v (make-vector n)]) (do ([i 0 (fx+ i 1)]) ((fx= i n) v) (vector-set! v i (vector-ref bc i))))
              (reverse consts))))
  (define (iota* lo hi) (if (fx> lo hi) '() (cons lo (iota* (fx+ lo 1) hi))))
  ;; peg_unmarshal's checks, then the pattern the bytecode stands for.
;; peg_unmarshal's linear verification, word for word: every instruction in a main position,
  ;; every referenced index an instruction start, sizes in bounds. Like peg.c it compares the
  ;; whole readint word (width | endianness << 5 | signedness << 6) against the maximum width,
  ;; so Janet rejects its own marshalled signed or big-endian readint rules; so does this.
  (define (peg-verify bc blen clen bad)
    (let ([flags (make-bytevector blen 0)])
      (define (w i) (bitwise-and (vector-ref bc i) #xffffffff))
      (define (refd! x) (unless (< x blen) (bad)) (bytevector-u8-set! flags x (fxior 1 (bytevector-u8-ref flags x))))
      (define (step i)
        (bytevector-u8-set! flags i (fxior 2 (bytevector-u8-ref flags i)))
        (let ([op (w i)])
            (define (ovf n) (when (or (> n blen) (> i (- blen n))) (bad)))
            (define (r k) (w (+ i k)))
            (define (name) (and (< op (vector-length peg-op-names)) (vector-ref peg-op-names op)))
            (define (loop j) j)
            (case (name)
              [(literal) (ovf 2) (loop (+ i 2 (bitwise-arithmetic-shift-right (+ (r 1) 3) 2)))]
              [(debug) (loop (+ i 1))]
              [(nchar notnchar range position line column backmatch) (loop (+ i 2))]
              [(set) (loop (+ i 9))]
              [(look) (ovf 3) (refd! (r 2)) (loop (+ i 3))]
              [(choice sequence)
               (ovf 2)
               (let ([len (r 1)])
                 (when (> len (- #xffffffff 2)) (bad))
                 (ovf (+ 2 len))
                 (do ([j 0 (+ j 1)]) ((= j len)) (refd! (r (+ 2 j))))
                 (loop (+ i 2 len)))]
              [(if if-not lenprefix sub til split) (ovf 3) (refd! (r 1)) (refd! (r 2)) (loop (+ i 3))]
              [(between) (ovf 4) (refd! (r 3)) (loop (+ i 4))]
              [(argument) (ovf 3) (when (> (r 1) #x7fffffff) (bad)) (loop (+ i 3))]
              [(gettag) (loop (+ i 3))]
              [(constant) (ovf 3) (unless (< (r 1) clen) (bad)) (loop (+ i 3))]
              [(capture-num) (ovf 4) (refd! (r 1)) (loop (+ i 4))]
              [(accumulate group capture unref) (ovf 3) (refd! (r 1)) (loop (+ i 3))]
              [(replace matchtime matchsplice) (ovf 4) (unless (< (r 1) blen) (bad)) (unless (< (r 2) clen) (bad)) (refd! (r 1)) (loop (+ i 4))]
              [(error drop only-tags not to thru) (ovf 2) (refd! (r 1)) (loop (+ i 2))]
              [(readint) (ovf 3) (when (> (r 1) 8) (bad)) (loop (+ i 3))]
              [(nth) (ovf 4) (refd! (r 2)) (loop (+ i 4))]
              [else (bad)])))
      (let ([end (let loop ([i 0]) (if (>= i blen) i (loop (step i))))])
        (unless (= end blen) (bad))
        (do ([k 0 (fx+ k 1)]) ((fx= k blen)) (when (fx= (bytevector-u8-ref flags k) 1) (bad))))))
  (define (bytecode->peg bc consts)
    (let* ([blen (vector-length bc)] [clen (length consts)] [g (new-table)] [memo (make-eqv-hashtable)])
      (define (bad) (jfail "invalid peg bytecode"))
      (define (ref i)
        (unless (and (>= i 0) (< i blen)) (bad))
        (or (hashtable-ref memo i #f)
            (let ([kw ($kw (string-append "r" (number->string i)))])
              (hashtable-set! memo i kw)
              (tset! g kw (decode i))
              kw)))
      (define (decode i)
        (define (w j) (unless (< (+ i j) blen) (bad)) (bitwise-and (vector-ref bc (+ i j)) #xffffffff))
        (define (nat j) (let ([x (w j)]) (when (> x #x7fffffff) (bad)) x))
        (define (tag j) (let ([t (w j)]) (if (eqv? t 0) '() (list ($kw (string-append "tag" (number->string t)))))))
        (define (const j) (let ([k (w j)]) (unless (< k clen) (bad)) (list-ref consts k)))
        (let ([op (w 0)])
          (unless (< op (vector-length peg-op-names)) (bad))
          (case (vector-ref peg-op-names op)
            [(literal)
             (let ([len (w 1)])
               (unless (<= (+ i 2 (fxsra (+ len 3) 2)) blen) (bad))
               (let ([s (make-string len)])
                 (do ([k 0 (fx+ k 1)]) ((fx= k len) s)
                   (string-set! s k (integer->char (fxand (bitwise-arithmetic-shift-right (w (fx+ 2 (fxsra k 2))) (fx* 8 (fxand k 3))) #xff))))))]
            [(nchar) (nat 1)]
            [(notnchar) (let ([k (nat 1)]) (if (eqv? k 0) #f (- k)))]
            [(range)
             (let* ([x (w 1)] [lo (fxand x #xffff)] [hi (bitwise-arithmetic-shift-right x 16)])
               (unless (and (<= hi 255) (<= lo hi)) (bad))
               (list 'range (string (integer->char lo) (integer->char hi))))]
            [(set)
             (list 'set (list->string
                          (let loop ([c 255] [acc '()])
                            (if (fx< c 0) acc
                                (loop (fx- c 1) (if (bitwise-bit-set? (w (fx+ 1 (fxsra c 5))) (fxand c 31)) (cons (integer->char c) acc) acc))))))]
            [(look) (list 'look (let ([x (w 1)]) (if (> x #x7fffffff) (- x #x100000000) x)) (ref (w 2)))]
            [(choice sequence)
             (let ([k (w 1)])
               (unless (<= (+ i 2 k) blen) (bad))
               (cons (if (fx= op (peg-op 'choice)) '+ '*) (let loop ([j 0]) (if (= j k) '() (cons (ref (w (+ 2 j))) (loop (+ j 1)))))))]
            [(if if-not lenprefix sub til split) (list (vector-ref peg-op-names op) (ref (w 1)) (ref (w 2)))]
            [(not error drop to thru only-tags) (list (vector-ref peg-op-names op) (ref (w 1)))]
            [(between)
             (let ([lo (nat 1)] [hi (w 2)] [r (ref (w 3))])
               (cond [(= hi #xffffffff) (list 'at-least lo r)]
                     [(> hi #x7fffffff) (bad)]
                     [else (list 'between lo hi r)]))]
            [(gettag) (cons* 'backref (car (tag 1)) (tag 2))]
            [(capture accumulate group unref) (cons* (vector-ref peg-op-names op) (ref (w 1)) (tag 2))]
            [(position line column backmatch) (cons (vector-ref peg-op-names op) (tag 1))]
            [(argument) (cons* 'argument (nat 1) (tag 2))]
            [(constant) (cons* 'constant (const 1) (tag 2))]
            [(replace) (cons* 'replace (ref (w 1)) (const 2) (tag 3))]
            [(matchtime matchsplice) (cons* (if (fx= op (peg-op 'matchtime)) 'cmt 'cms) (ref (w 1)) (const 2) (tag 3))]
            [(capture-num)
             (let ([base (w 2)])
               (unless (or (eqv? base 0) (<= 2 base 36)) (bad))
               (cons* 'number (ref (w 1)) (if (eqv? base 0) jnil base) (tag 3)))]
            [(nth) (cons* 'nth (nat 1) (ref (w 2)) (tag 3))]
            [(readint)
             (let ([x (w 1)])
               (unless (<= (fxand x #xf) 8) (bad))
               (cons* (vector-ref '#(uint int uint-be int-be) (fxsra (fxand x #x30) 4)) (fxand x #xf) (tag 2)))]
            [(debug) (list 'debug)]
            [else (bad)])))
      (when (fx= blen 0) (bad))
      (peg-verify bc blen clen bad)
      (tset! g ($kw "main") (ref 0))
      g))
  ;; Values Janet compares by value (janet_equals) share one reference; the rest by identity.
  (define (by-value? x)
    (or (number? x) (string? x) (symbol? x) (jkw? x) (vector? x) (pair? x) (null? x) (struct? x) (jint? x)))
  (define (int32-value? x)
    (and (if (fixnum? x) #t (and (flonum? x) (flinteger? x))) (<= -2147483648 x 2147483647)))
;; The core registry: Janet builds make-image-dict (value -> name) and load-image-dict
  ;; (name -> value) from its root environment, so core functions marshal by name (LB_REGISTRY)
  ;; under a registry. Here they hold every procedure the runtime exports under its Janet name
  ;; (filled on first use, from runtime-builtins) and every public prelude function the program uses,
  ;; which the compiled program registers through jregister-core! as it starts.
  (define $make-image-dict (new-table))
  (define $load-image-dict (new-table))
  (define core-filled? #f)
  (define (jregister-core! name v)
    (when (eq? name 'getline) (hashtable-set! other-cfuns v #t))
    (tset! $make-image-dict v name)
    (tset! $load-image-dict name v))
  ;; The names Janet 1.43.1 registers as C functions (JANET_CORE_REG in src/core/*.c),
  ;; parsed on first use by marshal.
  (define janet-cfunction-names #f)
  ;; True for the runtime procedures that are C functions in Janet (type still answers
  ;; :function for them, as for every janetc procedure).
  (define ($cfunction? x)
    (and (procedure? x)
         (or (hashtable-contains? other-cfuns x)
             (and (not (compiled-janet? x))
                  (let ([n (core-function-name x)]) (and n (janet-cfunction-name? n) #t))))))
  (define (janet-cfunction-name? name)
    (unless janet-cfunction-names
      (let ([h (make-eq-hashtable)] [p (open-string-input-port "abstract? array array/clear array/concat array/ensure array/fill array/insert array/join
    array/new array/new-filled array/peek array/pop array/push array/remove array/slice
    array/trim array/weak asm buffer buffer/bit buffer/bit-clear buffer/bit-set
    buffer/bit-toggle buffer/blit buffer/clear buffer/fill buffer/format buffer/format-at
    buffer/from-bytes buffer/new buffer/new-filled buffer/popn buffer/push buffer/push-at
    buffer/push-byte buffer/push-float32 buffer/push-float64 buffer/push-string
    buffer/push-uint16 buffer/push-uint32 buffer/push-uint64 buffer/push-word buffer/slice
    buffer/trim bytes? compile debug/arg-stack debug/break debug/fbreak debug/lineage
    debug/stack debug/stacktrace debug/step debug/unbreak debug/unfbreak describe
    dictionary? disasm dyn eflush env-lookup eprin eprinf eprint eprintf ev/acquire-lock
    ev/acquire-rlock ev/acquire-wlock ev/all-tasks ev/cancel ev/capacity ev/chan
    ev/chan-close ev/chunk ev/close ev/count ev/deadline ev/full ev/give ev/give-supervisor
    ev/go ev/lock ev/read ev/release-lock ev/release-rlock ev/release-wlock ev/rselect
    ev/rwlock ev/select ev/sleep ev/take ev/thread ev/thread-chan ev/to-file ev/write
    ffi/align ffi/call ffi/calling-conventions ffi/close ffi/free ffi/jitfn ffi/lookup
    ffi/malloc ffi/native ffi/pointer-buffer ffi/pointer-cfunction ffi/read ffi/signature
    ffi/size ffi/struct ffi/trampoline ffi/write fiber/can-resume? fiber/current
    fiber/getenv fiber/last-value fiber/maxstack fiber/new fiber/root fiber/setenv
    fiber/setmaxstack fiber/status file/close file/flush file/open file/read file/seek
    file/tell file/temp file/write filewatch/add filewatch/listen filewatch/new
    filewatch/remove filewatch/unlisten flush gccollect gcinterval gcsetinterval gensym
    getline getproto hash indexed? int/s64 int/to-bytes int/to-number int/u64 int? keyword
    keyword/slice lengthable? marshal math/abs math/acos math/acosh math/asin math/asinh
    math/atan math/atan2 math/atanh math/cbrt math/ceil math/cos math/cosh math/erf
    math/erfc math/exp math/exp2 math/expm1 math/floor math/frexp math/gamma math/gcd
    math/hypot math/lcm math/ldexp math/log math/log-gamma math/log10 math/log1p math/log2
    math/next math/pow math/random math/rng math/rng-buffer math/rng-int math/rng-uniform
    math/round math/seedrandom math/sin math/sinh math/sqrt math/tan math/tanh math/trunc
    memcmp module/expand-path nat? native net/accept net/accept-loop net/address
    net/address-unpack net/chunk net/connect net/flush net/listen net/localname net/peername
    net/read net/recv-from net/send-to net/setsockopt net/shutdown net/socket net/write not
    os/arch os/cd os/chmod os/clock os/compiler os/cpu-count os/cryptorand os/cwd os/date
    os/dir os/environ os/execute os/exit os/getenv os/getpid os/isatty os/link os/lstat
    os/mkdir os/mktime os/open os/perm-int os/perm-string os/pipe os/posix-chroot
    os/posix-exec os/posix-fork os/proc-close os/proc-kill os/proc-wait os/readlink
    os/realpath os/rename os/rm os/rmdir os/setenv os/setlocale os/shell os/sigaction
    os/sleep os/spawn os/stat os/strftime os/symlink os/time os/touch os/umask os/which
    parser/byte parser/clone parser/consume parser/eof parser/error parser/flush
    parser/has-more parser/insert parser/new parser/produce parser/state parser/status
    parser/where peg/compile peg/find peg/find-all peg/match peg/replace peg/replace-all
    prin prinf print printf range sandbox scan-number setdyn signal slice string
    string/ascii-lower string/ascii-upper string/bytes string/check-set string/find
    string/find-all string/format string/from-bytes string/has-prefix? string/has-suffix?
    string/join string/repeat string/replace string/replace-all string/reverse string/slice
    string/split string/trim string/triml string/trimr struct struct/getproto
    struct/proto-flatten struct/rawget struct/to-table struct/with-proto symbol symbol/slice
    table table/clear table/clone table/getproto table/new table/proto-flatten table/rawget
    table/setproto table/to-struct table/weak table/weak-keys table/weak-values trace tuple
    tuple/brackets tuple/join tuple/setmap tuple/slice tuple/sourcemap tuple/type type
    unmarshal untrace xprin xprinf xprint xprintf")])
        (let loop () (let ([s (read p)]) (unless (eof-object? s) (hashtable-set! h s #t) (loop))))
        (set! janet-cfunction-names h)))
    (hashtable-ref janet-cfunction-names name #f))
  (define (fill-core-registry!)
    (unless core-filled?
      (set! core-filled? #t)
      ;; Data, but registered as in Janet: an image refers to the environment that way.
      (jregister-core! 'root-env $root-env)
      (for-each
        (lambda (p)
          ;; A prelude registration made before the fill keeps its entry.
          (when (and (procedure? (cdr p)) (not (thas? $load-image-dict (car p))))
            (unless (thas? $make-image-dict (cdr p))
              (tset! $make-image-dict (cdr p) (car p)))
            (tset! $load-image-dict (car p) (cdr p))))
        (runtime-builtins))
      (jregister-core! '- jminus-fn)))
  ;; Without a registry, a function in the core registry is written as a janetc record:
  ;; LB_FUNCTION, then the 255 byte (which Janet's function reader rejects as an integer, so
  ;; Janet never mistakes it for bytecode), then its name. janetc's unmarshal resolves the
  ;; name through load-image-dict. Other functions cannot be marshalled (see below).
  (define fn-marker 255)
  ;; User closures and fibers have no bytecode either, so they marshal by identity within
  ;; this program image: the value is kept in live-objects under a fresh id and written as
  ;; LB_FUNCTION (or LB_FIBER), its free-variable count (a closure's; 0 for a fiber), the 254
  ;; byte, the image token, the id and the count again. Unmarshal hands back the same object,
  ;; so state shared between closures stays shared (Janet copies the environment instead).
  ;; Bytes from another process carry another token and fail to unmarshal.
  (define live-marker 254)
  (define live-token
    (let ([t (current-time)]) (mod (+ (* 1000003 (time-second t)) (time-nanosecond t)) 1000000000)))
  ;; Both tables hold the objects weakly: bytes written by identity unmarshal only while the
  ;; object is still alive somewhere else in the program.
  (define live-objects (make-eqv-hashtable))   ; id -> weak pair
  (define live-ids (make-weak-eq-hashtable))
  (define live-next 0)
  (define live-lock (make-mutex))
  (define (live-id! x)
    (with-mutex live-lock
      (or (hashtable-ref live-ids x #f)
          (let ([id live-next])
            (set! live-next (fx+ id 1))
            (hashtable-set! live-ids x id)
            (hashtable-set! live-objects id (weak-cons x '()))
            id))))
  (define (live-ref id)
    (with-mutex live-lock
      (let ([p (hashtable-ref live-objects id #f)])
        (and p (let ([x (car p)])
                 (if (bwp-object? x) (begin (hashtable-delete! live-objects id) #f) x))))))
  ;; ---- closures as Janet bytecode (marsh.c LB_FUNCTION, marshal_one_def/env) ----
  ;; A bytecode function (from asm or unmarshal) marshals its funcdef and environments. A
  ;; native closure whose source form the program recorded (programs that marshal record them)
  ;; is compiled to a funcdef by Janet's compiler (janetc bytecode), and its environments are
  ;; filled from the values it captured: each environment the funcdef uses belongs to an
  ;; enclosing function, and the upvalue entries of the funcdef's symbol map (and its nested
  ;; funcdefs') name the slots it reads there; the closure's captures thunk gives the values
  ;; by name. Closures captured from one call of their enclosing function carry the same
  ;; activation token and share a funcenv within one marshal, as Janet's env dedup shares the
  ;; one environment. Values of slots no captured name covers are nil. Closures over locals of
  ;; a top-level do/let are compiled as part of (fn [] form), whose one activation they share;
  ;; closures made by runtime eval record their sources too. Otherwise (no source form, a form
  ;; Janet's compiler rejects) the closure
  ;; marshals by identity, as described above; JANETC_MARSHAL_TRACE=1 reports why.
  (define LB-FUNCENV-REF 219) (define LB-FUNCDEF-REF 220)
  (define FD-VARARG #x10000) (define FD-NEEDSENV #x20000) (define FD-HASSYMBOLMAP #x40000)
  (define FD-HASNAME #x80000) (define FD-HASSOURCE #x100000) (define FD-HASDEFS #x200000)
  (define FD-HASENVS #x400000) (define FD-HASSOURCEMAP #x800000) (define FD-STRUCTARG #x1000000)
  (define FD-HASCLOBITSET #x2000000) (define FD-NAMEDARGS #x4000000)
  (define (marshal-trace f why)
    (when (getenv "JANETC_MARSHAL_TRACE")
      (let ([p (current-error-port)])
        (display "janetc marshal: " p) (display ($describe f) p)
        (display " marshals by identity (same process only): " p) (display why p) (newline p))))
  ;; (k slot name) for each upvalue of env k of def that def or a funcdef nested in it reads.
  (define (bc-upvalues def)
    (let walk ([d def] [mapk (lambda (j) j)] [acc '()])
      (let ([acc (fold-left (lambda (acc e)
                              (let ([k (mapk (car e))])
                                (if k (cons (cons k (cdr e)) acc) acc)))
                            acc (bcdef-upnames d))])
        (fold-left (lambda (acc sd)
                     (let ([envs (bcdef-environments sd)])
                       (walk sd (lambda (j) (and (fx< j (vector-length envs))
                                                 (let ([e (vector-ref envs j)]) (and (>= e 0) (mapk e)))))
                             acc)))
                   acc (vector->list (bcdef-defs d))))))
  ;; (values def env-specs) for a closure that can be written as bytecode, else (values #f why).
  ;; An env spec is a vector (frame-vector) for a bytecode function, or (token size . ((slot . value) ...)).
  (define (closure-parts f)
    (let ([info (bc-function-info f)])
      (if info
          (values (car info) (cdr info))
          (let ([def (guard (c [#t #f]) (bc-native-def f))])
            (cond
              [(not def)
               (values #f (if (with-mutex bc-functions-lock (hashtable-ref bc-native-sources f #f))
                              "Janet's compiler could not compile its source form"
                              "no recorded source form"))]
              [(fx= 0 (vector-length (bcdef-environments def))) (values def '#())]
              [else
               (let ([cap (with-mutex bc-functions-lock (hashtable-ref bc-native-captures f #f))])
                 (if (not cap)
                     (values #f "its captured values are not recorded")
                     (let* ([caps (cap)] [n (vector-length (bcdef-environments def))]
                            [ups (bc-upvalues def)] [sizes (bcdef-envsizes def)]
                            [specs (make-vector n #f)])
                       (do ([k 0 (fx+ k 1)]) ((fx= k n))
                         (let* ([mine (filter (lambda (u) (eqv? (car u) k)) ups)]
                                [token #f]
                                [slots (fold-left
                                         (lambda (acc u)
                                           (let ([c (find (lambda (c) (eq? (vector-ref c 0) (caddr u))) caps)])
                                             (if (and c (not (assv (cadr u) acc)))
                                                 (begin (unless token (set! token (vector-ref c 2)))
                                                        (cons (cons (cadr u) (vector-ref c 1)) acc))
                                                 acc)))
                                         '() mine)]
                                [size (max 1 (if (and sizes (fx< k (vector-length sizes))) (vector-ref sizes k) 0)
                                           (fold-left (lambda (m u) (max m (fx+ (cadr u) 1))) 0 mine))])
                           (vector-set! specs k (cons* token size slots))))
                       (values def specs))))])))))
  ;; Janet's env count for a closure: lowering names a lambda "%janet-envs-N name" when it refers to
  ;; the locals of N enclosing functions (Chez may drop the captured variables themselves).
  (define (free-count x)
    (let* ([o (and (procedure? x) (inspect/object x))]
           [c (and o (eq? (o 'type) 'procedure) (o 'code))]
           [name (and c (c 'name))]
           [pre "%janet-envs-"])
      (or (and (string? name) (fx> (string-length name) (string-length pre))
               (string=? (substring name 0 (string-length pre)) pre)
               (let ([n (string->number (let ([s (substring name (string-length pre) (string-length name))])
                                          (let loop ([i 0]) (if (and (fx< i (string-length s)) (char-numeric? (string-ref s i))) (loop (fx+ i 1)) (substring s 0 i)))))])
                 (and (fixnum? n) (fxmin 127 n))))
          0)))
  ;; Janet's fiber status codes (JANET_STATUS_*), for the flags word of a marshalled fiber.
  (define fiber-status-codes
    '(dead error debug pending user0 user1 user2 user3 user4 user5 user6 user7 interrupted suspended new alive))
  (define FIB-HASCHILD #x20000000) (define FIB-HASENV #x40000000)
  (define FIB-NO-USEVAL #x2000000) (define FIB-NO-SKIP #x4000000)
  (define FRAME-TAILCALL 1) (define FRAME-ENTRANCE 2) (define FRAME-HASENV (- (expt 2 31)))
  (define fiber-stack-max #x7fffffff)
  (define (fiber-status-code st)
    (let loop ([l fiber-status-codes] [i 0]) (cond [(null? l) 0] [(eq? (car l) st) i] [else (loop (cdr l) (fx+ i 1))])))
  ;; The interpreter frames of a suspended fiber, innermost first, as #(def envs self slots pc)
  ;; (see bc-stacks), or (values #f why). Every frame must be a bytecode frame waiting in a
  ;; call to the next one, the innermost in a signal, and the outermost the fiber's entry.
  (define (fiber-bc-frames fb)
    (let ([l (bc-stack-ref fb)]
          [top (with-mutex bc-functions-lock (hashtable-ref bc-suspended fb #f))])
      (cond
        [(or (null? l) (not top) (not (eq? top (car l))))
         (values #f "it is suspended in native code, which has no bytecode frames (only fibers running bytecode functions, from asm or unmarshal, can be marshalled mid-execution)")]
        [else
         (let walk ([l l])
           (cond
             [(null? (cdr l))
              (if (vector-ref (car l) 5)
                  (values (bc-stack-ref fb) #f)
                  (values #f "native code lies below its bytecode frames"))]
             [else
              (let* ([inner (car l)] [outer (cadr l)] [pc (vector-ref outer 4)])
                (if (and pc
                         (let ([w (vector-ref (bcdef-bytecode (vector-ref outer 0)) pc)])
                           (and (fx= (bc-op w) 53)
                                (eq? (vector-ref (vector-ref outer 3) (bc-e w)) (vector-ref inner 2)))))
                    (walk (cdr l))
                    (values #f "native code lies between its bytecode frames")))]))])))
  ;; Fiber made by unmarshal: its function runs the frames (innermost first) from where they
  ;; stopped, each outer frame receiving the inner one's result as a call's return value.
  (define (bc-resume-frames frames new? val)
    (let run ([frs (reverse frames)])   ; the outermost, and in its activation those it called
      (let* ([fr (car frs)] [def (vector-ref fr 0)] [slots (vector-ref fr 3)] [pc (vector-ref fr 4)])
        (when (vector-ref fr 8) (set! jtf-ta (vector-ref fr 2)))
        (bc-run-at def (vector-ref fr 1) (vector-ref fr 2) slots pc
          (lambda ()
            (cond [new?
                   (unless (eq? val jnil)
                     (cond [(fx> (bcdef-arity def) 0) (vector-set! slots 0 val)]
                           [(bcdef-vararg def) (vector-set! slots 0 (vector val))]))
                   0]
                  [else
                   (vector-set! slots (bc-a (vector-ref (bcdef-bytecode def) pc)) (if (null? (cdr frs)) val (run (cdr frs))))
                   (fx+ pc 1)]))))))
  ;; ev.c janet_chan_pack / janet_chan_unpack, applied where a thread channel is marshalled:
  ;; janetc keeps thread-channel items unpacked, so marshal writes them in their packed form
  ;; and unmarshal unpacks them again, as the receiving thread's ev/take would.
  (define (tchan-pack v)
    (if (or (eq? v jnil) (boolean? v) (number? v)) v
        (guard (e [#t v]) ($marshal v))))
  (define (tchan-unpack v)
    (if (jbuffer? v) ($unmarshal v) v))
  (define-cfun ($marshal x . opt) (1 4 any table buffer)
    ;; marsh.c takes rev-lookup and buf only when given: an explicit nil is a type error.
    (let* ([rreg (if (pair? opt) (car opt) #f)]
           [opt (if (pair? opt) (cdr opt) '())]
           [buf (if (pair? opt) (car opt) (make-jbuffer (make-bytevector 10 0) 0))]
           [cycles? (not (and (pair? opt) (pair? (cdr opt)) (jtruthy (cadr opt))))])
      ;; Closures of one activation share a funcenv, with every slot any of them can name. One
      ;; that has a slot the funcenv written before it lacks makes marshal start again.
      (let ([token-envs (make-eq-hashtable)])
        (let again ()
          (let-values ([(port extract) (open-bytevector-output-port)])
            (if (marshal-into port x rreg cycles? token-envs)
                (again)
                (jbuffer-append! buf (extract))))))
      buf))
  ;; token-envs: activation token -> the slots of its funcenv. Returns whether a funcenv got
  ;; a slot after it was written.
  (define (marshal-into port x rreg cycles? token-envs)
    (define late? #f)
    (define seen-val (new-table))
    (define seen-ref (make-eq-hashtable))
    (define nextid 0)
    (define (byte! b) (put-u8 port b))
    (define (bytes! bv) (put-bytevector port bv))
    (define (str! s) (int! (string-length s)) (bytes! (s->bv s)))
    (define (int! n)
      (cond [(and (fx>= n 0) (fx< n 128)) (byte! n)]
            [(and (fx>= n -8192) (fx<= n 8191))
             (byte! (fxior (fxand (fxsra n 8) #x3f) #x80)) (byte! (fxand n #xff))]
            [else (byte! LB-INTEGER)
                  (let ([u (bitwise-and n #xffffffff)])
                    (byte! (bitwise-arithmetic-shift-right u 24)) (byte! (fxand (bitwise-arithmetic-shift-right u 16) #xff))
                    (byte! (fxand (bitwise-arithmetic-shift-right u 8) #xff)) (byte! (fxand u #xff)))]))
    (define (mark! x)
      (when cycles?
        (cond [(not (by-value? x)) (hashtable-set! seen-ref x nextid)] [(not (ignored-key? x)) (tset! seen-val x nextid)]))
      (set! nextid (fx+ nextid 1)))
    (define (seen x)
      (and cycles? (if (by-value? x)
                       (tref seen-val x #f)
                       (hashtable-ref seen-ref x #f))))
    (define (dict-entries! h)
      (dict-each h (lambda (k v) (one k) (one v))))
    (define (cannot x) (jfail "no registry value and cannot marshal ~a" ($describe x)))
    (define seen-defs (make-eq-hashtable))
    (define seen-envs (make-eq-hashtable))
    (define (u32s! v)
      (vector-for-each
        (lambda (w) (byte! (fxand w #xff)) (byte! (fxand (fxsrl w 8) #xff))
                    (byte! (fxand (fxsrl w 16) #xff)) (byte! (fxand (fxsrl w 24) #xff)))
        v))
    (define (def! d)
      (let ([i (hashtable-ref seen-defs d #f)])
        (if i
            (begin (byte! LB-FUNCDEF-REF) (int! i))
            (let* ([consts (bcdef-constants d)] [code (bcdef-bytecode d)] [envs (bcdef-environments d)]
                   [defs (bcdef-defs d)] [sm (bcdef-symbolmap d)] [smap (bcdef-sourcemap d)]
                   [clo (bcdef-closure-bitset d)] [na (bcdef-namedargs d)]
                   [name (bcdef-name d)] [src (bcdef-source d)]
                   [na? (and na (not (eqv? na 0)))]
                   [sm? (and sm (fx> (vector-length sm) 0))]
                   [smap? (and smap (fx= (vector-length smap) (vector-length code))
                               (for-all pair? (vector->list smap)))]
                   [flags (fxior (if (bcdef-vararg d) FD-VARARG 0)
                                 (if (exists (lambda (sd) (exists negative? (vector->list (bcdef-environments sd))))
                                             (vector->list defs))
                                     FD-NEEDSENV 0)
                                 (if sm? FD-HASSYMBOLMAP 0) (if (string? name) FD-HASNAME 0)
                                 (if (string? src) FD-HASSOURCE 0) (if (fx> (vector-length defs) 0) FD-HASDEFS 0)
                                 (if (fx> (vector-length envs) 0) FD-HASENVS 0) (if smap? FD-HASSOURCEMAP 0)
                                 (if (bcdef-structarg d) FD-STRUCTARG 0) (if clo FD-HASCLOBITSET 0)
                                 (if na? FD-NAMEDARGS 0))])
              (hashtable-set! seen-defs d (hashtable-size seen-defs))
              (int! flags) (int! (bcdef-slotcount d)) (int! (bcdef-arity d))
              (int! (bcdef-min-arity d)) (int! (bcdef-max-arity d))
              (int! (vector-length consts)) (int! (vector-length code))
              (when na? (int! na))
              (when (fx> (vector-length envs) 0) (int! (vector-length envs)))
              (when (fx> (vector-length defs) 0) (int! (vector-length defs)))
              (when sm? (int! (vector-length sm)))
              (when (string? name) (one name))
              (when (string? src) (one src))
              (vector-for-each one consts)
              (when sm?
                (vector-for-each
                  (lambda (e)
                    (int! (if (eq? (vector-ref e 0) 'upvalue) -1 (vector-ref e 0)))
                    (int! (vector-ref e 1)) (int! (vector-ref e 2)) (one (vector-ref e 3)))
                  sm))
              (u32s! code)
              (vector-for-each int! envs)
              (vector-for-each def! defs)
              (when smap?
                (let loop ([i 0] [cur 0])
                  (when (fx< i (vector-length smap))
                    (let ([m (vector-ref smap i)])
                      (int! (- (car m) cur)) (int! (cdr m))
                      (loop (fx+ i 1) (car m))))))
              (when clo (u32s! clo))))))
    (define (env-vector! spec)
      (if (vector? spec)
          spec
          (let* ([token (car spec)] [size (cadr spec)] [slots (cddr spec)]
                 [old (and token (or (hashtable-ref token-envs token #f)
                                     ;; the funcenv an interpreted fiber's closure already uses
                                     (let ([v (with-mutex bc-functions-lock (hashtable-ref interp-envs token #f))])
                                       (and v (hashtable-set! token-envs token v) v))))])
            (if (and old (fx= (vector-length old) size)
                     (for-all (lambda (s) (memq (vector-ref old (car s)) (list unset-slot (cdr s)))) slots))
                (begin
                  (for-each (lambda (s)
                              (when (eq? (vector-ref old (car s)) unset-slot)
                                (vector-set! old (car s) (cdr s))
                                (when (hashtable-contains? seen-envs old) (set! late? #t))))
                            slots)
                  old)
                (let ([v (make-vector size unset-slot)])
                  (for-each (lambda (s) (vector-set! v (car s) (cdr s))) slots)
                  (when (and token (not old)) (hashtable-set! token-envs token v))
                  v)))))
    ;; Frame vectors of fibers being marshalled -> (fiber . offset): closures over them write
    ;; Janet's on-stack environment (marsh.c marshal_one_env, offset > 0).
    (define stack-envs (make-eq-hashtable))
    (define (env! spec)
      (let* ([v (env-vector! spec)] [i (hashtable-ref seen-envs v #f)])
        (if i
            (begin (byte! LB-FUNCENV-REF) (int! i))
            (let ([on-stack (hashtable-ref stack-envs v #f)])
              (hashtable-set! seen-envs v (hashtable-size seen-envs))
              (if on-stack
                  (begin (int! (cdr on-stack)) (int! (vector-length v)) (one (car on-stack)))
                  (begin (int! 0) (int! (vector-length v))
                         (vector-for-each (lambda (e) (one (cond [(jcell? e) (jcell-v e)] [(eq? e unset-slot) jnil] [else e]))) v)))))))
    ;; marsh.c marshal_one_fiber. Frames are #(def envs self slots pc), innermost first.
    (define (fiber! x code flags frames)
      (let* ([env (jfiber-env x)]
             [outer-first (reverse frames)]
             [offsets (let loop ([fs outer-first] [off 4] [acc '()])
                        (if (null? fs) (reverse acc)
                            (loop (cdr fs) (+ off (bcdef-slotcount (vector-ref (car fs) 0)) 4) (cons off acc))))]
             [stackstart (if (null? frames) 4
                             (+ (car (last-pair offsets)) (bcdef-slotcount (vector-ref (car frames) 0)) 4))])
        (for-each (lambda (fr off) (unless (hashtable-contains? stack-envs (vector-ref fr 3))
                                     (hashtable-set! stack-envs (vector-ref fr 3) (cons x off))))
                  outer-first offsets)
        (mark! x)
        (byte! LB-FIBER)
        (int! (bitwise-ior flags (bitwise-arithmetic-shift-left code 16) (if env FIB-HASENV 0)))
        (int! (if (null? frames) 0 (car (last-pair offsets))))
        (int! stackstart) (int! stackstart) (int! fiber-stack-max)
        (let loop ([fs frames] [offs (reverse offsets)])
          (unless (null? fs)
            (let* ([fr (car fs)] [def (vector-ref fr 0)] [env? (fx> (vector-length (bcdef-defs def)) 0)])
              (int! (bitwise-ior (if (vector-ref fr 8) FRAME-TAILCALL 0) (if (null? (cdr fs)) FRAME-ENTRANCE 0) (if env? FRAME-HASENV 0)))
              (int! (if (null? (cdr fs)) 0 (cadr offs)))
              (int! (vector-ref fr 4))
              (one (vector-ref fr 2))
              (when env? (env! (vector-ref fr 3)))
              (vector-for-each one (vector-ref fr 3))
              (loop (cdr fs) (cdr offs)))))
        (when env (one env))
        (one (cond [(and (eq? (jfiber-status x) 'error) (jfiber-error x)) => jerror-value]
                   [else (jfiber-last x)]))))
    (define (fiber-by-identity! x why)
      (when (getenv "JANETC_MARSHAL_TRACE")
        (let ([p (current-error-port)])
          (display "janetc marshal: " p) (display ($describe x) p)
          (display " marshals by identity (same process only): " p) (display why p) (newline p)))
      (let ([st (jfiber-status x)])
        (mark! x)
        (byte! LB-FIBER)
        (int! (bitwise-ior (bitwise-and (jfiber-mask x) #xffff) (bitwise-arithmetic-shift-left (fiber-status-code st) 16)))
        (int! (if (memq st '(dead error)) 0 1))
        (byte! live-marker) (int! live-token) (int! (live-id! x))))
    (define (one x)
      (cond
        [(eq? x jnil) (byte! LB-NIL)]
        [(eq? x #t) (byte! LB-TRUE)]
        [(eq? x #f) (byte! LB-FALSE)]
        [(and (number? x) (int32-value? x)) (int! (exact x))]
        [(seen x) => (lambda (id) (byte! LB-REFERENCE) (int! id))]
        [(and rreg (let ([r (table-lookup rreg x jnil)]) (and (symbol? r) r)))
         => (lambda (name) (mark! x) (byte! LB-REGISTRY) (str! (symbol->string name)))]
        ;; io.c cfun_io_marshal: files marshal only under JANET_MARSHAL_UNSAFE, which the
        ;; marshal function never sets.
        [(jfile? x) (jfail "cannot marshal file in safe mode")]
        [(number? x)
         (let ([bv (make-bytevector 8)])
           (bytevector-ieee-double-set! bv 0 (inexact x) (endianness little))
           (byte! LB-REAL) (bytes! bv) (mark! x))]
        [(string? x) (mark! x) (byte! LB-STRING) (str! x)]
        [(symbol? x) (mark! x) (byte! LB-SYMBOL) (str! (symbol->string x))]
        [(jkw? x) (mark! x) (byte! LB-KEYWORD) (str! (jkw-name x))]
        [(jbuffer? x)
         (mark! x) (byte! LB-BUFFER) (int! (jbuffer-len x))
         (put-bytevector port (jbuffer-bytes x) 0 (jbuffer-len x))]
        [(jarray? x)
         (mark! x) (byte! (if (weak-array? x) LB-ARRAY-WEAK LB-ARRAY)) (int! (jarray-count x))
         (do ([i 0 (fx+ i 1)]) ((fx= i (jarray-count x))) (one (vector-ref (jarray-data x) i)))]
        [(or (vector? x) (pair? x) (null? x))
         (let ([items ($->list x)])
           (byte! LB-TUPLE) (int! (length items)) (int! (if (bracket-tuple? x) 1 0))
           (for-each one items)
           (mark! x))]
        [(table? x)
         (let ([p (jdict-proto x)] [kind (jdict-kind x)])
           (mark! x)
           (byte! (cond [(not (weak? kind)) (if p LB-TABLE-PROTO LB-TABLE)]
                        [(not (weak-values? kind)) (if p LB-TABLE-WEAKK-PROTO LB-TABLE-WEAKK)]
                        [(weak-keys? kind) (if p LB-TABLE-WEAKKV-PROTO LB-TABLE-WEAKKV)]
                        [else (if p LB-TABLE-WEAKV-PROTO LB-TABLE-WEAKV)]))
           (int! (dict-size x))
           (when p (one p))
           (dict-entries! x))]
        [(jdict? x)
         (let ([p (jdict-proto x)])
           (byte! (if p LB-STRUCT-PROTO LB-STRUCT))
           (int! (dict-size x))
           (when p (one p))
           (dict-entries! x)
           (mark! x))]
        [(and (procedure? x) (begin (fill-core-registry!) (table-lookup $make-image-dict x #f)))
         => (lambda (name)
              ;; Janet's C functions have no bytecode to write: without a registry entry
              ;; marsh.c refuses them; the rest are boot.janet functions, read back by name.
              (when (janet-cfunction-name? name)
                (jfail "no registry value and cannot marshal <cfunction ~a>" name))
              (mark! x) (byte! LB-FUNCTION) (byte! fn-marker) (str! (symbol->string name)))]
        [(procedure? x)
         (let-values ([(def specs) (closure-parts x)])
           (if def
               (begin
                 (byte! LB-FUNCTION) (int! (vector-length specs))
                 (mark! x)
                 (def! def)
                 (vector-for-each env! specs))
               (let ([n (free-count x)])
                 (marshal-trace x specs)
                 (mark! x)
                 (byte! LB-FUNCTION) (int! n) (byte! live-marker)
                 (int! live-token) (int! (live-id! x)) (int! n))))]
        [(jfiber? x)
         (let* ([st (jfiber-status x)] [code (fiber-status-code st)] [mask (bitwise-and (jfiber-mask x) #x3fff)])
           (cond
             [(and (not (memq st '(dead error alive)))
                   (with-mutex bc-functions-lock (hashtable-ref bc-unresumed x #f)))
              => (lambda (e)
                   (fiber! x code (bitwise-and (car e) (bitwise-not (bitwise-ior (bitwise-arithmetic-shift-left #x3f 16) FIB-HASENV)))
                           (cdr e)))]
             [else
           (case st
             [(dead error user0 user1 user2 user3 user4) (fiber! x code mask '())]
             [(new)
              (let ([f (jfiber-fn x)])
                (let-values ([(def why) (closure-parts f)])
                  (if def
                      (fiber! x code (bitwise-ior mask FIB-NO-USEVAL FIB-NO-SKIP) (list (new-frame def #f f)))
                      (fiber-by-identity! x (string-append "its function cannot be written as bytecode: " why)))))]
             [(alive) (fiber-by-identity! x "it is running (Janet refuses to marshal an alive fiber)")]
             [else
              (let-values ([(frames why) (fiber-bc-frames x)])
                (if frames
                    (fiber! x code mask frames)
                    (fiber-by-identity! x why)))])]))]
        [(or (jchan? x) (jtchan? x))
         (byte! LB-ABSTRACT) (one 'core/channel)
         (byte! (if (jtchan? x) 1 0))
         (mark! x)
         (let-values ([(closed? cap items)
                       (if (jtchan? x)
                           (with-tchan x (values (jtchan-closed? x) (jtchan-capacity x) (list-copy (jq-head (jtchan-items x)))))
                           (values (jchan-closed? x) (jchan-capacity x) (jq-head (jchan-items x))))])
           (byte! (if closed? 1 0)) (int! cap) (int! (length items))
           ;; ev.c janet_chan_pack: a thread channel holds each item other than nil, a number,
           ;; a boolean or a cfunction as a buffer of the item's own marshalling.
           (if (jtchan? x)
               (for-each (lambda (v) (one (tchan-pack v))) items)
               (for-each one items)))]
        [(jint? x)   ; inttypes.c int64_marshal: the value as push64 writes it
         (byte! LB-ABSTRACT) (one (if (eq? (jint-kind x) 's64) 'core/s64 'core/u64))
         (mark! x)
         (let ([u (wrap-u64 (jint-v x))])
           (if (<= u #xf0)
               (byte! u)
               (let loop ([u u] [acc '()])
                 (if (zero? u)
                     (begin (byte! (fx+ #xf0 (length acc))) (for-each byte! (reverse acc)))
                     (loop (bitwise-arithmetic-shift-right u 8) (cons (bitwise-and u #xff) acc))))))]
        [(jpeg? x)   ; peg.c peg_marshal
         (byte! LB-ABSTRACT) (one 'core/peg)
         (let-values ([(bc consts) (peg->bytecode (jpeg-pattern x) (cpeg-defaults (jpeg-matcher x)))])
           (let ([len (vector-length bc)])   ; janet_marshal_size: push64
             (if (<= len #xf0)
                 (byte! len)
                 (let loop ([u len] [acc '()])
                   (if (zero? u)
                       (begin (byte! (fx+ #xf0 (length acc))) (for-each byte! (reverse acc)))
                       (loop (bitwise-arithmetic-shift-right u 8) (cons (bitwise-and u #xff) acc))))))
           (int! (length consts))
           (mark! x)
           (vector-for-each (lambda (w) (int! (if (> w #x7fffffff) (- w #x100000000) w))) bc)
           (for-each one consts))]
        [else (cannot x)]))
    (one x)
    late?)
  (define-cfun ($unmarshal b . opt) (1 2 bytes (? table)) (sandbox-assert sb-unmarshal)
    (let ([bv (cond [(string? b) (s->bv b)] [(symbol? b) (s->bv (symbol->string b))] [(jkw? b) (s->bv (jkw-name b))]
                    [else (let ([o (make-bytevector (jbuffer-len b))]) (bytevector-copy! (jbuffer-bytes b) 0 o 0 (jbuffer-len b)) o)])]
          [reg (if (and (pair? opt) (not (eq? (car opt) jnil))) (car opt) #f)])
      (unmarshal-from bv reg)))
  (define (unmarshal-from bv reg)
    (define end (bytevector-length bv))
    (define pos 0)
    (define lookup (make-eqv-hashtable))
    (define nlookup 0)
    (define (push! v) (hashtable-set! lookup nlookup v) (set! nlookup (fx+ nlookup 1)) v)
    (define (eos! at) (when (fx>= at end) (jfail "unexpected end of source")))
    (define (u8) (eos! pos) (let ([b (bytevector-u8-ref bv pos)]) (set! pos (fx+ pos 1)) b))
    (define (readint)
      (eos! pos)
      (let ([b (bytevector-u8-ref bv pos)])
        (cond [(fx< b 128) (set! pos (fx+ pos 1)) b]
              [(fx< b 192)
               (eos! (fx+ pos 1))
               (let ([u (fx+ (fxsll (fxand b #x3f) 8) (bytevector-u8-ref bv (fx+ pos 1)))])
                 (set! pos (fx+ pos 2))
                 (if (fx>= u 8192) (fx- u 16384) u))]
              [(fx= b LB-INTEGER)
               (eos! (fx+ pos 4))
               (let ([u (bytevector-u32-ref bv (fx+ pos 1) (endianness big))])
                 (set! pos (fx+ pos 5))
                 (if (>= u #x80000000) (- u #x100000000) u))]
              [else (jfail "expected integer, got byte ~x at index ~a" b pos)])))
    (define (readnat) (let ([n (readint)]) (when (< n 0) (jfail "expected integer >= 0, got ~a" n)) n))
    (define (read-bytes n)
      (when (fx> n 0) (eos! (fx+ pos (fx- n 1))))
      (let ([o (make-bytevector n)]) (bytevector-copy! bv pos o 0 n) (set! pos (fx+ pos n)) o))
    (define lookup-defs (make-eqv-hashtable))
    (define lookup-envs (make-eqv-hashtable))
    (define (read-u32s n)
      (let ([v (make-vector n 0)])
        (when (fx> n 0) (eos! (fx+ pos (fx- (fx* 4 n) 1))))
        (do ([i 0 (fx+ i 1)]) ((fx= i n) v)
          (vector-set! v i (bytevector-u32-ref bv pos (endianness little)))
          (set! pos (fx+ pos 4)))))
    (define (read-env!)
      (eos! pos)
      (if (fx= (bytevector-u8-ref bv pos) LB-FUNCENV-REF)
          (begin
            (set! pos (fx+ pos 1))
            (let ([i (readint)])
              (unless (and (>= i 0) (< i (hashtable-size lookup-envs))) (jfail "invalid funcenv reference ~a" i))
              (hashtable-ref lookup-envs i #f)))
          (let* ([idx (hashtable-size lookup-envs)] [_ (hashtable-set! lookup-envs idx #f)]
                 [offset (readnat)] [len (readnat)])
            (if (> offset 0)
                ;; On-stack: a frame of a fiber (marsh.c), shared with that frame's slots.
                (let ([fb (one)])
                  (unless (jfiber? fb) (jfail "expected fiber, got ~a" ($describe fb)))
                  (let ([v (frame-vector! fb offset len)])
                    (hashtable-set! lookup-envs idx v)
                    v))
                (begin
                  (when (= len 0) (jfail "invalid funcenv length"))
                  (let ([v (make-vector len jnil)])
                    (hashtable-set! lookup-envs idx v)
                    (do ([i 0 (fx+ i 1)]) ((fx= i len) v) (vector-set! v i (one)))))))))
    ;; (fiber . offset) -> the slots vector of that frame, made by whichever of the frame and
    ;; an on-stack environment naming it is read first.
    (define frame-vectors (make-eq-hashtable))   ; fiber -> ((offset . vector) ...)
    (define (frame-vector! fb offset len)
      (let* ([al (hashtable-ref frame-vectors fb '())] [e (assv offset al)])
        (cond [(not e) (let ([v (make-vector len jnil)]) (hashtable-set! frame-vectors fb (cons (cons offset v) al)) v)]
              [(fx= (vector-length (cdr e)) len) (cdr e)]
              [else (jfail "invalid funcenv length")])))
    (define (read-def!)
      (eos! pos)
      (if (fx= (bytevector-u8-ref bv pos) LB-FUNCDEF-REF)
          (begin
            (set! pos (fx+ pos 1))
            (let* ([i (readint)] [d (and (>= i 0) (hashtable-ref lookup-defs i #f))])
              (unless d (jfail "invalid funcdef reference ~a" i))
              d))
          (let* ([idx (hashtable-size lookup-defs)] [_ (hashtable-set! lookup-defs idx #f)]
                 [flags (readint)] [slotcount (readnat)] [arity (readnat)] [min-arity (readnat)] [max-arity (readnat)]
                 [nconst (readnat)] [ncode (readnat)]
                 [flag? (lambda (b) (not (fx= 0 (fxand flags b))))]
                 [na (if (flag? FD-NAMEDARGS) (readnat) #f)]
                 [nenvs (if (flag? FD-HASENVS) (readnat) 0)]
                 [ndefs (if (flag? FD-HASDEFS) (readnat) 0)]
                 [nsm (if (flag? FD-HASSYMBOLMAP) (readnat) 0)]
                 [name (if (flag? FD-HASNAME) (let ([x (one)]) (unless (string? x) (jfail "expected string, got ~a" ($describe x))) x) jnil)]
                 [src (if (flag? FD-HASSOURCE) (let ([x (one)]) (unless (string? x) (jfail "expected string, got ~a" ($describe x))) x) jnil)]
                 [consts (let ([v (make-vector nconst jnil)]) (do ([i 0 (fx+ i 1)]) ((fx= i nconst) v) (vector-set! v i (one))))]
                 [sm (and (flag? FD-HASSYMBOLMAP)
                          (let ([v (make-vector nsm #f)])
                            (do ([i 0 (fx+ i 1)]) ((fx= i nsm) v)
                              (let* ([birth (readint)] [death (readint)] [slot (readint)] [sym (one)])
                                (unless (symbol? sym) (jfail "corrupted symbolmap when unmarshalling debug info, got ~a" ($describe sym)))
                                (vector-set! v i (vector (if (eqv? birth -1) 'upvalue (bitwise-and birth #xffffffff)) death slot sym))))))]
                 [code (read-u32s ncode)]
                 [envs (let ([v (make-vector nenvs 0)]) (do ([i 0 (fx+ i 1)]) ((fx= i nenvs) v) (vector-set! v i (readint))))]
                 [defs (let ([v (make-vector ndefs #f)]) (do ([i 0 (fx+ i 1)]) ((fx= i ndefs) v) (vector-set! v i (read-def!))))]
                 [smap (and (flag? FD-HASSOURCEMAP)
                            (let ([v (make-vector ncode #f)])
                              (let loop ([i 0] [cur 0])
                                (if (fx= i ncode) v
                                    (let* ([line (+ cur (readint))] [col (readint)])
                                      (vector-set! v i (cons line col))
                                      (loop (fx+ i 1) line))))))]
                 [clo (and (flag? FD-HASCLOBITSET) (read-u32s (fx+ 1 (fxsra (fx- (fxmax 1 slotcount) 1) 5))))]
                 [def (make-bcdef name src arity min-arity max-arity (flag? FD-VARARG) (flag? FD-STRUCTARG) na
                                  slotcount code consts defs envs smap (and sm (fx> nsm 0) sm) clo #f '())])
            (let ([st (bc-verify def)])
              (unless (eqv? st 0) (jfail "funcdef has invalid bytecode: ~a" st)))
            (hashtable-set! lookup-defs idx def)
            def)))
    (define (fiber!)
      (let* ([cell (box #f)]
             [flags (readint)] [frame (readnat)] [stackstart (readnat)] [stacktop (readnat)] [maxstack (readnat)]
             [fb (make-jfiber (lambda (v) ((unbox cell) v)) (bitwise-and flags #x3fff) #f #f 'dead #f jnil #f #f #f #f)]
             [_ (push! fb)])
        (when (or (> (+ frame 4) stackstart) (> stackstart stacktop) (> stacktop maxstack))
          (jfail "fiber has incorrect stack setup"))
        (let loop ([stack frame] [top (- stackstart 4)] [acc '()])
          (if (> stack 0)
              (let* ([fflags (readint)] [prev (readnat)] [pcdiff (readnat)] [f (one)]
                     [info (bc-function-info f)])
                (unless (procedure? f) (jfail "expected function, got ~a" ($describe f)))
                (unless info (jfail "cannot unmarshal a fiber frame of ~a: it has no bytecode" ($describe f)))
                (when (negative? fflags) (read-env!))
                (let ([def (car info)])
                  (unless (= (bcdef-slotcount def) (- top stack)) (jfail "fiber stackframe size mismatch"))
                  (unless (< pcdiff (vector-length (bcdef-bytecode def))) (jfail "fiber stackframe has invalid pc"))
                  (when (> (+ prev 4) stack) (jfail "fiber stackframe does not align with previous frame"))
                  (let ([slots (frame-vector! fb stack (- top stack))])
                    (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length slots))) (vector-set! slots i (one)))
                    (loop prev (- stack 4) (cons (vector def (cdr info) f slots pcdiff (= prev 0) pcdiff #f (odd? fflags) #f) acc)))))
              (begin
                (when (< stack 0) (jfail "fiber has too many stackframes"))
                (let* ([frames (reverse acc)]
                       [env (and (not (zero? (bitwise-and flags FIB-HASENV)))
                                 (let ([e (one)]) (unless (table? e) (jfail "expected table, got ~a" ($describe e))) e))]
                       [_ (unless (zero? (bitwise-and flags FIB-HASCHILD))
                            (jfail "cannot unmarshal a fiber with a child fiber: janetc resumes children natively"))]
                       [last (one)]
                       [code (bitwise-and (bitwise-arithmetic-shift-right flags 16) #x3f)])
                  (when (> code 15) (jfail "invalid fiber status"))
                  (let ([st (list-ref fiber-status-codes code)])
                    (when (and (null? frames) (not (memq st '(dead error alive user0 user1 user2 user3 user4))))
                      (jfail "fiber with no stack frames cannot be resumable"))
                    (for-each (lambda (e) (unless (exists (lambda (fr) (eq? (vector-ref fr 3) (cdr e))) frames)
                                            (jfail "invalid funcenv: no stack frame at offset ~a" (car e))))
                              (hashtable-ref frame-vectors fb '()))
                    (set-box! cell (lambda (v)
                                     (with-mutex bc-functions-lock (hashtable-delete! bc-unresumed fb))
                                     (bc-resume-frames frames (eq? st 'new) v)))
                    (unless (null? frames)
                      (with-mutex bc-functions-lock (hashtable-set! bc-unresumed fb (cons flags frames))))
                    (jfiber-status-set! fb (if (eq? st 'alive) 'dead st))
                    (jfiber-env-set! fb env)
                    (jfiber-last-set! fb last)
                    (unless (memq st '(new dead error alive user0 user1 user2 user3 user4))
                      (jfiber-k-set! fb (lambda (v) (fiber-start fb v))))
                    (with-mutex bc-functions-lock (hashtable-set! bc-resumers fb #t))
                    fb)))))))
    (define (expect-dict v ok? name)
      (unless (ok? v) (jfail "expected type ~a, got ~a" name ($describe v))) v)
    (define (abstract!)
      (let ([name (one)])
        (case name
          [(core/channel)
           (let* ([threaded? (not (fx= 0 (u8)))] [closed? (not (fx= 0 (u8)))] [cap (readint)] [count (readint)])
             (when (< count 0) (jfail "invalid negative channel count"))
             (when (> count cap) (jfail "invalid channel count"))
             (let* ([q (q-new)]
                    [c (push! (if threaded? (make-jtchan (make-mutex) cap q closed?) (make-jchan cap q (q-new) (q-new) closed?)))])
               (do ([i 0 (fx+ i 1)]) ((fx= i count) c)
                 (q-push! q (if threaded? (tchan-unpack (one)) (one))))))]
          [(core/peg)
           (let* ([b (u8)]
                  [len (if (fx<= b #xf0)
                           b
                           (let ([n (fx- b #xf0)])
                             (when (fx> n 8) (jfail "invalid 64 bit integer"))
                             (eos! (fx+ pos (fx- n 1)))
                             (do ([i (fx- n 1) (fx- i 1)] [acc 0 (+ (* acc 256) (bytevector-u8-ref bv (fx+ pos i)))])
                                 ((fx< i 0) (set! pos (fx+ pos n)) acc))))]
                  [_ (unless (<= 1 len #x7fffffff) (jfail "invalid peg bytecode length"))]
                  [nconst (readint)]
                  [_ (when (< nconst 0) (jfail "invalid peg constant count"))]
                  [slot nlookup])
             (push! jnil)
             (let* ([bc (let loop ([i 0] [acc '()]) (if (= i len) (list->vector (reverse acc)) (loop (+ i 1) (cons (readint) acc))))]
                    [consts (let loop ([k 0]) (if (= k nconst) '() (let ([c (one)]) (cons c (loop (+ k 1))))))]
                    [p ($peg/compile (bytecode->peg bc consts))])
               (hashtable-set! lookup slot p)
               p))]
          [(core/s64 core/u64)   ; int64_unmarshal: read64
           (let ([slot nlookup])
             (push! jnil)
             (let* ([b (u8)]
                    [u (if (fx<= b #xf0)
                           b
                           (let ([n (fx- b #xf0)])
                             (when (fx> n 8) (jfail "invalid 64 bit integer"))
                             (eos! (fx+ pos (fx- n 1)))
                             (do ([i (fx- n 1) (fx- i 1)] [acc 0 (+ (* acc 256) (bytevector-u8-ref bv (fx+ pos i)))])
                                 ((fx< i 0) (set! pos (fx+ pos n)) acc))))]
                    [x (make-jint (if (eq? name 'core/s64) 's64 'u64) (if (eq? name 'core/s64) (wrap-s64 u) u))])
               (hashtable-set! lookup slot x)
               x))]
          [else (jfail "unknown abstract type")])))
    (define (one)
      (eos! pos)
      (let ([lead (bytevector-u8-ref bv pos)])
        (cond
          [(fx< lead LB-REAL) (readint)]
          [(fx= lead LB-NIL) (set! pos (fx+ pos 1)) jnil]
          [(fx= lead LB-FALSE) (set! pos (fx+ pos 1)) #f]
          [(fx= lead LB-TRUE) (set! pos (fx+ pos 1)) #t]
          [(fx= lead LB-INTEGER) (readint)]
          [(fx= lead LB-REAL)
           (eos! (fx+ pos 8))
           (let ([d (bytevector-ieee-double-ref bv (fx+ pos 1) (endianness little))])
             (set! pos (fx+ pos 9))
             ;; Integral doubles within 2^53 are exact integers in this runtime, as literals are.
             (push! (if (and (flinteger? d) (not (eqv? d -0.0)) (fl<= (flabs d) 9007199254740992.0)) (exact d) d)))]
          [(memv lead (list LB-STRING LB-SYMBOL LB-KEYWORD LB-BUFFER LB-REGISTRY))
           (set! pos (fx+ pos 1))
           (let* ([n (readnat)] [b (read-bytes n)])
             (push! (cond [(fx= lead LB-STRING) (bv->s b)]
                          [(fx= lead LB-SYMBOL) (string->symbol (bv->s b))]
                          [(fx= lead LB-KEYWORD) ($kw (bv->s b))]
                          [(fx= lead LB-BUFFER) (make-jbuffer b n)]
                          [reg (table-lookup reg (string->symbol (bv->s b)) jnil)]
                          [else jnil])))]
          [(and (fx= lead LB-FUNCTION) (fx< (fx+ pos 1) end) (fx= (bytevector-u8-ref bv (fx+ pos 1)) fn-marker))
           (set! pos (fx+ pos 2))
           (let* ([name (string->symbol (bv->s (read-bytes (readnat))))])
             (fill-core-registry!)
             (let ([v (table-lookup $load-image-dict name jnil)])
               (when (eq? v jnil) (jfail "cannot unmarshal function ~a: not in janetc's core registry" name))
               ;; Janet writes a boot.janet function's bytecode, so the value read back is a new
               ;; closure: it behaves as the original but is not = to it.
               (push! (lambda args (apply v args)))))]
          [(and (fx= lead LB-FIBER)   ; janetc's identity record: flags, frame, then the 254 byte
                (let ([p (fx+ pos 1)])
                  (guard (c [#t #f])
                    (let* ([save pos] [_ (set! pos p)] [_ (readint)] [_ (readint)]
                           [r (and (fx< pos end) (fx= (bytevector-u8-ref bv pos) live-marker))])
                      (set! pos save) r))))
           (set! pos (fx+ pos 1))
           (let* ([flags (readint)] [frame (readint)])
             (set! pos (fx+ pos 1))
             (let* ([token (readint)] [id (readint)] [v (and (eqv? token live-token) (live-ref id))])
               (unless v (jfail "cannot unmarshal a fiber marshalled by identity (it was suspended in native code or running) outside the program image that wrote it, or after it was collected"))
               (unless (jfiber? v) (jfail "invalid live object"))
               (push! v)))]
          [(fx= lead LB-FIBER)   ; marsh.c unmarshal_one_fiber
           (set! pos (fx+ pos 1))
           (fiber!)]
          [(and (fx= lead LB-FUNCTION)
                (fx< (fx+ pos 2) end) (fx= (bytevector-u8-ref bv (fx+ pos 2)) live-marker))
           (set! pos (fx+ pos 1))
           (let* ([n (readint)] [_ (set! pos (fx+ pos 1))] [token (readint)] [id (readint)] [n2 (readint)]
                  [v (and (eqv? token live-token) (live-ref id))])
             (unless v (jfail "cannot unmarshal a function marshalled by identity (no bytecode: it had no compilable source form) outside the program image that wrote it, or after it was collected"))
             (unless (and (eqv? n n2) (eqv? n (free-count v))) (jfail "invalid function environment count"))
             (unless (procedure? v) (jfail "invalid live object"))
             (push! v))]
          [(fx= lead LB-FUNCTION)
           (set! pos (fx+ pos 1))
           (let ([len (readnat)])
             (when (fx> len 255) (jfail "invalid function - too many environments (~a)" len))
             (let-values ([(f cell) (bc-make-function/pending)])
               (push! f)
               (let ([def (read-def!)])
                 (unless (fx= (vector-length (bcdef-environments def)) len)
                   (jfail "invalid function - env count ~a does not match funcdef (~a)" len (vector-length (bcdef-environments def))))
                 (let ([envs (make-vector len)])
                   (do ([i 0 (fx+ i 1)]) ((fx= i len)) (vector-set! envs i (read-env!)))
                   (set-car! cell def) (set-cdr! cell envs)
                   f))))]
          [(fx= lead LB-ABSTRACT) (set! pos (fx+ pos 1)) (abstract!)]
          [(or (fx= lead LB-REFERENCE) (fx= lead LB-ARRAY) (fx= lead LB-ARRAY-WEAK) (fx= lead LB-TUPLE)
               (fx= lead LB-STRUCT) (fx= lead LB-STRUCT-PROTO) (fx<= LB-TABLE lead LB-TABLE-PROTO)
               (fx<= LB-TABLE-WEAKK lead LB-TABLE-WEAKKV-PROTO))
           (set! pos (fx+ pos 1))
           (let ([n (readnat)])
             (unless (fx= lead LB-REFERENCE) (when (fx> n 0) (eos! (fx+ pos (fx- n 1)))))
             (cond
               [(fx= lead LB-REFERENCE)
                (when (fx>= n nlookup) (jfail "invalid reference ~a" n))
                (hashtable-ref lookup n jnil)]
               [(or (fx= lead LB-ARRAY) (fx= lead LB-ARRAY-WEAK))
                (let* ([v (make-vector n jnil)] [a (push! (make-jarray v n))])
                  (when (fx= lead LB-ARRAY-WEAK) (weak-register! a))
                  (do ([i 0 (fx+ i 1)]) ((fx= i n) a) (vector-set! v i (one))))]
               [(fx= lead LB-TUPLE)
                (let* ([flag (readint)] [v (make-vector n jnil)])
                  (do ([i 0 (fx+ i 1)]) ((fx= i n)) (vector-set! v i (one)))
                  ;; JANET_TUPLE_FLAG_BRACKETCTOR is bit 16 of the flags, bit 0 on the wire.
                  (push! (if (fx= 1 (fxand flag 1)) (vector->immutable-vector v) v)))]
               [(or (fx= lead LB-STRUCT) (fx= lead LB-STRUCT-PROTO))
                (let ([p (and (fx= lead LB-STRUCT-PROTO) (expect-dict (one) struct? "struct"))] [s (struct-begin n)])
                  (do ([i 0 (fx+ i 1)]) ((fx= i n)) (let* ([k (one)] [v (one)]) (struct-put! s k v #t)))
                  (let ([s (struct-end s)])
                    (when p (jdict-proto-set! s p))
                    (push! s)))]
               [else
                (let* ([proto? (memv lead (list LB-TABLE-PROTO LB-TABLE-WEAKK-PROTO LB-TABLE-WEAKV-PROTO LB-TABLE-WEAKKV-PROTO))]
                       [t (push! (cond [(memv lead (list LB-TABLE-WEAKK LB-TABLE-WEAKK-PROTO)) ($table/weak-keys n)]
                                       [(memv lead (list LB-TABLE-WEAKV LB-TABLE-WEAKV-PROTO)) ($table/weak-values n)]
                                       [(memv lead (list LB-TABLE-WEAKKV LB-TABLE-WEAKKV-PROTO)) ($table/weak n)]
                                       [else (sized-table n)]))])
                  (when proto? ($table/setproto t (expect-dict (one) table? "table")))
                  (do ([i 0 (fx+ i 1)]) ((fx= i n) t) (let* ([k (one)] [v (one)]) ($put t k v))))]))]
          [else (jfail "unknown byte ~x at index ~a" lead pos)])))
    (one))
  ;; env-lookup (marsh.c janet_env_lookup): symbol -> :value (or :ref) of each entry, through
  ;; the prototype chain.
  (define ($env-lookup env)
    (unless (table? env) (jfail "bad slot #0, expected table, got ~a" ($describe env)))
    (let ([out (sized-table (dict-count env))])
      (let loop ([e env])
        (when e
          (made-each e
            (lambda (k entry)
              ;; An outer environment's value replaces an inner one's (janet_env_lookup_into).
              (when (symbol? k)
                (let ([v (if (jdict? entry)
                             (let ([v (table-lookup entry ($kw "value") jnil)]) (if (eq? v jnil) (table-lookup entry ($kw "ref") jnil) v))
                             jnil)])
                  ($put out k v)))))
          ;; The registry has the values of the core names whose entries are not made.
          (if (eq? e $root-env)
              (begin
                (fill-core-registry!)
                (dict-each $load-image-dict (lambda (k v) (tset! out k v))))
              (loop (jdict-proto e)))))
      out))
  (jdict-kind-set! $root-env root-entries))
