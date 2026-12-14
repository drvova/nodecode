#!chezscheme
;; (janetc reader): Janet source text -> forms in the runtime value model.
;;
;; Form encoding: (...) -> list, [...] -> vector (tuple), symbols -> symbols, :kw -> jkw,
;; true/false/nil -> #t/#f/(void). As in Janet, {..} @{..} @[..] @".." read as real structs,
;; tables, arrays and buffers whose contents are still unevaluated forms, so macros see
;; ordinary values. 'x ~x ,x ;x -> (quote x) (quasiquote x) (unquote x) (splice x);
;; |body -> (short-fn body). Integer literals beyond +/-2^53 read as flonums, as Janet's doubles.
(library (janetc reader)
  (export read-janet-file read-janet-string)
  (import (chezscheme) (janet runtime))

  (define (symbol-char? c)
    (or (char-alphabetic? c) (char-numeric? c)
        (memv c '(#\! #\$ #\% #\& #\* #\+ #\- #\. #\/ #\: #\< #\= #\> #\? #\@ #\^ #\_ #\|))
        (char>? c #\x7f)))

  (define (read-janet-string src name)
    (let ([n (string-length src)] [pos 0] [line 1])
      (define (fail msg) (error 'janet-read (format "~a:~a: ~a" name line msg)))
      (define (peek) (if (< pos n) (string-ref src pos) #f))
      (define (next!) (let ([c (string-ref src pos)]) (set! pos (+ pos 1)) (when (char=? c #\newline) (set! line (+ line 1))) c))
      (define (skip-ws!)
        (let ([c (peek)])
          (cond [(not c) (void)]
                [(char-whitespace? c) (next!) (skip-ws!)]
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
                     (let ([e (next!)])
                       (case e
                         [(#\n) (write-char #\newline out)] [(#\t) (write-char #\tab out)]
                         [(#\r) (write-char #\return out)] [(#\0) (write-char #\nul out)]
                         [(#\e) (write-char (integer->char 27) out)] [(#\f) (write-char (integer->char 12) out)]
                         [(#\v) (write-char (integer->char 11) out)]
                         [(#\") (write-char #\" out)] [(#\\) (write-char #\\ out)]
                         [(#\x) (write-char (integer->char (hex-digits 2)) out)]
                         ;; \u and \U name a code point; the string holds its UTF-8 bytes.
                         [(#\u) (put-string out (bv->s (string->utf8 (string (integer->char (hex-digits 4))))))]
                         [(#\U) (put-string out (bv->s (string->utf8 (string (integer->char (hex-digits 6))))))]
                         [else (fail (format "bad escape \\~a" e))])
                       (loop))]
                    [else (write-char c out) (loop)])))))
      (define (hex-digits k)
        (let ([s (make-string k)])
          (do ([i 0 (+ i 1)]) ((= i k)) (string-set! s i (next!)))
          (or (string->number s 16) (fail "bad hex escape"))))
      ;; `...` long strings: the opening run of backticks must be matched exactly.
      (define (read-long-string)
        (let ([ticks (let loop ([k 0]) (if (eqv? (peek) #\`) (begin (next!) (loop (+ k 1))) k))])
          (let ([delim (make-string ticks #\`)] [start pos])
            (let loop ()
              (cond [(> (+ pos ticks) n) (fail "unterminated long string")]
                    [(string=? (substring src pos (+ pos ticks)) delim)
                     (let ([s (substring src start pos)])
                       (do ([i 0 (+ i 1)]) ((= i ticks)) (next!))
                       s)]
                    [else (next!) (loop)])))))
      (define (read-token)
        (let ([start pos])
          (let loop () (let ([c (peek)]) (when (and c (symbol-char? c)) (next!) (loop))))
          (substring src start pos)))
      (define (parse-atom tok)
        (cond
          [(string=? tok "true") #t]
          [(string=? tok "false") #f]
          [(string=? tok "nil") jnil]
          [(and (> (string-length tok) 0) (char=? (string-ref tok 0) #\:)) ($kw (substring tok 1 (string-length tok)))]
          [(parse-number tok) => (lambda (x) x)]
          [else (string->symbol tok)]))
      (define (parse-number tok)
        (let* ([clean (list->string (remp (lambda (c) (char=? c #\_)) (string->list tok)))]
               [len (string-length clean)]
               [body-start (if (and (> len 0) (memv (string-ref clean 0) '(#\- #\+))) 1 0)])
          (and (> len body-start)
               (or (char-numeric? (string-ref clean body-start))
                   (and (char=? (string-ref clean body-start) #\.) (> len (+ body-start 1))
                        (char-numeric? (string-ref clean (+ body-start 1)))))
               (let ([sign (if (char=? (string-ref clean 0) #\-) -1 1)]
                     [digits (substring clean body-start len)])
                 (cond
                   [(and (> (string-length digits) 2) (string-ci=? (substring digits 0 2) "0x"))
                    (let ([v (string->number (substring digits 2 (string-length digits)) 16)]) (and v (* sign v)))]
                   [(let ([r (memv #\r (string->list digits))]) r)
                    (let* ([cs (string->list digits)] [idx (- (length cs) (length (memv #\r cs)))]
                           [radix (string->number (substring digits 0 idx))]
                           [v (and radix (string->number (substring digits (+ idx 1) (string-length digits)) radix))])
                      (and v (* sign v)))]
                   [else (let ([v (string->number clean 10)]) (and v (real? v) (jnorm v)))])))))
      (define (prefixed tag) (list tag (read-form)))
      (define (dict make items)
        (when (odd? (length items)) (fail "struct/table literal needs an even number of forms"))
        (apply make items))
      (define (read-form)
        (skip-ws!)
        (let ([c (peek)])
          (cond
            [(not c) (fail "unexpected end of input")]
            [(char=? c #\() (next!) (read-seq #\))]
            [(char=? c #\[) (next!) (list->vector (read-seq #\]))]
            [(char=? c #\{) (next!) (dict $make-struct (read-seq #\}))]
            [(char=? c #\") (next!) (read-string-lit)]
            [(char=? c #\`) (read-long-string)]
            [(char=? c #\') (next!) (prefixed 'quote)]
            [(char=? c #\~) (next!) (prefixed 'quasiquote)]
            [(char=? c #\,) (next!) (prefixed 'unquote)]
            [(char=? c #\;) (next!) (prefixed 'splice)]
            [(char=? c #\|) (next!) (prefixed 'short-fn)]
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
        (if (peek) (loop (cons (read-form) acc)) (reverse acc)))))

  (define (read-janet-file path)
    ;; Source is read as bytes, one character per byte, like every Janet string.
    (read-janet-string (let ([b (call-with-port (open-file-input-port path) get-bytevector-all)])
                         (if (eof-object? b) "" (bv->s b)))
                       path)))
