#!chezscheme
;; (janetc reader): Janet source text -> forms in the runtime value model.
;;
;; Form encoding: (...) -> list, [...] -> immutable vector (a bracket tuple; [] a fresh vector), symbols -> symbols, :kw -> jkw,
;; true/false/nil -> #t/#f/(void). As in Janet, {..} @{..} @[..] @".." read as real structs,
;; tables, arrays and buffers whose contents are still unevaluated forms, so macros see
;; ordinary values. 'x ~x ,x ;x -> (quote x) (quasiquote x) (unquote x) (splice x);
;; |body -> (short-fn body). Integer literals beyond +/-2^53 read as flonums, as Janet's doubles.
;; A :s or :u suffix (-258:s, 0xff:u) reads an int/s64 or int/u64 box (strtod.c janet_scan_numeric).
(library (janetc reader)
  (export read-janet-file read-janet-string read-janet-program)
  (import (chezscheme) (janet runtime))

  (define (read-janet-string src name)
    (janet-read src name (lambda (msg) (error 'janet-read msg))))

  ;; Source is read as bytes, one character per byte, like every Janet string.
  (define (file-text path)
    (let ([b (call-with-port (open-file-input-port path) get-bytevector-all)])
      (if (eof-object? b) "" (bv->s b))))

  (define (read-janet-file path) (read-janet-string (file-text path) path))

  ;; A program's or module's forms. One that does not record its own position, as a symbol or an
  ;; array, is (|janetc at| (line . column) form). Janet runs the forms before a parse error, so the error
  ;; stands as a last form, (|janetc parse error| line column message), which the lowering reports.
  (define (read-janet-program path)
    (let ([src (file-text path)] [done (box '())])
      (call/cc
        (lambda (k)
          (janet-read src path
                      (lambda (msg)
                        (let ([e (or (parse-error-place src) (list -1 -1 msg))])
                          (k (append (reverse (unbox done)) (list (cons '|janetc parse error| e))))))
                      done))))))
