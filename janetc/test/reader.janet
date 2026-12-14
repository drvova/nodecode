# Reader: long-string reindent, number syntax, short-fn $N, runtime parse.
(def s ```
     ab
       c
     ```)
(pp s)
(pp ```
    one
      two

    ```)
(pp ``
x``)
(def t `
  a
 b
`)
(pp t)
(pp @``
     buf
     ``)
(pp [0xf&1fffFFFF 16r1&2 2r101 1e3 1.5 -0x10 1_000 0x1p4 36rZz 0.25 .5])
(pp (|(+ $0 $10) ;(range 11)))
(pp (|(+ $0 $99) ;(range 100)))
(pp (parse "(+ 1 2)"))
(pp (parse "[1 :a \"s\" @{:k 2}]"))
(pp (parse-all "1 2 sym"))
(pp (parse @"0xff"))
(pp (try (parse "") ([e] e)))
(pp (try (parse "(1 2") ([e] :err)))
