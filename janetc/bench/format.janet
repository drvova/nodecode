# String building: format, join, replace, buffer pushes.
(var total 0)
(for r 0 25
  (def lines @[])
  (for i 0 3000
    (array/push lines (string/format "%05d|%-10s|%8.3f|%x" i (string "n" (% i 97)) (/ i 7) i)))
  (def s (string/join lines "\n"))
  (def t (string/replace-all "|" ", " s))
  (+= total (length t))
  (def b @"")
  (each l lines (buffer/push b (string/reverse (string/ascii-upper l)) "\n"))
  (+= total (length (string/find-all "N" b)))
  (def html @"")
  (for i 0 3000 (buffer/push html "<li class=\"" (if (even? i) "even" "odd") "\">" (string i) "</li>"))
  (+= total (length html)))
(print total)
