# Buffer building, string slicing and searching.
(def b @"")
(for i 0 100000 (buffer/push-string b "abc" (string i) ","))
(def s (string b))
(var n 0)
(for i 0 2000 (set n (+ n (length (string/slice s i (+ i 50))))))
(print (length s) " " n " " (length (string/split "," s)) " " (string/find "99999," s))
