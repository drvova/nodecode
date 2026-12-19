# OS error messages read as Janet's: strerror(errno) text where Janet uses it.
(def missing (string (or (os/getenv "JANETC_TEST_TMP") "/tmp") "/errtext-no-such/file"))
(print (nil? (file/open missing :r)))
(def [ok err] (protect (file/open missing :rn)))
(print ok)
(print (string/replace missing "<path>" err))
# A port already bound: Janet tries every address and reports none bound.
(def s (net/listen "127.0.0.1" "18671"))
(def [ok2 err2] (protect (net/listen "127.0.0.1" "18671" :stream true)))
(print ok2 " " err2)
(:close s)
