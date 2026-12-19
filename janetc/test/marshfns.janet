# Core functions marshal by name through the core registry (marsh.c LB_REGISTRY).
(pp (marshal identity make-image-dict))
(pp (marshal [1 map] make-image-dict))
(print (= identity (unmarshal (marshal identity make-image-dict) load-image-dict)))
(print (= string/format (unmarshal (marshal string/format make-image-dict) load-image-dict)))
(print (get make-image-dict reduce))
(print (= (get load-image-dict 'peg/match) peg/match))
# Without a registry: a janetc record, read back by name.
(print (= + (unmarshal (marshal +))))
(def p (-> ~(/ (<- "abc") ,identity) peg/compile marshal unmarshal))
(pp (peg/match p "abc"))
(def p2 (-> ~(cmt (<- "abcdf") ,identity) peg/compile marshal unmarshal))
(pp (peg/match p2 "abcdf"))
# Images carry core functions.
(def img (load-image (make-image @{:f map :g [identity 1]})))
(print (= (img :f) map))
(print (= (get-in img [:g 0]) identity))
# User closures marshal by identity within the program.
(print (first (protect (marshal (fn [x] x)))))
(print (first (protect (unmarshal @"\xD7\xFF\x03zzz"))))
