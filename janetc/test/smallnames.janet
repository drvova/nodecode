# module/expand-path, debug, trace/untrace, def/defn binding metadata, :current-file and
# :executable (corelib.c, specials.c, boot.janet).
(print (string/has-suffix? "smallnames.janet" (dyn :current-file)))
(print (string? (dyn :executable)))
(print (= (dyn *current-file*) (dyn :current-file)))

(with-dyns [:current-file "some-dir/some-file" :syspath "/sys/lib"]
  (each [p t] [["abc" ":cur:/:all:"] ["./abc" ":cur:/:all:"] ["abc/def.txt" ":cur:/:name:"]
               ["abc/def.txt" ":cur:/:dir:/sub/:name:"] ["/abc/../def.txt" ":all:"]
               ["abc/../def.txt" ":all:"] ["../def.txt" ":all:"]
               ["../././././abcd/../def.txt" ":all:"] ["hello" ":sys:/:all:.janet"]
               ["a//b" ":all:"] ["x/y" ":@all:"]]
    (print (module/expand-path p t))))
(with-dyns [:current-file "top" :foo "/opt/foo"]
  (print (module/expand-path "x" ":cur:/:all:"))
  (print (module/expand-path "@foo/bar" ":@all:")))
(print (type (module/expand-path "a" ":all:")))

# debug: the fiber stops with status :debug and resumes from there.
(var n 0)
(def f (fiber/new (fn [] (++ n) (def r (debug :d)) (++ n) r) :d))
(print (resume f) " " (fiber/status f) " " n)
(print (resume f :back) " " (fiber/status f) " " n)

# trace prints each call of a traced function to (dyn :err) until untraced.
(defn add3 [a b c] (+ a b c))
(def log @"")
(print (= add3 (trace add3)))
(with-dyns [*err* log]
  (add3 1 2 3)
  ((fn named [x &opt y] x) "s")
  (untrace add3)
  (add3 4 5 6))
(prin log)
(def g (trace (fn named [x &opt y] [x y])))
(with-dyns [*err* log] (g "s" @[1]))
(prin log)

# Top-level definitions are entries of the root environment.
(def plain 1)
(def tagged :a-tag "a doc" {:k [1 2]} 2)
(defn documented {:baz :quux} "Adds one." [x &opt y] (+ x 1))
(defn bare [] nil)
(print (get (dyn 'plain) :value))
(def e (dyn 'tagged))
(print (e :value) " " (e :a-tag) " " (e :doc) " " (get-in e [:k 1]))
(print (get (dyn 'documented) :baz))
(print (get (dyn 'documented) :doc))
(print (= documented (get (dyn 'documented) :value)))
(print (describe (get (dyn 'bare) :doc)))
(let [local 1] (print (nil? (dyn 'local))))
