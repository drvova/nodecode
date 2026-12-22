# Macro heavy DSLs: a test framework, a state machine compiler, a query language, a pipeline macro.
(var- current-suite nil)
(def- results @{:pass 0 :fail 0 :names @[]})

(defmacro is [form &opt msg]
  (with-syms [v l r]
    (if (and (tuple? form) (= 3 (length form)) (index-of (first form) ['= 'not= '< '> 'deep=]))
      (let [[op a b] form]
        ~(let [,l ,a ,r ,b]
           (if (,op ,l ,r)
             (++ (results :pass))
             (do (++ (results :fail))
               (print "    FAIL " ,(string/format "%q" form) ": " (string/format "%q vs %q" ,l ,r) ,(if msg ~(string " -- " ,msg) ""))))))
      ~(let [,v ,form]
         (if ,v (++ (results :pass))
           (do (++ (results :fail)) (print "    FAIL " ,(string/format "%q" form) ,(if msg ~(string " -- " ,msg) ""))))))))

(defmacro thrown? [pat & body]
  ~(let [[ok err] (protect ,;body)]
     (if ok (do (++ (results :fail)) (print "    FAIL nothing thrown by " ,(string/format "%q" (tuple ;body))))
       (is (string/find ,pat (string err))))))

(defmacro deftest [name & body]
  (def fname (symbol "test-" name))
  ~(upscope
     (defn ,fname [] ,;body)
     (array/push (results :names) ,(string name))
     (put results ,(keyword name) ,fname)))

(defn run-tests []
  (each n (results :names)
    (print "  " n)
    ((results (keyword n))))
  (printf "%d passed, %d failed" (results :pass) (results :fail)))

# --- state machine -------------------------------------------------------------
(defmacro defmachine
  "(defmachine name :start state (state event -> next & actions)...)"
  [name _ start & rules]
  (def by-state (group-by first rules))
  (def m (gensym))
  (def ev (gensym))
  (def ctx (gensym))
  (def clauses
    (mapcat (fn [st]
              [st ~(case ,ev
                     ,;(mapcat (fn [[_ event _ next & actions]]
                                 [event ~(do ,;(map |~(,$ ,ctx) actions) (put ,m :state ,next) true)])
                               (by-state st))
                     false)])
            (sort (keys by-state))))
  ~(defn ,name [,ctx]
     (def ,m @{:state ,start :rejected 0})
     (put ,m :send (fn [_ ,ev]
                     (def ok (case (,m :state) ,;clauses false))
                     (unless ok (++ (,m :rejected)))
                     ok))
     ,m))

(def trail @[])
(defmachine door :start :closed
  (:closed :open -> :opened |(array/push $ :creak))
  (:closed :lock -> :locked |(array/push $ :click))
  (:locked :unlock -> :closed)
  (:opened :close -> :closed |(array/push $ :bang) |(array/push $ :echo)))

# --- query DSL -------------------------------------------------------------------
(defmacro from [binding source & clauses]
  (var body nil)
  (var where nil)
  (var order nil)
  (var limit nil)
  (loop [[k v] :in (partition 2 clauses)]
    (case k
      :where (set where (if where ['and where v] v))
      :select (set body v)
      :order-by (set order v)
      :limit (set limit v)
      (errorf "unknown clause %v" k)))
  (def src (if order ~(sort-by (fn [,binding] ,order) (array ,;[(tuple 'splice source)])) source))
  (def q ~(seq [,binding :in ,src ,;(if where [:when where] [])] ,(or body binding)))
  (if limit ~(take ,limit ,q) q))

(def people [{:name "ann" :age 31 :dept :eng} {:name "bob" :age 25 :dept :ops}
             {:name "cyd" :age 40 :dept :eng} {:name "dee" :age 19 :dept :ops}])

# --- anaphoric and control macros -------------------------------------------------
(defmacro aif [test then &opt else] ~(let [it ,test] (if it ,then ,else)))
(defmacro while-let [[name expr] & body] ~(while (def ,name ,expr) ,;body))
(defmacro cond-pipe [x & steps]
  (reduce (fn [acc [c f]] ~(let [$x ,acc] (if ,c (,f $x) $x))) x (partition 2 steps)))
(defmacro unroll [n sym & body] ~(do ,;(seq [i :range [0 n]] ~(let [,sym ,i] ,;body))))
(defmacro defenum [& names] ~(upscope ,;(map (fn [i n] ~(def ,n ,i)) (range (length names)) names)))
(defenum RED GREEN BLUE)
(defmacro my-or [& xs] (case (length xs) 0 nil 1 (first xs) (with-syms [t] ~(let [,t ,(first xs)] (if ,t ,t (my-or ,;(drop 1 xs)))))))
(defmacro bench-name [f] ~(,string ,(string f) "/" (,length ,(string f))))
(defmacro break-when [c] ~(if ,c (break)))
(def table-of (comptime (tabseq [i :range [0 5]] i (* i i i))))

(deftest arithmetic
  (is (= 4 (+ 2 2)))
  (is (= 5 (+ 2 2)) "on purpose")
  (is (deep= @[1 2] (array 1 2)))
  (is (even? 3))
  (thrown? "could not find method" (+ 1 :a))
  (thrown? "x" 1))
(deftest machine
  (def d (door trail))
  (is (:send d :open))
  (is (= :opened (d :state)))
  (is (not (:send d :lock)))
  (each e [:close :lock :open :unlock :open] (:send d e))
  (is (= 2 (d :rejected)))
  (is (deep= trail @[:creak :bang :echo :click :creak])))
(deftest query
  (is (deep= @["ann" "cyd"] (from p people :where (= (p :dept) :eng) :select (p :name))))
  (is (deep= @["dee" "bob" "ann"] (from {:name n :age a} people :order-by a :where (> a 10) :where (< a 40) :select n)))
  (is (= 1 (length (from p people :limit 1 :select p)))))
(deftest control
  (is (= 6 (aif (find |(> $ 5) [1 6 9]) it)))
  (def xs @[1 2 3])
  (var total 0)
  (while-let [x (array/pop xs)] (+= total x))
  (is (= 6 total))
  (is (= 21 (cond-pipe 10 (> $x 5) |(* 2 $) (even? $x) inc)))
  (def out @[])
  (unroll 3 i (array/push out (* i 10)))
  (is (deep= out @[0 10 20]))
  (is (= 2 BLUE))
  (is (= 7 (my-or nil false 7 (error "not reached"))))
  (is (= (bench-name string/join) "string/join/11"))
  (is (= 64 (table-of 4)))
  (var n 0)
  (forever (++ n) (break-when (= n 5)))
  (is (= n 5))
  (each i (range 10) (break-when (> i 3)) (set n (+ n i)))
  (is (= n 11)))
(run-tests)
(print (string/format "%q" (macex1 '(aif x y z))))
(print (string/format "%j" (macex '(break-when (when a b)))))
