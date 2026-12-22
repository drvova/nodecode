# dofile with its options, and two programs over it and run-context: a test runner and a
# reader of configuration files.
(def d (string (os/getenv "JANETC_TEST_TMP" ".") "/df1-"))
(defn w [n s] (def p (string d n ".janet")) (spit p s) p)
(defn clean [x] (if (string? x) (string/replace-all d "D/" x) x))
(defn try* [f] (def r (protect (f))) (print (r 0) " " (if (r 0) (type (r 1)) (clean (if (string? (r 1)) (r 1) (string/format "%q" (r 1)))))))
(try* (fn [] (dofile (w "a" "(print :one)\n(print :two)\n(nope)\n(print :no)"))))
(try* (fn [] (dofile (w "b" "(print :one)\n(print :two)\n(print (+ 1 2)"))))
(try* (fn [] (dofile (w "c" "(print :one)\n(error {:a 1})\n(print :no)"))))
(try* (fn [] (dofile (w "d" "(print :one)\n(do (print :before) (print (type (yield 5))) (print :after))\n(print :no)"))))
(try* (fn [] (dofile (w "e" "(print :one)\n(quit 5)\n(print :no)"))))
(pp (dofile (w "e" "(print :one)\n(quit 5)\n(print :no)")))
(def e (dofile (w "f" "(def x 10)\n(defn f [] (inc x))\n(def- p 3)\n(print (= (dyn :current-file) (dyn :source)))") :env (make-env)))
(pp (map |(if (string? $) (clean $) $) (sorted (keys e))))
(pp (map |(if (string? $) (clean $) $) (get-in e ['f :source-map])))
(try* (fn [] (dofile "no-such-file.janet")))
(def f (file/open (w "g" "(print :in-g (dyn :current-file))(def q 3)") :rb))
(def ge (dofile f))
(pp (get-in ge ['q :source-map]))
(pp (= f (ge :source)))
(file/close f)
(def pg (w "h" "(def a 1) (+ a 1)"))
(def seen @[])
(dofile pg :evaluator (fn [t src env where] (array/push seen [src (clean where) (env :current-file)]) (t)) :source "renamed" :expander (fn [x] (array/push seen x) x))
(pp seen)
(dofile pg :read (let [q @['(print "read!") '(quit)]] (fn [env where] (def x (q 0)) (array/remove q 0) x)))
(def bad (w "i" "(def a 1)\n(defmacro m [x] (error (string \"mac \" x)))\n(m 4)"))
(try* (fn [] (dofile bad)))
(def warned (w "j" "(def map 1)\n(defmacro zz [] 1)\n(def zz 2)(print :warned)"))
(dofile warned)
(def fib (fiber/new (fn [] (dofile (w "k" "(do (yield 1) (yield 2) (print :end))\n(print :no)")) :ret) :yie))
(print (type (resume fib))) (pp (fiber/status fib))
(each x ["a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k"] (os/rm (string d x ".janet")))
(pp (with-dyns [:module-make-env (fn [] (make-env (table/setproto @{'injected @{:value 9}} root-env)))] (def p (w "l" "(print injected)")) (dofile p) (os/rm p)))
(eval-string "(def u 1)(print u)")
(pp (eval-string "1 2 3"))
(pp (protect (eval-string "(print :x) (")))
(def root (string (os/getenv "JANETC_TEST_TMP" ".") "/dofiles"))
(defn file [path text]
  (def parts (string/split "/" path))
  (var dir root)
  (each p (slice parts 0 -2) (set dir (string dir "/" p)) (os/mkdir dir))
  (spit (string root "/" path) text))
(os/mkdir root)
(file "t/tests/a.janet"
```
(deftest "adds" (is (= 3 (+ 1 2))) (is (= 1 1)))
(deftest "fails" (is (= 3 (+ 1 1))) (is (string/find "z" "abc")))
(deftest "errors" (error "inner"))
```)
(file "t/tests/b.janet"
```
(import ../api)
(deftest "uses module" (is (table? api/registry)))
(def x (undefined-thing 1))
(deftest "never" (is false))
```)
(file "t/tests/c.janet"
```
(deftest "ok" (is true))
(error "top level")
```)
(file "t/tests/d.janet"
```
(deftest "before" (is true))
)
(deftest "after" (is true))
```)
(file "t/api.janet"
```
(def registry @{})
(defn register [name f] (put registry name f))
(defmacro defplugin [name & body] ~(,register ,(string name) (fn [s] ,;body)))
```)
(file "t/conf.janet"
```
# config
(def base 8000)
(set-option :port (+ base 80))
(section "db" :host "localhost" :pool (* 2 4))
{:raw true}
(include "more")
(def name (string "app-" (os/getenv "NOPE" "x")))
```)
(file "t/more.janet"
```
(set-option :more true)
(section "cache" :size base)
```)
(os/cd root)
# A test runner.
(def results @[])
(var current nil)
(defn check [ok form] (array/push results [current (if ok :pass :fail) (string/format "%q" form)]) ok)
(defmacro is [form] ~(,check ,form ',form))
(defmacro deftest [name & body]
  ~(do (,(fn [n] (set current n)) ,name)
     (try (do ,;body) ([e f] (,(fn [n e] (array/push results [n :error e])) ,name e)))))
(defn run-file [path]
  (def env (make-env))
  (put env 'is (dyn 'is)) (put env 'deftest (dyn 'deftest))
  (array/clear results)
  (def r (protect (dofile path :env env)))
  (printf "%s: %q" path (if (r 0) :done (r 1)))
  (each x results (printf "  %q" x)))
(each f ["a" "b" "c" "d"] (run-file (string "t/tests/" f ".janet")))
# the same by run-context, going on after errors
(defn run-ctx [path]
  (def env (make-env))
  (put env 'is (dyn 'is)) (put env 'deftest (dyn 'deftest))
  (array/clear results)
  (def f (file/open path :rb))
  (def errs @[])
  (def ret (run-context {:env env :source path
     :chunks (fn [buf p] (file/read f :line buf))
     :on-compile-error (fn [msg fib where line col] (array/push errs [:compile msg where line col]))
     :on-parse-error (fn [p where] (array/push errs [:parse (parser/error p) where (parser/where p)]))
     :on-status (fn [fib x] (when (not= :dead (fiber/status fib)) (array/push errs [(fiber/status fib) x])))}))
  (file/close f)
  (pp (= ret env))
  (each x results (printf "  %q" x))
  (each x errs (printf "  %q" x)))
(each f ["a" "b" "c" "d"] (print f) (run-ctx (string "t/tests/" f ".janet")))
# Configuration files.
(defn read-config [path]
  (def cfg @{})
  (def env (make-env root-env))
  (defn bind [name f &opt macro] (put env name @{:value f :macro macro}))
  (defn load [p]
    (dofile p :env env
      :evaluator (fn [thunk source e where]
                   (def v (thunk))
                   (if (struct? v) (merge-into cfg v))
                   v)
      :expander (fn [x] (if (and (tuple? x) (= (first x) 'section)) ['set-option (keyword (x 1)) (struct ;(drop 2 x))] x))))
  (bind 'set-option (fn [k v] (put cfg k v) nil))
  (bind 'include (fn [n] (load (string "t/" n ".janet")) nil))
  (load path)
  (eachp [k v] env (when (and (symbol? k) (not (function? (v :value)))) (put cfg (keyword k) (v :value))))
  cfg)
(def c (read-config "t/conf.janet"))
(each k (sort (keys c)) (printf "%q %q" k (c k)))
# sandboxed: only given names
(defn restricted [text names]
  (def env (table/setproto @{} (tabseq [n :in names] n (dyn n))))
  (var out @[])
  (var sent false)
  (run-context {:env env :source :cfg
                :chunks (fn [buf p] (unless sent (set sent true) (buffer/push buf text)))
                :on-compile-error (fn [m f w l c] (array/push out [:bad m l c]))
                :on-status (fn [f v] (array/push out v))})
  out)
(pp (restricted "1 (os/exit 3) [1 :a]" []))
(pp (restricted "(def a 1) (string a)" ['+]))
# read forms only
(def forms @[])
(var left [1 'x "s"])
(run-context {:env @{} :read (fn [env where] (def f (first left)) (set left (drop 1 left)) (if (empty? left) (put env :exit true)) f)
              :on-compile-error (fn [m & _] (array/push forms m))
              :on-status (fn [f v] (array/push forms v))})
(pp forms)
