# import, use and require of files written as the program runs, and what a program that changes
# module/paths, module/loaders and module/cache makes of them.
(def root (string (os/getenv "JANETC_TEST_TMP" ".") "/modrun"))
(defn file [path text]
  (def parts (string/split "/" path))
  (var dir root)
  (each p (slice parts 0 -2) (set dir (string dir "/" p)) (os/mkdir dir))
  (spit (string root "/" path) text))
(os/mkdir root)
(file "m/util.janet"
```
(defn f [x] (+ x 1))
(def k 10)
(var n 0)
(defn inc! [] (++ n))
(defmacro tw [x] ~(do ,x ,x))
```)
(file "m/other.janet"
```
(defn f [x] (* x 100))
(def k 20)
(def extra :extra)
```)
(file "m/lib/pk.janet"
```
(defn who [] :lib)
```)
(file "m/lib2/pk.janet"
```
(defn who [] :lib2)
```)
(file "m/data.cfg"
```
{:a 1 :b 2}
```)
(file "t/api.janet"
```
(def registry @{})
(defn register [name f] (put registry name f))
(defmacro defplugin [name & body] ~(,register ,(string name) (fn [s] ,;body)))
```)
(file "t/plugins/upper.janet"
```
(def info {:name "upper" :order 2})
(defn transform [s] (string/ascii-upper s))
(defn- hidden [] :no)
```)
(file "t/plugins/rev.janet"
```
(use ../api)
(register "rev" string/reverse)
(def info {:name "rev" :order 1})
(defn transform [s] (string/reverse s))
```)
(file "t/plugins/broken.janet"
```
(def info {:name "broken"})
(defn transform [s] (string/revers s))
```)
(file "t/plugins/fails.janet"
```
(import ../api :as api)
(api/register "fails" identity)
(error {:code 7})
```)
(file "t/plugins/syntax.janet"
```
(def info {:name "syntax"})
(defn transform [s] (string s
```)
(file "t/tpl/page.tmpl"
```
<h1>{{ (string/ascii-upper title) }}</h1>
{% (each i items %}<li>{{ i }}</li>
{% ) %}<p>{{ (length items) }}</p>
```)
(file "t/tpl/bad.tmpl"
```
{{ (nope) }}
```)
(os/cd root)
# A plugin loader.
(import ./t/api)
(def dir "t/plugins")
(defn load-plugin [file]
  (def path (string "./" dir "/" (string/slice file 0 -7)))
  (def f (fiber/new (fn [] (require path)) :e))
  (def r (resume f))
  (if (= (fiber/status f) :error)
    (do (print "failed " file ": " (if (string? r) r (string/format "%q" r))) nil)
    r))
(def loaded @[])
(each file (sort (os/dir dir))
  (when-let [env (load-plugin file)]
    (array/push loaded [(module/value env 'info) (module/value env 'transform) (module/value env 'hidden)])))
(sort-by |(get-in $ [0 :order]) loaded)
(each [info tr hid] loaded (printf "%q %s %q" info (tr "abc") hid))
(pp (sort (keys api/registry)))
(eval '(api/defplugin twice (string s s)))
(eval-string "(import ./t/api :as a) (a/defplugin thrice (string s s s))")
(pp ((in api/registry "twice") "x")) (pp ((in api/registry "thrice") "x"))
(pp (sort (filter string? (keys module/cache))))
# reload
(def before (in module/cache "t/plugins/upper.janet"))
(put module/cache "t/plugins/upper.janet" nil)
(pp (= before (require "./t/plugins/upper")))
(pp (= (in module/cache "t/plugins/upper.janet") (require "./t/plugins/upper")))
(pp (= (in module/cache "t/plugins/upper.janet") (require "./t/plugins/upper" :fresh true)))
(use ./t/plugins/upper)
(pp (transform "z"))
# A template loader.
(defn compile-template [source name]
  (def buf @"(fn [args] (def {:title title :items items} args) (def out @\"\") ")
  (var pos 0)
  (while (< pos (length source))
    (def a (string/find "{{" source pos)) (def b (string/find "{%" source pos))
    (def start (cond (and a b) (min a b) a a b))
    (buffer/push buf (string/format "(buffer/push out %j) " (string/slice source pos (or start (length source)))))
    (if (nil? start) (break))
    (def expr? (= start a))
    (def end (string/find (if expr? "}}" "%}") source start))
    (def code (string/slice source (+ 2 start) end))
    (if expr? (buffer/push buf "(buffer/push out (string " code ")) ") (buffer/push buf code))
    (set pos (+ 2 end)))
  (buffer/push buf " (string out))")
  (def r (compile (parse buf) (make-env) name))
  (if (function? r) (r) (error (string name ": " (r :error)))))
(defn tmpl-loader [path args]
  (def f (compile-template (slurp path) path))
  @{'render @{:value f :doc "render"} :path path})
(put module/loaders :tmpl tmpl-loader)
(module/add-paths ".tmpl" :tmpl)
(import ./t/tpl/page)
(prin (page/render {:title "hello" :items [1 2 3]}))
(defn show [name data] (def m (require name)) (prin ((module/value m 'render) data)))
(show "./t/tpl/page" {:title "again" :items []})
(pp (protect (require "./t/tpl/bad")))
(pp (module/find "./t/tpl/page"))
(pp (in (in module/cache "t/tpl/page.tmpl") :path))
(import ./t/api)
(table/clear module/cache)
# custom loader by extension
(module/add-paths ".cfg" :cfg)
(put module/loaders :cfg (fn [path args] (def v (parse (slurp path))) (print "loading " path " " (length args)) @{'config @{:value v} 'path @{:value path :private true}}))
(import ./m/data)
(pp data/config)
(pp (get (curenv) 'data/path))
(import ./m/util)
(pp (util/f 1)) (pp util/n) (util/inc!) (pp util/n)
(set util/n 7) (pp util/n)
(defn g [] (util/f util/k))
(pp (g))
(pp (sorted (filter string? (keys module/cache))))
(import ./m/data :as d2)
(pp (= d2/config data/config))
(table/clear module/cache)
# preloaded and replaced modules
(put module/cache "virt" @{'v @{:value 42} 'm @{:macro true :value (fn [x] ~(+ 1 ,x))}})
(import virt)
(pp virt/v)
(put module/cache "m/util.janet" (dofile "m/other.janet"))
(import ./m/util)
(pp (util/f 1)) (pp util/k) (pp util/extra)
(put module/cache "m/util.janet" nil)
(import ./m/util :as u2)
(pp (u2/f 1)) (pp u2/k)
(defn lazy [] (import ./m/util :as u3) ((get-in (curenv) ['u3/f :value]) 5))
(pp (lazy))
(put module/cache "m/util.janet" @{'f @{:value (fn [x] :stub)}})
(pp (lazy))
(pp (protect (u2/f :a)))
(table/clear module/cache)
(setdyn :syspath "m/lib")
(import pk)
(pp (pk/who))
(setdyn :syspath "m/lib2")
(import pk :as p2)
(pp (p2/who))
(module/add-syspath "m")
(import util)
(pp (util/f 1))
(import /m/util :as u4)
(pp (u4/f 1))
(import @syspath/pk :as p5)
(pp (p5/who))
(import ./m/util :fresh true :as u6) (u6/inc!) (pp [u6/n u4/n util/n])
(use ./m/util)
(pp (f 1))
(pp (protect (require "nope")))
(table/clear module/cache)
# overriding dyns; loader option; env option
(import ./m/util)
(pp (util/f 1))
(with-dyns [:module-cache @{}] (import ./m/util :as x) (pp ((get-in (curenv) ['x/f :value]) 3)) (pp (keys (dyn :module-cache))))
(import foo :loader (fn [path args] (printf "loader %q %q" path (type (args 1))) @{'x @{:value 5}}))
(pp foo/x)
(def e (make-env)) (put e 'inj @{:value 3})
(spit "m/tmp_env.janet" "(def got (+ inj 1))")
(import ./m/tmp_env :env e)
(pp tmp_env/got)
(os/rm "m/tmp_env.janet")
(import ./m/util :evaluator (fn [t src env where] (when (= 'defn (first src)) (print "ev " (get src 1))) (t)) :fresh true :as ev)
(pp (ev/f 9))
