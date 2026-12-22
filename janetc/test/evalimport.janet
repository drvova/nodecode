# Modules that eval while they are loaded, or have a macro that does, imported first inside a
# function, a when or a fiber and then at top level; and the environment an import fills.
(defn g [] (import ./modules/evalimp/macroeval :as mz) 1) (g)
(import ./modules/evalimp/macroeval :as mz) (pp [mz/z mz/two])
(import ./modules/evalimp/macroeval :fresh true :as mf) (pp [mf/z mf/two])
(when true (import ./modules/evalimp/macroeval :as qq))
(import ./modules/evalimp/macroeval :as qz) (pp qz/two)
(defn g2 [] (import ./modules/evalimp/evalmacro :as em) 1)
(import ./modules/evalimp/evalmacro :as em) (pp em/three) (g2)
(when (os/getenv "JANETC_NEVER_SET") (import ./modules/evalimp/evaldef :as ed))
(import ./modules/evalimp/evaldef :as ed) (pp [ed/a ed/b (ed/f) (ed/late)])
(import ./modules/evalimp/evaldef :as ef :fresh true) (pp [ef/a ef/b (ef/f) (ef/late)])
# the environment an import made inside a fiber fills
(each fl [:yi :yp :yei]
  (def f (fiber/new (fn [] (def r (import ./modules/evalimp/plain :as q)) (yield [(= r (curenv)) (table? (get (curenv) 'q/c))]) (get-in (curenv) ['q/c :private])) fl))
  (pp (resume f)) (pp (resume f)) (pp (table? (dyn 'q/c))) (setdyn 'q/c nil))
(def f (fiber/new (fn [] (import ./modules/evalimp/plain :as q :only [zz])) :e)) (pp (resume f))
(def f (fiber/new (fn [] (import ./modules/evalimp/plain :as q)) :e)) (pp (resume f)) (pp (fiber/status f)) (debug/stacktrace f "x" "")
(def f (fiber/new (fn [] (setdyn :a 1) (import ./modules/evalimp/plain :as q)) :e)) (pp (type (resume f))) (pp (fiber/status f))
(ev/spawn (import ./modules/evalimp/plain :as qs)) (ev/sleep 0) (pp (table? (dyn 'qs/c)))
(ev/go (coro (import ./modules/evalimp/plain :as qt))) (ev/sleep 0) (pp (table? (dyn 'qt/c)))
(def f (fiber/new (fn [] (use ./modules/evalimp/plain)) :e)) (pp (resume f))
