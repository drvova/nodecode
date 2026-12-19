# Top-level vars of a module loaded at run time are exported as Janet's var entries
# (@{:ref @[value]}), so importers read and set the module's own variable through the ref.
(def tmp (string (os/getenv "JANETC_TEST_TMP" "/tmp") "/modvars-test"))
(os/mkdir tmp)
(spit (string tmp "/rtvars.janet")
      ```
      (var counter 1)
      (var- hidden 5)
      (var [a b] [10 20])
      (var doc-var "a documented var" :flag 7)
      (defn bump [] (++ counter) (set hidden (+ hidden 1)) counter)
      (defn get-hidden [] hidden)
      ```)
(put root-env *syspath* tmp)

# Not found at build time: a run-time require, with rtvars/... looked up through the environment.
(import rtvars)
(print "counter: " rtvars/counter)
(print "bump: " (rtvars/bump) " " rtvars/counter)
(set rtvars/counter 40)
(print "after set: " (rtvars/bump) " " rtvars/counter)
(print "destructured: " rtvars/a " " rtvars/b)
(print "hidden: " (rtvars/get-hidden) " exported: " (not (nil? (get (curenv) 'rtvars/hidden))))

# The module's environment holds the entries.
(def env (require "rtvars"))
(def ce (get env 'counter))
(pp (ce :ref))
(def [smf sml smc] (ce :source-map))
(pp [(string/has-suffix? "/rtvars.janet" smf) sml smc])
(def dv (get env 'doc-var))
(print "doc-var: " (dv :doc) " " (dv :flag) " " ((dv :ref) 0))
(print "private: " (get-in env ['hidden :private]))
(print "module/value: " (module/value env 'counter) " " (module/value env 'hidden) " "
       (module/value env 'hidden true))

# import* and eval see the same ref.
(import* "rtvars" :prefix "r2/")
(eval '(set r2/counter 7))
(print "shared: " rtvars/counter " " (eval 'r2/counter))

# dofile runs a fresh copy, with its own refs.
(def fresh (dofile (string tmp "/rtvars.janet")))
((module/value fresh 'bump))
(print "fresh: " (module/value fresh 'counter) " old: " rtvars/counter)

# Vars defined by eval-string forms are top-level too; a var inside do stays local.
(print (eval-string "(var z 3) (set z (+ z 1)) z") " " (eval 'z))
(print (eval-string "(upscope (var w 1) (set w 2)) w"))
(pp (protect (eval-string "(do (var q 1)) q")))
(os/rm (string tmp "/rtvars.janet"))
(os/rmdir tmp)
