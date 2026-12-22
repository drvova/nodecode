(defn load-it [] (import ./lib/pk :as lp) ((((curenv) 'lp/who) :value)))
(defn load-abs [] (import /modules/nest/lib2/pk :as lp) ((((curenv) 'lp/who) :value)))
(var state 1)
(defn yielder [] (yield :from-fn) :x)
