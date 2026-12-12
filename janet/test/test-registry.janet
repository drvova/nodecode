(use /test/harness)
(import /nodecode/registry :as r)
(use /nodecode/registry)

(scratch-home "registry")

(defl greet [x] (string "hi " x))
(defl kernel-thing :floor [x] x)
(defn call-greet [x] (greet x))
(put r/state :env (make-env))
(eachp [k e] (r/state :defs) (put (r/state :env) k (e :binding)))

(deftest "live replacement propagates to compiled callers"
  (check (= "hi a" (call-greet "a")))
  (r/define! 'greet (fn [x] (string "yo " x)))
  (check (= "yo b" (call-greet "b")) "a caller compiled earlier sees the new definition"))

(deftest "hooks wrap and survive redefinition"
  (r/add-hook! 'greet "loud" (fn [next x] (string/ascii-upper (next x))))
  (check (= "YO C" (call-greet "c")))
  (r/define! 'greet (fn [x] (string "hey " x)))
  (check (= "HEY D" (call-greet "d")) "the hook survives")
  (r/remove-hook! 'greet "loud")
  (check (= "hey e" (call-greet "e"))))

(deftest "revert walks back versions"
  (r/revert! 'greet)
  (check (= "yo f" (call-greet "f"))))

(deftest "the floor refuses kernel redefinition, allows hooks"
  (r/engage-floor!)
  (check (string/find "floor material" (try (r/define! 'kernel-thing (fn [x] 0)) ([e] e))))
  (r/add-hook! 'kernel-thing "h" (fn [next x] (+ 1 (next x))))
  (check (= 2 (kernel-thing 1)) "a hook on a kernel function is allowed")
  (r/lower-floor!))

(deftest "transactions roll back every change on failure"
  (def before (call-greet "g"))
  (check (= "boom" (try (r/transact (fn []
                                      (r/define! 'greet (fn [x] "TXN"))
                                      (r/define! 'fresh-name 1)
                                      (r/add-hook! 'greet "t" (fn [n x] "HOOKED"))
                                      (error "boom")))
                     ([e] e))))
  (check (= before (call-greet "g")) "redefinition undone")
  (check (nil? (r/entry 'fresh-name)) "new name undone")
  (check (nil? (get-in (r/entry 'greet) [:hooks "t"])) "hook undone"))

(defl worker [n mode]
  (if (= n 0)
    (do (r/define! 'worker (if (= mode :bad) (fn [n mode] (error "bad new")) (fn [n mode] :new))
                   :on-commit (fn [] (put r/state :committed true))
                   :on-fail (fn [e] (put r/state :failed e)))
      :redefined)
    :base))
(put (r/state :env) 'worker ((r/entry 'worker) :binding))
(defn call-worker [n mode] (worker n mode))

(deftest "held definition: restored when its first run fails"
  (check (= :redefined (call-worker 0 :bad)))
  (check (= 1 (length (r/held-definitions))) "held while it has not run")
  (check (= "bad new" (try (call-worker 1 :x) ([e] e))) "the first run raises")
  (check (= "bad new" (r/state :failed)) "the failure is reported")
  (check (empty? (r/held-definitions)) "nothing is held after the restore")
  (check (= :redefined (call-worker 0 :good)) "the old definition is back"))

(deftest "held definition: committed after its first good run"
  (put r/state :committed nil)
  (check (= :new (call-worker 1 :x)))
  (check (r/state :committed) "kept once it returned"))

# Not a tail call: a tail call would leave `two` off the stack, and then it
# is not running any more and may be replaced.
(defl two [a b] (def r (r/define! 'two (fn [a] a))) r)
(put (r/state :env) 'two ((r/entry 'two) :binding))
(deftest "held definition with an incompatible parameter list is refused"
  (check (string/find "parameter list" (string (try (two 1 2) ([e] e))))))

(deftest "forget makes old references fail loudly"
  (r/define! 'temp (fn [] 1))
  (def b ((r/entry 'temp) :binding))
  (r/forget! 'temp)
  (check (string/find "forgotten" (try ((get (b :ref) 0)) ([e] e)))))

(finish)
