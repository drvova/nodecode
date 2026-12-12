(use /test/harness)
(import /nodecode/util)
(import /nodecode/evolve)
(import /nodecode/registry)
(import /nodecode/layer)
(import /nodecode/exec)
(import /nodecode/git)

(def home (scratch-home "evolve"))
(registry/defl shipped-fn [x] (* x 10))
(evolve/env)
(put (evolve/env) 'shipped-fn ((registry/entry 'shipped-fn) :binding))

(defn run [text &opt strings]
  (def ctx @{:session-id "s-T" :strings (or strings {})})
  (with-dyns [:nc/ctx ctx]
    (each f (evolve/read-cell text)
      (evolve/eval-form (evolve/rewrite (f :form) (f :text) ctx))))
  ctx)

(defn value [form] (with-dyns [:nc/ctx @{}] (evolve/eval-form form)))

(deftest "reading cells: indentation closes open forms"
  (def fs (evolve/read-cell "(defn f [x]\n  (+ x 1)\n(f 2)"))
  (check (= 2 (length fs)))
  (check (= "(defn f [x]\n  (+ x 1))" ((fs 0) :text)) "the closer is part of the kept text")
  (check (string/find "one-line" (try (evolve/read-cell "(+ 1") ([e] e)))))

(deftest "a definition is live, kept as a file, committed"
  (def ctx (run "(defn add1 [x] (+ x 1))\n(defn caller [] (add1 1))"))
  (check (= 2 (value '(caller))))
  (check (util/file? (layer/path-for 'add1)) "one file per definition")
  (check (deep= @["[layer: kept add1]" "[layer: kept caller]"] (ctx :receipts)))
  (check (= 2 (length (git/log-lines (layer/dir)))) "one commit per write"))

(deftest "redefinition reaches callers compiled earlier"
  (run "(defn add1 [x] (+ x 100))")
  (check (= 101 (value '(caller)))))

(deftest "values from calls are kept as values; strings are substituted"
  (run "(def answer (* 6 7))\n(def msg ($ \"q\"))" {"q" "a \"quoted\"\nline"})
  (check (string/find "(def answer 42)" (slurp (layer/path-for 'answer))))
  (check (string/find "a \\\"quoted\\\"\\nline" (slurp (layer/path-for 'msg))) "the strings entry is written out"))

(deftest "overriding a shipped function records its hash"
  (run "(defn shipped-fn [x] (* x 2))")
  (check (= 6 (value '(shipped-fn 3))))
  (check (string/find "# overrides: " (slurp (layer/path-for 'shipped-fn)))))

(deftest "hooks and knowledge are kept"
  (run "(define-hook add1 \"double\" [next x] (* 2 (next x)))")
  (check (= 202 (value '(caller))))
  (run "(define-memory tabs \"The user wants tabs.\" :type :feedback \"Indent with tabs.\")")
  (check (= "The user wants tabs." ((first (layer/knowledge)) :summary))))

(deftest "forget deletes the file and the hooks"
  (def told @[])
  (put evolve/state :forget-hook |(array/push told $))
  (run "(forget add1)")
  (put evolve/state :forget-hook nil)
  (check (and (= 1 (length told)) (deep= @["add1"] (array ;((first told) :names)))
              (= "forget" ((first told) :operator)) (= "s-T" ((first told) :session)))
         (string/format "the forgetting is told: %j" told))
  (check (not (util/file? (layer/path-for 'add1))))
  (check (not (util/file? (layer/path-for 'add1 :hook "double"))))
  (check (string/find "forgotten" (try (value '(caller)) ([e] e)))))

(deftest "boot-layer loads files and skips stale overrides"
  # Simulate an upgrade: the shipped text changes its hash.
  (def e (registry/entry 'shipped-fn))
  (put e :shipped (merge (e :shipped) {:hash "different"}))
  (registry/forget! 'answer)
  (registry/forget! 'caller)
  (def r (evolve/boot-layer))
  (check (index-of "answer" (r :loaded)) "a value file loads")
  (check (find |(= "shipped-fn" ($ :name)) (r :skipped)) "a file whose shipped text changed is skipped")
  (check (= 42 (value 'answer)))
  # A file naming something nothing defines is skipped, the rest still load.
  (layer/keep! 'needs-ghost "(defn needs-ghost [] (ghost-fn))")
  (def r2 (evolve/boot-layer))
  (check (find |(and (= "needs-ghost" ($ :name)) (string/find "nothing defines" ($ :reason))) (r2 :skipped))))

(deftest "pristine refuses keeps"
  (put evolve/state :pristine true)
  (def ctx (run "(defn ephemeral [] 1)"))
  (check (string/find "not kept" (first (ctx :receipts))))
  (check (not (util/file? (layer/path-for 'ephemeral))))
  (put evolve/state :pristine false))

(finish)
