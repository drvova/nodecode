# replay.janet -- which cut-off eval snippets may run again when a
# resumed turn picks up.
#
# SPDX-License-Identifier: MIT
#
# Upstream: engine/turn.lisp (REPLAY-SAFE-FORM-P, REPLAY-SAFE-SNIPPET-P,
# *REPLAY-OPERATORS*, *REPLAY-REFUSED-OPERATORS*, *WATCH-REFUSED-SYMBOLS*,
# TURN-REPLAY-ARGUMENTS).  A restart that cuts a snippet off mid-run closes
# its call as interrupted, and the model, resumed, decides what to do about
# a call that may have half-acted.  A snippet that only reads cannot have
# half-acted: its turn runs it again before the provider is asked.  The form
# is what declares it: every operator it calls is the language's own and
# none of the ones that define, assign or act, or one of the organism's
# readers.  Nothing is inferred from a run: the cut-off run never finished.
#
# Upstream classifies Common Lisp forms against the COMMON-LISP package;
# here the forms are Janet's and the package is the core environment
# (root-env).  The policy is upstream's, translated: what assigns or
# destroys what it is handed, what reaches the file system, the process or
# the network, what loads, evaluates or calls code the form does not name,
# and every definition (upstream's DEF prefix) are refused; anything the
# walk does not know -- a name the eval environment binds beyond the core
# (a helper, a layer definition), a form it has no rule for -- is refused.

(import ./evolve)

(def restart-tool-result
  "The result boot recovery records for a tool call the dead process never
  answered."
  "interrupted by process restart")

(def replay-operators
  "Names beyond the core a snippet may call and still run again when the
  restart that cut it off resumes its turn: each only reads (upstream's
  help, index, recall-log, recall-entry, list-evals and $; this port has no
  recall-log)."
  @["help" "index" "recall-entry" "list-evals" "$"])

(def replay-refused
  "Core names a replayed snippet may not call or name: each assigns,
  destroys what it is handed, or runs code the form does not show
  (upstream's *watch-refused-symbols*), or reaches the file system, the
  process or the reader, or calls what the form does not name (upstream's
  *replay-refused-operators*)."
  @["set" "put" "put-in" "update" "update-in" "setdyn" "merge-into" "sort" "sort-by" "reverse!"
    "++" "--" "+=" "-=" "*=" "/=" "%=" "var" "varfn" "varglobal" "upscope"
    "array/push" "array/pop" "array/insert" "array/remove" "array/clear" "array/fill" "array/concat"
    "array/ensure" "array/trim" "array/join" "table/clear" "table/setproto"
    "eval" "eval-string" "dofile" "require" "import" "import*" "use" "load-image" "compile"
    "run-context" "apply" "resume" "cancel" "propagate" "spit" "slurp" "getline" "quit" "exit"
    "flush" "eflush" "gccollect" "gcsetinterval" "make-image" "marshal" "unmarshal"
    "match" "quasiquote" "unquote" "splice"])

(def replay-refused-prefixes
  "Core namespaces a replayed snippet may not reach: each acts on the world,
  a fiber or a buffer it was handed; and upstream's DEF prefix."
  @["file/" "os/" "ev/" "net/" "ffi/" "debug/" "fiber/" "thread/" "module/" "bundle/" "buffer/"
    "def"])

(def- special-ok "Special forms that only read." {"if" true "do" true "fn" true "quote" true "while" true "break" true})

(defn- helper?
  "Whether NAME is bound in the eval environment beyond the core."
  [name]
  (def e (evolve/env))
  (and (table? e) (not (nil? (table/rawget e (symbol name))))))

(defn operator-ok?
  "Whether a replayed snippet may call NAME (a string)."
  [name]
  (or (truthy? (index-of name replay-operators))
      (and (not (helper? name))
           (not (index-of name replay-refused))
           (not (some |(string/has-prefix? $ name) replay-refused-prefixes))
           (or (truthy? (special-ok name))
               (not (nil? (get root-env (symbol name))))))))

(def- let-like "Macros whose first argument is [pattern value ...]." {"let" true "if-let" true "when-let" true})
(def- loop-like "Macros whose first argument is [pattern verb-or-value ...]." {"loop" true "seq" true "tabseq" true "catseq" true "generate" true})
(def- each-like "Macros of (OP pattern ds & body)." {"each" true "eachp" true "eachk" true "eachy" true})
(def- for-like "Macros of (OP pattern start stop & body)." {"for" true "forv" true})

(defn replay-safe-form?
  "Whether FORM, a toplevel form of a snippet a restart cut off, only
  reads: every operator it calls is one of replay-operators, or the core's
  and none that defines, assigns or acts. Quoted data is data, and the
  names a binding form binds are no calls; anything the walk does not know
  is refused."
  [form]
  (var budget 4096)
  (var walk nil)
  (defn forms [xs] (every? (map walk xs)))
  (defn odd-forms [xs] (every? (seq [i :range [1 (length xs) 2]] (walk (xs i)))))
  (defn atom [x]
    # A name passed as a value is called by whatever it is handed to.
    (if (symbol? x)
      (let [name (string x)]
        (cond (index-of name replay-operators) true
              (helper? name) false
              (get root-env x) (operator-ok? name)
              true))
      true))
  (defn call [x]
    (def head (first x))
    (def args (tuple/slice x 1))
    (cond
      (empty? x) true
      (keyword? head) (forms args)
      (or (tuple? head) (dictionary? head)) (and (walk head) (forms args))
      (not (symbol? head)) false
      (let [name (string head)]
        (cond
          (not (operator-ok? name)) false
          (= name "quote") true
          (= name "fn") (let [rest (if (symbol? (get args 0)) (tuple/slice args 1) args)]
                          (and (indexed? (get rest 0)) (forms (tuple/slice rest 1))))
          (= name "short-fn") (forms args)
          (let-like name) (and (indexed? (get args 0)) (odd-forms (get args 0)) (forms (tuple/slice args 1)))
          (loop-like name) (and (indexed? (get args 0)) (odd-forms (get args 0)) (forms (tuple/slice args 1)))
          (each-like name) (and (>= (length args) 2) (forms (tuple/slice args 1)))
          (for-like name) (and (>= (length args) 3) (forms (tuple/slice args 1)))
          (= name "try") (and (walk (get args 0))
                              (every? (seq [c :in (tuple/slice args 1)]
                                        (and (tuple? c) (indexed? (get c 0)) (forms (tuple/slice c 1))))))
          (= name "case") (and (walk (get args 0))
                               (let [clauses (tuple/slice args 1)]
                                 (every? (seq [i :range [0 (length clauses)]]
                                           # Keys are data; values, and a trailing default, are forms.
                                           (if (or (odd? i) (= i (dec (length clauses))))
                                             (walk (clauses i)) true)))))
          (forms args)))))
  (set walk
       (fn [x]
         (when (neg? (-- budget)) (break false))
         (cond
           (and (tuple? x) (= :brackets (tuple/type x))) (forms x)
           (tuple? x) (call x)
           (array? x) (forms x)
           (dictionary? x) (and (forms (keys x)) (forms (values x)))
           (atom x))))
  (truthy? (walk form)))

(defn replay-safe-snippet?
  "Whether an eval call's INPUT carries a snippet whose every toplevel form
  only reads (replay-safe-form?), read as the eval tool reads it: one a
  restart cut off may run again."
  [input]
  (def text (and (dictionary? input) (input "form")))
  (def forms (and (string? text) (try (map |($ :form) (evolve/read-cell text)) ([_] nil))))
  (truthy? (and forms (not (empty? forms)) (every? (map replay-safe-form? forms)))))

(defn turn-replay-inputs
  "The inputs of the cut-off reads among EVENTS, TID's facts in log order,
  in the order the model made the calls: each eval call the restart closed
  (restart-tool-result) after the turn's newest assistant message, whose
  snippet only reads (replay-safe-snippet?)."
  [events tid]
  (def own (filter |(= tid ($ "turn_id")) events))
  (def calls @{})
  (var after 0)
  (each e own
    (case (e "type")
      "turn.assistant_message_completed" (set after (e "seq"))
      "turn.tool_call_started" (put calls (get-in e ["payload" "call-id"]) e)))
  (seq [e :in own
        :when (and (= "turn.tool_result" (e "type")) (> (e "seq") after)
                   (= restart-tool-result (get-in e ["payload" "result"])))
        :let [call (calls (get-in e ["payload" "call-id"]))]
        :when (and call (= "eval" (get-in call ["payload" "tool-name"]))
                   (replay-safe-snippet? (get-in call ["payload" "input"])))]
    (get-in call ["payload" "input"])))
