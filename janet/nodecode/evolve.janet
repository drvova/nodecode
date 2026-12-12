# evolve.janet -- the eval environment and the seam where a definition is
# kept: reading a cell, rewriting its top-level defining forms so they bind
# through the registry, evaluating, and writing what succeeded to the layer.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./registry)
(import ./layer)
(import ./knowledge)

(def state @{:pristine false :boot-shipped @{} :keep-hook nil :forget-hook nil})

(defn env
  "The eval environment: Janet's root, every shipped evolvable and helper,
  and what the agent defined.  Built once per process, at runtime."
  []
  (or (registry/state :env)
      (let [e (make-env)]
        (put e :nc/eval-env true)
        (eachp [k ent] (registry/state :defs) (put e k (ent :binding)))
        (put registry/state :env e)
        e)))

(defn expose
  "Bind NAME to VALUE in the eval environment as a floor helper: callable
  and hookable, never redefined while the floor is engaged."
  [name value &opt docstring]
  (def binding @{:ref @[value] :doc docstring})
  (registry/adopt name binding :floor true :hash nil :module "helper")
  (put (env) (symbol name) binding)
  value)

(defn expose-macro [name value &opt docstring]
  (def binding @{:value value :macro true :doc docstring})
  (put (env) (symbol name) binding)
  value)

# ------------------------------------------------------------ reading cells

(def- closers {40 ")" 91 "]" 123 "}"})

(defn read-cell
  "TEXT as top-level forms: [{:form :text :index}].  A multi-line cell may
  leave delimiters open; they are closed at its end.  A one-line cell must
  close its own."
  [text]
  (def text (string text))
  (def p (parser/new))
  (def out @[])
  (var start nil)
  (defn take-forms [end &opt suffix]
    (while (parser/has-more p)
      (def form (parser/produce p))
      (array/push out {:form form :text (string (string/trim (string/slice text (or start 0) end)) (or suffix ""))})
      (set start nil)))
  (defn close-open [at]
    # A line that starts in column 0 while forms are open closes them:
    # indentation, not counting, decides where a multi-line form ends.
    (def open (parser/state p :delimiters))
    (when (and open (not (empty? open)) (not (string/find "\"" open)) (not (string/find "`" open)))
      (def tail (string/join (map |(get closers $ "") (reverse open))))
      (parser/consume p tail)
      (take-forms at tail)))
  (for i 0 (length text)
    (def c (get text i))
    (when (and (> i 0) (= 10 (get text (dec i))) (not (index-of c [32 9 10 13 41 93 125 59 35])))
      (close-open i))
    (when (and (nil? start) (not (index-of c [32 9 10 13])))
      (set start i))
    (parser/byte p c)
    (when (= :error (parser/status p))
      (error (string "parse error: " (parser/error p))))
    (take-forms (inc i)))
  (def open (parser/state p :delimiters))
  (when (and open (not (empty? open)))
    (when (string/find "\"" open) (error "parse error: unterminated string"))
    (unless (string/find "\n" (string/trim text))
      (error (string "parse error: unclosed " open "; a one-line cell must close its own")))
    (def tail (string/join (map |(get closers $ "") (reverse open))))
    (parser/consume p tail)
    (when (= :error (parser/status p)) (error (string "parse error: " (parser/error p))))
    (parser/eof p)
    (while (parser/has-more p)
      (array/push out {:form (parser/produce p) :text (string (string/trim (string/slice text (or start 0))) tail)})))
  (unless (= :dead (parser/status p)) (parser/eof p))
  (take-forms (length text))
  (eachp [i f] out (put out i (merge f {:index i})))
  out)

# --------------------------------------------------------------- printable

(defn readable?
  "Whether X prints to text that reads back as an equal value."
  [x &opt depth]
  (default depth 0)
  (cond
    (> depth 32) false
    (or (nil? x) (boolean? x) (number? x) (keyword? x) (symbol? x)) true
    (or (string? x) (buffer? x)) true
    (or (array? x) (tuple? x)) (all |(readable? $ (inc depth)) x)
    (or (table? x) (struct? x))
    (and (nil? (getproto x)) (all (fn [[k v]] (and (readable? k (inc depth)) (readable? v (inc depth)))) (pairs x)))
    false))

(defn substitute-strings
  "FORM with every ($ \"name\") STRINGS carried replaced by its text."
  [form strings]
  (cond
    (and (tuple? form) (= 2 (length form)) (= '$ (form 0)) (string? (form 1)) (get strings (form 1)))
    (get strings (form 1))
    (tuple? form)
    (let [t (tuple/slice (map |(substitute-strings $ strings) form))]
      (if (= :brackets (tuple/type form)) (tuple/brackets ;t) t))
    (array? form) (map |(substitute-strings $ strings) form)
    form))

(defn- has-$? [form]
  (cond (and (tuple? form) (= '$ (get form 0))) true
        (indexed? form) (some has-$? form)
        false))

# ------------------------------------------------------------ keeping

(defn- keep-text [form text strings]
  (if (has-$? form) (string/format "%j" (substitute-strings form strings)) text))

(defn- receipts [ctx]
  (unless (ctx :receipts) (put ctx :receipts @[]))
  (ctx :receipts))

(defn- add-receipt [ctx line] (array/push (receipts ctx) line))

(registry/defl may-keep?
  "Whether what the eval context CTX defines is kept in the layer (upstream's
  record-definitions point): never when pristine or :no-keep.  A hook
  (fn [next ctx]) answering false keeps a session's definitions out of it."
  [ctx]
  (not (or (state :pristine) (ctx :no-keep))))

(registry/defl definition-fence
  "Asked before a top-level definition or forget of NAME, written as FORM, is
  made in the eval context CTX: nil lets it through, a string refuses it with
  that text and nothing is defined (upstream's DEFINITION-ESCROW asking
  FORK-FENCE).  A hook (fn [next ctx name form]) fences a session's own."
  [ctx name form]
  nil)

(registry/defl kept-elsewhere
  "Asked as NAME, defined in the eval context CTX, would be written to the
  layer: nil writes it; a string leaves it live and unwritten, and is the
  eval's receipt for it -- a made cell's files are its record, so a try in
  its session, or a fix to a name its file holds, is never copied into the
  layer (upstream's CELL-SESSION-RECORD).  A hook (fn [next ctx name])."
  [ctx name]
  nil)

(defn- fence! [ctx name form]
  (when-let [why (definition-fence ctx name form)] (error why)))

(defn- record! [ctx name kind text overrides &opt key]
  (when (may-keep? ctx)
    (def p (layer/keep! name text :kind kind :overrides overrides :session (ctx :session-id) :key key))
    (when-let [f (state :keep-hook)]
      (f {:name (string name) :kind kind :path p :session (ctx :session-id) :key key}))
    p))

(defn keep-definition
  "The target of every rewritten top-level definition."
  [ctx name value form text &named macro kind]
  (fence! ctx name form)
  (def e (registry/entry name))
  (def overrides (when e (get-in e [:shipped :hash])))
  (def strings (or (ctx :strings) {}))
  (def kept-text
    (if (and (not macro) (not (function? value)) (string/has-prefix? "(def" text)
             (readable? value) (< (length (string/format "%j" value)) 65536))
      # A value from a call is kept as the value, so loading never calls again.
      (string "(" (if (= 'var (get form 0)) "var" "def") " " name " " (string/format "%j" value) ")")
      (keep-text form text strings)))
  (def elsewhere (when (may-keep? ctx) (kept-elsewhere ctx name)))
  (def r (registry/define! name value
                           :kind (or kind (cond macro :macro (function? value) :fn :value))
                           :macro macro :form form :session (ctx :session-id) :origin :eval
                           :on-commit (fn [] (unless elsewhere
                                               (record! ctx name (cond macro :macro (function? value) :fn :value) kept-text overrides)))
                           :on-fail (fn [err]
                                      (when-let [f (ctx :on-held-failure)] (f name err)))))
  (add-receipt ctx
    (cond
      elsewhere elsewhere
      (not (may-keep? ctx)) (string "[layer: " name " live here, not kept" (if (state :pristine) " (pristine)" "") "]")
      (= (r :status) :held) (string "[layer: " name " is running; held until it returns once]")
      (string "[layer: kept " name "]")))
  value)

(defn keep-hook
  [ctx name key f text]
  (registry/add-hook! name key f)
  (record! ctx name :hook (keep-text [] text (or (ctx :strings) {})) nil key)
  (add-receipt ctx (string "[layer: kept hook " key " on " name "]"))
  name)

(defn forget-definition [ctx name]
  (fence! ctx name ['forget name])
  (def e (registry/entry name))
  (unless e (error (string "nothing named " name " to forget")))
  (def hook-keys (keys (or (e :hooks) {})))
  (registry/forget! name)
  (when (may-keep? ctx)
    (each k hook-keys (layer/unkeep! name :kind :hook :key k :session (ctx :session-id)))
    (layer/unkeep! name :session (ctx :session-id))
    (when-let [f (state :forget-hook)]
      (f {:names [(string name)] :operator "forget" :session (ctx :session-id)})))
  (add-receipt ctx (string "[layer: forgot " name "]"))
  name)

(defn unhook-definition [ctx name key]
  (registry/remove-hook! name key)
  (when (may-keep? ctx) (layer/unkeep! name :kind :hook :key key :session (ctx :session-id)))
  (add-receipt ctx (string "[layer: removed hook " key " on " name "]"))
  name)

(defn keep-knowledge [ctx kind name summary & more]
  (var type nil)
  (var topic nil)
  (def body @[])
  (var i 0)
  (while (< i (length more))
    (def x (more i))
    (case x
      :type (do (set type (more (inc i))) (+= i 2))
      :cell (do (set topic (more (inc i))) (+= i 2))
      (do (array/push body (string x)) (++ i))))
  (when (and type (not (index-of type layer/memory-types)))
    (error (string "memory type must be one of " (string/join (map string layer/memory-types) ", "))))
  (if (may-keep? ctx)
    (let [p (layer/keep-knowledge! kind (string name) summary (string/join body "\n\n")
                                   :type type :topic topic :session (ctx :session-id))]
      (try (knowledge/note-use name "keep" :session (ctx :session-id)) ([_] nil))
      (add-receipt ctx (string "[knowledge: kept " kind " " name "]"))
      p)
    (do (add-receipt ctx (string "[knowledge: " name " not kept]")) nil)))

# ------------------------------------------------------------ rewriting

(def- definers {'defn true 'defn- true 'varfn true 'defmacro true 'defmacro- true})

(defn- definition-parts
  "[name value-form macro?] of a top-level defining FORM, or nil."
  [form e]
  (when (and (tuple? form) (> (length form) 2))
    (def head (form 0))
    (cond
      (definers head)
      (let [expanded (macex1 form)]
        (when (and (tuple? expanded) (index-of (expanded 0) ['def 'var]) (symbol? (expanded 1)))
          [(expanded 1) (last expanded) (truthy? (index-of :macro expanded))]))
      (and (index-of head ['def 'var 'def-]) (symbol? (form 1)))
      [(form 1) (last form) (truthy? (index-of :macro form))]
      nil)))

(defn rewrite
  "FORM as it will run: a top-level definition calls the keeper; anything
  else runs as written.  TEXT is FORM's source."
  [form text ctx]
  (cond
    (and (tuple? form) (index-of (get form 0) ['do 'upscope]))
    (tuple 'upscope ;(map |(rewrite $ (string/format "%j" $) ctx) (slice form 1)))
    (and (tuple? form) (= 'forget (get form 0)))
    ~(,forget-definition (dyn :nc/ctx) ',(get form 1))
    (and (tuple? form) (= 'unhook (get form 0)))
    ~(,unhook-definition (dyn :nc/ctx) ',(let [n (get form 1)] (if (and (tuple? n) (= 'quote (n 0))) (n 1) n)) ,(get form 2))
    (and (tuple? form) (= 'define-hook (get form 0)))
    (let [[_ name key params & body] form]
      ~(,keep-hook (dyn :nc/ctx) ',name ,key (fn ,(symbol "hook-" name) ,params ,;body) ,text))
    (and (tuple? form) (index-of (get form 0) ['define-memory 'define-skill]))
    (let [[head name summary & more] form]
      (if (and (= head 'define-skill) (= :brackets (tuple/type (get more 0))))
        (rewrite ~(defn ,name ,summary ,;more) text ctx)
        ~(,keep-knowledge (dyn :nc/ctx) ,(if (= head 'define-skill) "skill" "memory") ',name ,summary ,;more)))
    (if-let [[name value macro] (definition-parts form (env))]
      ~(,keep-definition (dyn :nc/ctx) ',name ,value ',form ,text :macro ,macro)
      form)))

# ------------------------------------------------------------ evaluation

(defn eval-form
  "Compile and run one rewritten FORM in the eval environment, inside the
  current fiber (whose env carries the dynamic context)."
  [form]
  (def f (compile form (env)))
  (if (function? f) (f)
    (let [{:error msg :line line :column col} f]
      (error (string "compile error: " msg (if line (string " (line " line ")") ""))))))

(defn load-text
  "Evaluate TEXT (a file of forms) in the eval environment, keeping nothing,
  within one transaction: a failure undoes every definition it made."
  [text &opt ctx]
  (def ctx (or ctx @{:no-keep true}))
  (with-dyns [:nc/ctx ctx]
    (registry/transact
      (fn []
        (each f (read-cell text)
          (eval-form (rewrite (f :form) (f :text) ctx)))))))

(defn boot-layer
  "Load every layer file, judging each on its own: a file whose shipped text
  changed, or that names what nothing defines, is skipped; the rest load.
  Returns {:loaded [...] :skipped [{:file :reason}]}."
  [&opt d]
  (def loaded @[])
  (def skipped @[])
  (each f (layer/files d)
    (def h (f :header))
    (def name (h :nodecode-layer))
    (def e (when name (registry/entry (symbol name))))
    (def shipped-hash (when e (get-in e [:shipped :hash])))
    (cond
      (and (h :overrides) shipped-hash (not= (h :overrides) shipped-hash))
      (array/push skipped {:file (f :file) :name name :reason "the shipped text it overrides has changed"})
      (and (h :overrides) (nil? e))
      (array/push skipped {:file (f :file) :name name :reason "the shipped definition it overrides is gone"})
      (let [[ok err] (try (do (load-text (f :text) @{:no-keep true}) [true nil])
                       ([e] [false e]))]
        (if ok (array/push loaded name)
          (array/push skipped {:file (f :file) :name name
                               :reason (if (string/find "unknown symbol" (string err))
                                         (string "it names something nothing defines: " err)
                                         (string err))})))))
  {:loaded loaded :skipped skipped})

(defn definition-text
  "NAME's kept text: its layer file, else the form of its live version."
  [name]
  (def p (layer/path-for name))
  (if (util/file? p) (slurp p)
    (when-let [e (registry/entry name)]
      (def v (last (e :versions)))
      (if (v :form) (string/format "%j" (v :form))
        (string "# " name ": shipped in " (or (e :module) "the binary"))))))

(defn definition-location [name]
  (def e (registry/entry name))
  {:layer (let [p (layer/path-for name)] (when (util/file? p) p))
   :shipped (when (and e (e :shipped)) (or (e :module) "binary"))})
