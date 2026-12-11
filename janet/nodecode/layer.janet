# layer.janet -- the layer: what the organism keeps, one file per
# definition, one git commit per write, loaded at every start.
#
# SPDX-License-Identifier: MIT
#
#   ~/.nodecode/cells/<identity>/
#     cell.jdn                 {:name ... :kind :layer}
#     greet.janet              one kept definition
#     hook--agent-loop--log.janet
#
# Each file begins with a header the loader reads:
#   # nodecode-layer: <name>
#   # kind: fn | value | macro | hook
#   # order: <n>                    load order (kept order)
#   # overrides: <sha256>           the shipped text it replaced, if any
#   # session: <session id>
# A file whose shipped text has changed since it was kept is skipped at
# boot, as is one naming something nothing defines; the rest still load.

(import ./util)
(import ./paths)
(import ./git)

(var *dir-override* nil)

(defn dir []
  (or *dir-override* (util/path-join (paths/cells-dir) (paths/identity-name))))

(defn memory-dir [&opt topic]
  (util/path-join (paths/cells-dir) (if topic (string topic) (string (paths/identity-name) "-memory"))))

(defn file-stem
  "A file name for NAME: safe characters kept, every other one as _XX."
  [name]
  (def out @"")
  (each c (string name)
    (if (or (and (>= c 97) (<= c 122)) (and (>= c 65) (<= c 90)) (and (>= c 48) (<= c 57))
            (= c 45))
      (buffer/push-byte out c)
      (buffer/push out (string/format "_%02X" c))))
  (string out))

(defn- ensure-cell [d kind]
  (util/mkdirp d)
  (def manifest (util/path-join d "cell.jdn"))
  (unless (util/file? manifest)
    (spit manifest (string/format "{:name %j\n :kind %j\n :version \"0.0.0\"\n :description \"kept by the organism\"}\n"
                                  (util/basename d) kind)))
  (git/ensure-repo d)
  d)

(defn- next-order [d]
  (var n 0)
  (each f (util/list-dir d)
    (when (string/has-suffix? ".janet" f)
      (def h (util/slurp-or (util/path-join d f) ""))
      (when-let [m (peg/match ~(* (thru "# order: ") (<- :d+)) h)]
        (set n (max n (scan-number (m 0)))))))
  (inc n))

(defn parse-header [text]
  (def h @{})
  (each line (util/lines text)
    (when-let [m (peg/match ~(* "# " (<- (some (+ :w "-"))) ": " (<- (any 1))) line)]
      (put h (keyword (m 0)) (util/trim (m 1)))))
  h)

(defn path-for [name &opt kind key]
  (util/path-join (dir) (string (if (= kind :hook) (string "hook--" (file-stem name) "--" (file-stem key))
                                  (file-stem name)) ".janet")))

(defn keep!
  "Write NAME's definition TEXT to the layer and commit it. Returns the path."
  [name text &named kind overrides session key]
  (def d (ensure-cell (dir) :layer))
  (def p (path-for name kind key))
  (def old (util/slurp-or p))
  (def order (if old (or ((parse-header old) :order) (next-order d)) (next-order d)))
  (def body (string "# nodecode-layer: " name "\n"
                    "# kind: " (or kind :fn) "\n"
                    "# order: " order "\n"
                    (if overrides (string "# overrides: " overrides "\n") "")
                    (if key (string "# key: " key "\n") "")
                    "# session: " (or session "-") "\n"
                    text "\n"))
  (util/write-atomic p body)
  (when (git/available?)
    (git/commit-all d (string "keep " name (if key (string " (hook " key ")") "") " [" (or session "-") "]")))
  p)

(defn unkeep!
  "Delete NAME's layer file (if any) and commit `forgot NAME`."
  [name &named kind key session]
  (def p (path-for name kind key))
  (when (util/file? p)
    (os/rm p)
    (when (git/available?)
      (git/commit-all (dir) (string "forgot " name " [" (or session "-") "]")))
    p))

(defn files
  "The layer's definition files in kept order: [{:path :header :text}]."
  [&opt d]
  (def d (or d (dir)))
  (def out @[])
  (each f (util/list-dir d)
    (when (string/has-suffix? ".janet" f)
      (def p (util/path-join d f))
      (def text (slurp p))
      (array/push out {:path p :file f :header (parse-header text) :text (string text)})))
  (sort-by |(or (scan-number (or (get-in $ [:header :order]) "0")) 0) out))

# --------------------------------------------------------------- knowledge

(def memory-types [:feedback :user :project :reference :lesson])

(defn keep-knowledge!
  "Write one memory or prose skill as NAME.md in the knowledge cell."
  [kind name summary body &named type topic session]
  (def d (ensure-cell (memory-dir topic) :knowledge))
  (def p (util/path-join d (string (file-stem name) ".md")))
  (util/write-atomic p (string "---\nname: " name "\nkind: " kind "\n"
                               (if type (string "type: " type "\n") "")
                               "summary: " summary "\n---\n\n" (or body "") "\n"))
  (when (git/available?) (git/commit-all d (string "keep " kind " " name " [" (or session "-") "]")))
  p)

(defn knowledge
  "Every kept memory and skill: [{:name :kind :type :summary :path :body}]."
  []
  (def out @[])
  (each c (util/list-dir (paths/cells-dir))
    (def d (util/path-join (paths/cells-dir) c))
    (def manifest (util/slurp-or (util/path-join d "cell.jdn")))
    (when (and manifest (string/find ":knowledge" manifest))
      (each f (util/list-dir d)
        (when (string/has-suffix? ".md" f)
          (def text (slurp (util/path-join d f)))
          (def fm @{})
          (def parts (string/split "---" text))
          (when (>= (length parts) 3)
            (each l (util/lines (parts 1))
              (when-let [i (string/find ":" l)]
                (put fm (keyword (util/trim (string/slice l 0 i))) (util/trim (string/slice l (inc i)))))))
          (array/push out {:name (fm :name) :kind (fm :kind) :type (fm :type) :summary (fm :summary)
                           :cell c :path (util/path-join d f)
                           :body (util/trim (string/join (slice parts 2) "---"))})))))
  out)
