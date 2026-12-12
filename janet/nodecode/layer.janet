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

(defn frontmatter-block
  "[LINES BODY]: the lines between TEXT's leading `---` line and the next
  one, each without the CR before its LF, and the text after that line; nil
  when TEXT opens with no such block."
  [text]
  (def text (string text))
  (def lines (string/split "\n" text))
  (when (and (> (length lines) 1) (= "---" (util/trim (string/trimr (lines 0) "\r"))))
    (var close nil)
    (for i 1 (length lines)
      (when (= "---" (util/trim (string/trimr (lines i) "\r"))) (set close i) (break)))
    (when close
      [(map |(string/trimr $ "\r") (slice lines 1 close))
       (string/join (slice lines (inc close)) "\n")])))

(defn frontmatter-field
  "The raw value of DOTTED-KEY (\"name\" or \"metadata.short-description\")
  across LINES, `#` comments stripped and one level of section nesting
  tracked; a block scalar reads as its lines joined by spaces."
  [lines dotted-key]
  (def dot (string/find "." dotted-key))
  (def want-section (when dot (string/slice dotted-key 0 dot)))
  (def want-key (string/ascii-lower (if dot (string/slice dotted-key (inc dot)) dotted-key)))
  (var section "")
  (var found nil)
  (eachp [i raw] lines
    (def line (util/trim (string/slice raw 0 (or (string/find "#" raw) (length raw)))))
    (def colon (string/find ":" line))
    (cond
      (empty? line) nil
      (string/has-suffix? ":" line) (set section (util/trim (string/slice line 0 -2)))
      (and colon (= want-key (string/ascii-lower (string/trim (string/slice line 0 colon) " \t")))
           (or (nil? want-section) (= (string/ascii-lower section) (string/ascii-lower want-section))))
      (let [value (string/trim (string/slice line (inc colon)) " \t\"'")
            text (if (index-of value ["|" ">" "|-" ">-" "|+" ">+"])
                   (do (def parts @[])
                     (each nxt (slice lines (inc i))
                       (def t (util/trim nxt))
                       (unless (or (empty? t) (index-of (get nxt 0) [32 9])) (break))
                       (unless (empty? t) (array/push parts t)))
                     (string/join parts " "))
                   value)]
        (unless (empty? text) (set found text) (break)))))
  found)

(defn- one-line [s]
  (string/join (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (string/replace-all "\n" " " (string/replace-all "\r" " " (or s "")))))) " "))

(defn skill-frontmatter
  "[NAME DESCRIPTION] from SKILL.md TEXT's frontmatter, or nil."
  [text]
  (when-let [block (frontmatter-block text)]
    (def lines (block 0))
    (def name (one-line (frontmatter-field lines "name")))
    (def description (one-line (or (frontmatter-field lines "metadata.short-description")
                                   (frontmatter-field lines "short-description")
                                   (frontmatter-field lines "description"))))
    (when (and (<= 1 (length name) 64) (<= 1 (length description) 1024))
      [name description])))

(defn knowledge-cell
  "The knowledge cell directory D, made a knowledge cell (manifest and git
  repo) when it is not one yet."
  [d]
  (ensure-cell d :knowledge))

(defn keep-knowledge!
  "Write one memory or prose skill as NAME.md in the knowledge cell. EXTRA,
  [KEY VALUE] pairs, are further frontmatter lines; COMMIT false leaves the
  commit to the caller (a batch is one commit)."
  [kind name summary body &named type topic session extra commit]
  (def d (ensure-cell (memory-dir topic) :knowledge))
  (def p (util/path-join d (string (file-stem name) ".md")))
  (util/write-atomic p (string "---\nname: " name "\nkind: " kind "\n"
                               (if type (string "type: " type "\n") "")
                               "summary: " summary "\n"
                               (string/join (seq [[k v] :in (or extra []) :when v] (string k ": " v "\n")))
                               "---\n\n" (or body "") "\n"))
  (when (and (not= commit false) (git/available?))
    (git/commit-all d (string "keep " kind " " name " [" (or session "-") "]")))
  p)

(defn forget-knowledge!
  "Remove the knowledge files of NAMES (kept by keep-knowledge!) from the
  knowledge cell, in one commit."
  [names &named topic session]
  (def d (memory-dir topic))
  (def gone (seq [n :in names :let [p (util/path-join d (string (file-stem n) ".md"))] :when (util/file? p)]
              (os/rm p) n))
  (when (and (not (empty? gone)) (git/available?) (git/repo? d))
    (git/commit-all d (string "forget " (string/join gone ", ") " [" (or session "-") "]")))
  gone)

(defn- read-knowledge-file [c path]
  (def text (slurp path))
  (def fm @{})
  (def parts (string/split "---" text))
  (when (>= (length parts) 3)
    (each l (util/lines (parts 1))
      (when-let [i (string/find ":" l)]
        (put fm (keyword (util/trim (string/slice l 0 i))) (util/trim (string/slice l (inc i)))))))
  {:name (fm :name) :kind (fm :kind) :type (fm :type) :summary (fm :summary)
   :origin (fm :origin) :project (fm :project)
   :cell c :path path
   :body (util/trim (string/join (slice parts 2) "---"))})

(defn linked-skill-files
  "[[PATH ORIGIN] ...]: each SKILL.md under a folder the knowledge cell D
  holds -- a skill's, or a library's one further down -- links followed,
  ORIGIN that folder's name; a hidden folder left out."
  [d]
  (def out @[])
  (each child (util/list-dir d)
    (def p (util/path-join d child))
    (when (and (not (string/has-prefix? "." child)) (util/dir? p))
      (def found @[])
      (when (util/file? (util/path-join p "SKILL.md")) (array/push found (util/path-join p "SKILL.md")))
      (each sub (util/list-dir p)
        (def f (util/path-join p sub "SKILL.md"))
        (when (util/file? f) (array/push found f)))
      (each f (sort found) (array/push out [f child]))))
  out)

(defn- linked-skill-entry [c path origin]
  (def text (util/slurp-or path))
  (when-let [fm (and text (skill-frontmatter text))]
    (def slug (string/ascii-lower (string/replace-all " " "-" (util/trim (fm 0)))))
    (def name (if (all |(or (and (>= $ 97) (<= $ 122)) (and (>= $ 65) (<= $ 90)) (and (>= $ 48) (<= $ 57))
                            (index-of $ [45 95 46])) slug)
                slug (string/ascii-lower (util/basename (util/dirname path)))))
    {:name name :kind "skill" :summary (fm 1) :cell c :path path :origin origin :linked true
     :body (util/trim (or (get (frontmatter-block text) 1) ""))}))

(defn knowledge
  "Every kept memory and skill: [{:name :kind :type :summary :path :body
  :origin}]. Each knowledge cell's own NAME.md files first; then each
  SKILL.md a cell links in (linked-skill-files) whose name none of those
  took, the first of a name."
  []
  (def out @[])
  (def linked @[])
  (each c (util/list-dir (paths/cells-dir))
    (def d (util/path-join (paths/cells-dir) c))
    (def manifest (util/slurp-or (util/path-join d "cell.jdn")))
    (when (and manifest (string/find ":knowledge" manifest))
      (each f (util/list-dir d)
        (when (and (string/has-suffix? ".md" f) (util/file? (util/path-join d f)))
          (array/push out (read-knowledge-file c (util/path-join d f)))))
      (each [path origin] (linked-skill-files d)
        (when-let [e (linked-skill-entry c path origin)] (array/push linked e)))))
  (def taken (tabseq [e :in out :when (e :name)] (string/ascii-lower (e :name)) true))
  (each e linked
    (unless (taken (e :name))
      (put taken (e :name) true)
      (array/push out e)))
  out)
