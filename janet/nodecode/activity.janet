# activity.janet -- what a tool call did, said in words: `Read src/x.janet',
# `Searched 'tool-row'', `Ran just lint', and the family it falls in.
#
# SPDX-License-Identifier: MIT
#
# Upstream: engine/tool-summary.lisp, the part the gateway's reads use (the
# Run view's step titles, the Dashboard's step families): the families and
# their words, the shell programs that read, search, list or wait, a shell
# command split into pipelines and stages, and an eval snippet walked for the
# operators it calls.  Classification at consumption: the fact stays what it
# was.
#
# The snippet here is Janet, so the heads are this port's helpers (sh, edit,
# write-file, read-file, look, recall-entry, eval-status, ...) and Janet's own
# file and process functions, and the transparent operators are Janet's pure
# core; a head this table does not name makes the snippet unknown -- it may
# have done anything -- exactly as upstream's allowlist does.

(import ./util)
(import ./json)

(def families
  "Every family a call can land in, in severity order (most severe last):
  [family past present one many group? source-kind]."
  [[:read "Read" "Reading" "file" "files" true :path]
   [:search "Searched" "Searching" "pattern" "patterns" true :pattern]
   [:list "Listed" "Listing" "directory" "directories" true :path]
   [:fetch "Fetched" "Fetching" "page" "pages" true :url]
   [:recall "Recalled" "Recalling" "entry" "entries" true :pattern]
   [:poll "Checked" "Checking" "background job" "background jobs" true nil]
   [:wait "Waited" "Waiting" nil nil true nil]
   [:edit "Edited" "Editing" "file" "files" false :path]
   [:write "Wrote" "Writing" "file" "files" false :path]
   [:image "Viewed" "Viewing" "image" "images" false :path]
   [:define "Defined" "Defining" "definition" "definitions" false nil]
   [:command "Ran" "Running" "command" "commands" false nil]
   [:eval "Evaluated" "Evaluating" "snippet" "snippets" false nil]])

(def- family-rows (tabseq [r :in families] (r 0) r))

(defn family-plist
  "FAMILY's words: {:past :present :one :many :group :source}, or nil."
  [family]
  (when-let [r (family-rows family)]
    {:past (r 1) :present (r 2) :one (r 3) :many (r 4) :group (r 5) :source (r 6)}))

(def heads
  "The operators a snippet calls that say what it does: name -> [family
  source], SOURCE the index of the argument naming what the call is about,
  or nil. :shell is a command string classified by its first word."
  (do
    (def out @{})
    (each [family source & names]
      [[:shell 0 "sh"] [:edit 0 "edit"] [:write 0 "write-file" "spit"] [:image 0 "look"]
       [:poll 0 "eval-status" "eval-await"] [:poll nil "list-evals"] [:wait 0 "ev/sleep" "os/sleep"]
       [:recall 0 "recall-entry"] [:read 0 "read-file" "slurp"]
       [:list 0 "os/dir" "os/stat" "os/lstat"]]
      (each n names (put out n [family source])))
    out))

(def definition-operators
  "Operators that define: the snippet changed the running organism by name."
  ["defn" "defmacro" "def" "var" "defn-" "defmacro-" "def-" "var-" "hook" "define-tool"
   "define-memory" "define-skill" "define-cell"])

(def transparent
  "Janet operators that only compute: a snippet made of these and the heads
  did nothing but what its heads say."
  (tabseq [n :in ["do" "if" "when" "unless" "cond" "case" "and" "or" "not" "let" "def" "var" "set"
                  "fn" "each" "eachp" "eachk" "loop" "seq" "for" "while" "if-let" "when-let"
                  "tuple" "array" "table" "struct" "string" "buffer" "keyword" "symbol" "get" "get-in"
                  "in" "put" "put-in" "length" "first" "last" "slice" "array/slice" "tuple/slice" "reverse"
                  "map" "filter" "keep" "reduce" "sort" "sort-by" "sorted" "count" "find" "find-index"
                  "index-of" "distinct" "frequencies" "keys" "values" "pairs" "kvs" "merge" "zipcoll"
                  "take" "drop" "take-while" "drop-while" "partition" "flatten" "mapcat" "interpose"
                  "string/find" "string/find-all" "string/split" "string/join" "string/replace"
                  "string/replace-all" "string/slice" "string/trim" "string/triml" "string/trimr"
                  "string/ascii-lower" "string/ascii-upper" "string/has-prefix?" "string/has-suffix?"
                  "string/format" "string/repeat" "string/bytes" "describe" "type" "print" "pp"
                  "printf" "prin" "eprint" "eprintf" "scan-number" "parse" "json/encode" "json/decode"
                  "+" "-" "*" "/" "%" "=" "not=" "<" ">" "<=" ">=" "deep=" "inc" "dec" "max" "min"
                  "math/floor" "math/ceil" "math/round" "math/abs" "math/sqrt" "even?" "odd?" "zero?"
                  "pos?" "neg?" "nil?" "string?" "number?" "int?" "table?" "array?" "tuple?" "struct?"
                  "function?" "keyword?" "symbol?" "empty?" "all" "some" "identity" "apply" "error"
                  "try" "defer" "protect" "os/time" "os/clock" "os/date" "os/cwd" "os/getenv" "peg/match"
                  "peg/find" "peg/find-all" "peg/replace" "peg/replace-all" "$" "help" "index"
                  "length" "array/push" "array/concat" "buffer/push" "table/to-struct" "freeze"
                  "string/check-set" "comment" "quote" "quasiquote" "splice"]]
    n true))

# ---------------------------------------------------------------- the shell

(def- shell-programs
  [[:read "cat" "head" "tail" "sed" "nl" "less" "more" "bat" "wc" "file" "stat" "xxd" "od" "jq"
    "diff" "cmp" "md5sum" "sha256sum"]
   [:search "rg" "grep" "egrep" "fgrep" "ag" "ack" "find" "fd" "locate"]
   [:list "ls" "tree" "eza" "exa" "du"]
   [:wait "sleep"]])

(def- shell-transparent
  ["cd" "echo" "printf" "true" "false" ":" "test" "[" "export" "set" "unset" "which" "type"
   "command" "pwd" "exit" "local" "shift" "read" "date" "basename" "dirname" "realpath" "readlink"])

(def- shell-filters
  ["sort" "uniq" "cut" "tr" "awk" "column" "fold" "fmt" "rev" "tac" "paste" "comm" "xargs" "cat"
   "head" "tail" "sed" "nl" "wc" "grep" "egrep" "fgrep" "rg" "jq" "less" "more"])

(def- shell-flag-values
  {"rg" ["-e" "--regexp" "-f" "--file" "-g" "--glob" "--iglob" "-t" "--type" "-T" "--type-not" "-A" "-B"
         "-C" "--after-context" "--before-context" "--context" "-m" "--max-count" "-j" "--threads" "-M"
         "--max-columns" "--color" "--colors" "--sort" "--sortr" "-r" "--replace" "-d" "--max-depth"
         "--max-filesize" "--pre" "--pre-glob" "--type-add" "-E" "--encoding"]
   "grep" ["-e" "--regexp" "-f" "--file" "-A" "-B" "-C" "-m" "--max-count" "-d" "-D" "--label" "--color"]
   "egrep" ["-e" "-f" "-A" "-B" "-C" "-m"] "fgrep" ["-e" "-f" "-A" "-B" "-C" "-m"]
   "ag" ["-G" "-A" "-B" "-C" "-m"] "ack" ["-A" "-B" "-C" "-m"]
   "head" ["-n" "-c" "--lines" "--bytes"] "tail" ["-n" "-c" "--lines" "--bytes"]
   "sed" ["-e" "--expression" "-f" "--file" "-l"]
   "fd" ["-e" "--extension" "-t" "--type" "-d" "--max-depth" "-E" "--exclude" "-c" "--color" "-j" "--threads" "-S" "--size"]
   "nl" ["-b" "-s" "-w" "-v" "-i"] "wc" ["--files0-from"] "tree" ["-L" "-I" "-P"]
   "eza" ["-L" "--level" "-I" "--ignore-glob"] "exa" ["-L" "--level" "-I"] "ls" ["-I" "--ignore" "-w" "--width"]
   "du" ["-d" "--max-depth"] "xxd" ["-l" "-s" "-c"] "od" ["-N" "-j" "-t"]
   "jq" ["--arg" "--argjson" "--slurpfile" "--rawfile" "-L"]})

(defn- flag? [w] (and (> (length w) 1) (= (w 0) (chr "-"))))
(defn- program-name [w] (util/basename w))
(defn- digits? [w] (and (not (empty? w)) (all |(and (>= $ 48) (<= $ 57)) w)))

(defn shell-pipelines
  "COMMAND split as a shell reads it: pipelines (split at ; && || & and
  newlines), each a list of stages (split at |), each stage {:words
  :redirects [[op target]...] :subst bool :start :end}."
  [command]
  (def out @[])
  (var pipeline @[])
  (var stage nil)
  (var word nil)
  (var pending-redirect nil)
  (def n (length command))
  (var i 0)
  (defn new-stage [] (set stage @{:words @[] :redirects @[] :subst false :start i :end i}))
  (defn end-word []
    (when word
      (def w (string word))
      (set word nil)
      (unless stage (new-stage))
      (if pending-redirect
        (do (array/push (stage :redirects) [pending-redirect w]) (set pending-redirect nil))
        (array/push (stage :words) w))))
  (defn end-stage []
    (end-word)
    (when stage
      (when (or (not (empty? (stage :words))) (not (empty? (stage :redirects))))
        (array/push pipeline stage))
      (set stage nil)))
  (defn end-pipeline []
    (end-stage)
    (unless (empty? pipeline) (array/push out pipeline))
    (set pipeline @[]))
  (defn add [c]
    (unless stage (new-stage))
    (unless word (set word @""))
    (buffer/push-byte word c)
    (put stage :end (inc i)))
  (while (< i n)
    (def c (command i))
    (cond
      (= c (chr "\\")) (do (when (< (inc i) n) (add (command (inc i))) (++ i)) (++ i))
      (= c (chr "'"))
      (do (unless word (unless stage (new-stage)) (set word @""))
        (++ i)
        (while (and (< i n) (not= (command i) (chr "'"))) (buffer/push-byte word (command i)) (++ i))
        (put stage :end (min n (inc i)))
        (++ i))
      (= c (chr "\""))
      (do (unless word (unless stage (new-stage)) (set word @""))
        (++ i)
        (while (and (< i n) (not= (command i) (chr "\"")))
          (when (and (= (command i) (chr "$")) (< (inc i) n) (= (command (inc i)) (chr "("))) (put stage :subst true))
          (when (= (command i) (chr "`")) (put stage :subst true))
          (if (and (= (command i) (chr "\\")) (< (inc i) n)) (do (++ i) (buffer/push-byte word (command i)))
            (buffer/push-byte word (command i)))
          (++ i))
        (put stage :end (min n (inc i)))
        (++ i))
      (or (= c (chr "`")) (and (= c (chr "$")) (< (inc i) n) (= (command (inc i)) (chr "("))))
      (do (unless stage (new-stage)) (put stage :subst true)
        # The substitution's text is one word of this stage.
        (def close (if (= c (chr "`")) (chr "`") (chr ")")))
        (var depth 0)
        (add c) (++ i)
        (while (< i n)
          (def d (command i))
          (add d) (++ i)
          (cond (and (= close (chr ")")) (= d (chr "("))) (++ depth)
                (= d close) (if (and (= close (chr ")")) (> depth 1)) (-- depth) (break)))))
      (index-of c [(chr " ") (chr "\t")]) (do (end-word) (++ i))
      (= c (chr "#")) (if word (do (add c) (++ i))
                        (do (while (and (< i n) (not= (command i) 10)) (++ i))))
      (= c 10) (do (end-pipeline) (++ i))
      (= c (chr ";")) (do (end-pipeline) (++ i))
      (= c (chr "&"))
      (cond (and (< (inc i) n) (= (command (inc i)) (chr "&"))) (do (end-pipeline) (+= i 2))
            (and (< (inc i) n) (= (command (inc i)) (chr ">")))
            (do (end-word) (set pending-redirect "&>") (+= i 2))
            (do (end-pipeline) (++ i)))
      (= c (chr "|"))
      (if (and (< (inc i) n) (= (command (inc i)) (chr "|"))) (do (end-pipeline) (+= i 2))
        (do (end-stage) (++ i)))
      (or (= c (chr ">")) (= c (chr "<")))
      (let [fd (when (and word (digits? (string word))) (string word))]
        (if fd (set word nil) (end-word))
        (unless stage (new-stage))
        (def two (if (< (inc i) n) (string/slice command i (+ i 2)) ""))
        (cond (index-of two [">>" ">|" "<>"]) (do (set pending-redirect two) (+= i 2))
              (= two ">&") (do (+= i 2) (while (and (< i n) (not (index-of (command i) [32 9 10 59 38 124]))) (++ i)))
              (do (set pending-redirect (string/from-bytes c)) (++ i))))
      (do (add c) (++ i))))
  (end-pipeline)
  out)

(defn- strip-prefix
  "WORDS past environment assignments and the wrappers that run the command
  after them (env, command, time, timeout 60, nice -n 5)."
  [words]
  (var ws (array ;words))
  (def wrappers {"env" ["-u" "-C"] "command" [] "time" [] "nice" ["-n"] "nohup" [] "stdbuf" []
                 "timeout" ["-s" "-k"] "exec" []})
  (forever
    (def w (first ws))
    (cond
      (nil? w) (break)
      (peg/match '(* (some (+ :w "_")) "=") w) (array/remove ws 0)
      (let [valued (wrappers (program-name w))]
        (unless valued (break))
        (array/remove ws 0)
        (while (and (first ws) (flag? (first ws)))
          (def f (first ws))
          (array/remove ws 0)
          (when (and (index-of f valued) (not (string/find "=" f)) (first ws)) (array/remove ws 0)))
        (when (and (= "timeout" (program-name w)) (first ws)) (array/remove ws 0)))))
  ws)

(defn- positional [program args]
  (def valued (get shell-flag-values program []))
  (def out @[])
  (var done false)
  (var i 0)
  (while (< i (length args))
    (def w (args i))
    (cond done (array/push out w)
          (= w "--") (set done true)
          (flag? w) (when (and (index-of w valued) (not (string/find "=" w))) (++ i))
          (array/push out w))
    (++ i))
  out)

(defn- flag-value [args & flags]
  (var out nil)
  (loop [i :range [0 (length args)] :until out
         f :in flags :until out]
    (def w (args i))
    (cond (= w f) (set out (get args (inc i)))
          (and (> (length w) (inc (length f))) (string/has-prefix? (string f "=") w))
          (set out (string/slice w (inc (length f))))))
  out)

(var command-entries nil)

(defn- program-entries [program args text]
  (def family (some (fn [[f & ps]] (when (index-of program ps) f)) shell-programs))
  (def pos (positional program args))
  (defn each-of [fam paths &opt detail] (map |[fam $ detail] paths))
  (cond
    (index-of program shell-transparent) @[]
    (index-of program ["sh" "bash" "zsh" "dash"])
    (if-let [i (find-index |(and (flag? $) (string/find "c" $)) args)
             script (get args (inc i))]
      (command-entries script) (each-of :command [text]))
    (and (= program "git") (= (first pos) "grep"))
    (each-of :search [(first (positional "grep" (slice args (inc (or (index-of "grep" args) 0)))))])
    (nil? family) (each-of :command [text])
    (= program "sed")
    (let [in-place (some |(or (string/has-prefix? "--in-place" $)
                              (and (flag? $) (not (string/has-prefix? "--" $)) (string/find "i" $))) args)
          script (flag-value args "-e" "--expression")
          files (if (or script (flag-value args "-f" "--file")) pos (slice pos 1))
          script (string/trim (or script (first pos) ""))]
      (if in-place (each-of :edit files)
        (each-of :read files
                 (when (= 1 (length files))
                   (when-let [m (peg/match '(* (<- :d+) (? (* "," (<- :d+))) "p" -1) script)]
                     (string (m 0) (if (get m 1) (string "-" (m 1)) "")))))))
    (index-of program ["head" "tail"])
    (let [count (string/triml (or (flag-value args "-n" "--lines")
                                  (some |(when (and (flag? $) (digits? (string/slice $ 1))) (string/slice $ 1)) args)
                                  "") "+-")]
      (each-of :read pos (when (digits? count) (string (if (= program "head") "1-" "last ") count))))
    (= program "jq") (each-of :read (slice pos 1))
    (= family :read) (each-of :read pos)
    (= program "find")
    (if (some |(index-of $ ["-delete" "-exec" "-execdir" "-ok" "-fprint"]) args)
      (each-of :command [text])
      (each-of :search [(or (flag-value args "-name" "-iname" "-path" "-ipath" "-regex" "-iregex")
                            (when (and (first args) (not (flag? (first args)))) (first args))
                            ".")]))
    (= program "fd")
    (if (some |(index-of $ ["-x" "--exec" "-X" "--exec-batch"]) args)
      (each-of :command [text]) (each-of :search [(first pos)]))
    (= family :search) (each-of :search [(or (flag-value args "-e" "--regexp") (first pos))])
    (= family :list) (each-of :list (if (empty? pos) ["."] pos))
    (= family :wait) (each-of :wait [(first pos)])
    @[]))

(set command-entries
  (fn command-entries
    [command]
    (def command (or command ""))
    (def out @[])
    (each pipeline (shell-pipelines command)
      (def text (string/trim (string/slice command ((first pipeline) :start) (min (length command) ((last pipeline) :end)))))
      (eachp [k stage] pipeline
        (def filters (if (zero? k) [] shell-filters))
        (def words (strip-prefix (stage :words)))
        (def program (when (first words) (program-name (first words))))
        (cond (stage :subst) (array/push out [:command text nil])
              (or (nil? program) (index-of program filters)) nil
              (array/concat out (program-entries program (slice words 1) text)))
        (each [op target] (stage :redirects)
          (cond (and (= op "<") (zero? k)) (array/push out [:read target nil])
                (and (index-of op [">" ">>" ">|" "&>" "<>"]) (not= target "/dev/null"))
                (array/push out [:write target nil])))))
    out))

(defn shell-command-entries
  "The entries a shell COMMAND contributes, in order, as [family source
  detail]."
  [command]
  (command-entries command))

# -------------------------------------------------------------- the snippet

(defn snippet-note
  "The note a snippet opens with: its leading comment lines (# here) joined
  by one space, or nil."
  [text]
  (def lines @[])
  (each raw (util/lines (or text ""))
    (def line (string/trim raw))
    (cond (empty? line) nil
          (string/has-prefix? "#" line)
          (let [body (string/trim (string/triml line "#"))] (unless (empty? body) (array/push lines body)))
          (break)))
  (unless (empty? lines) (string/join lines " ")))

(defn snippet-head-line
  "TEXT's first line that is code: not blank, not a comment."
  [text]
  (some |(let [l (string/trim $)] (when (and (not (empty? l)) (not (string/has-prefix? "#" l))) l))
        (util/lines (or text ""))))

(defn- read-forms [text]
  (def p (parser/new))
  (def out @[])
  (try (do (parser/consume p text) (parser/eof p)) ([_] nil))
  (while (parser/has-more p) (array/push out (parser/produce p)))
  out)

(defn snippet-calls
  "The calls snippet TEXT makes, read statically: [calls unknown], CALLS
  [verb source] in order (SOURCE a string, or [:dynamic guess]), UNKNOWN the
  operators no table names."
  [text]
  (def calls @[])
  (def unknown @[])
  (def locals @{})
  (defn guess [node]
    (cond (and (string? node) (not (empty? node))) node
          (indexed? node) (some guess (reverse node))))
  (defn source-of [node]
    (cond (nil? node) nil
          (string? node) node
          (or (number? node) (keyword? node)) (string node)
          [:dynamic (guess node)]))
  (var walk nil)
  (set walk
    (fn [node]
      (cond
        (and (tuple? node) (= :parens (tuple/type node)) (symbol? (first node)))
        (let [op (string (first node)) args (slice node 1)]
          (cond
            (index-of op ["quote" "comment"]) nil
            (index-of op ["def" "var"])
            (do (when (symbol? (first args)) (put locals (string (first args)) true))
              (if (index-of op definition-operators)
                (array/push calls [op (string (first args))]))
              (each a (slice args 1) (walk a)))
            (index-of op definition-operators)
            (do (array/push calls [op (when (first args) (string (first args)))]))
            (heads op)
            (let [[_ si] (heads op)]
              (array/push calls [op (when si (source-of (get args si)))])
              (each a args (walk a)))
            (or (transparent op) (locals op)) (each a args (walk a))
            (do (unless (index-of op unknown) (array/push unknown op))
              (each a args (walk a)))))
        (indexed? node) (each a node (walk a))
        (dictionary? node) (eachp [k v] node (walk k) (walk v)))))
  (each f (read-forms (or text "")) (walk f))
  [calls unknown])

# -------------------------------------------------------------- the activity

(defn- distinct-entries [entries]
  (def seen @{})
  (def out @[])
  (each e entries
    (def k [(e 0) (e 1)])
    (when (or (= :wait (e 0)) (not (seen k)))
      (put seen k true)
      (array/push out e)))
  out)

(defn activity-from-entries
  "The activity ENTRIES make: {:family :entries :note :head :group}."
  [entries &named unknown note head error]
  (def entries (distinct-entries entries))
  (def present (tabseq [e :in entries] (e 0) true))
  (def family (or (some |(let [[f _ _ _ _ group] $] (when (and (not group) (not= f :eval) (present f)) f))
                        (reverse families))
                  (when unknown :eval)
                  (get (first entries) 0)
                  :eval))
  @{:family family :entries entries :note note :head head
    :group (and (not (empty? entries)) (not unknown) (not error)
                (all |(get (family-plist ($ 0)) :group) entries))})

(def command-keys "The keys a call's executable text rides under." ["command" "cmd" "code" "form"])
(def shell-tool-names ["snippet" "run" "bash" "shell" "sh" "exec_command" "evolved_shell"])

(defn tool-call-activity
  "The activity of one call of tool NAME whose executable text is COMMAND,
  or nil when this module has no words for it."
  [name command &named error]
  (cond
    (nil? command) nil
    (= name "eval")
    (let [[static unknown] (snippet-calls command)
          dynamic @[]
          entries @[]]
      (each [verb source] static
        (def kind (cond (index-of verb definition-operators) :define
                        (get-in heads [verb 0])))
        (def guessed (and (tuple? source) (= :dynamic (first source))))
        (cond
          (and guessed (= kind :shell)) (array/push dynamic verb)
          (= kind :shell) (if source (array/concat entries (shell-command-entries source))
                            (array/push entries [:command nil nil]))
          kind (array/push entries [kind (if guessed (get source 1) source) nil])))
      (activity-from-entries entries :unknown (not (and (empty? unknown) (empty? dynamic)))
                             :note (snippet-note command) :head (snippet-head-line command) :error error))
    (index-of name shell-tool-names)
    (let [line (string/trim command)]
      (unless (empty? line)
        (activity-from-entries (let [e (shell-command-entries command)] (if (empty? e) [[:command line nil]] e))
                               :head (snippet-head-line command) :error error)))))

(defn argument-text
  "The text under the first of KEYS that ARGUMENTS (a call's JSON text or
  a decoded object) names."
  [arguments keys]
  (def root (cond (dictionary? arguments) arguments
                  (and (string? arguments) (not (empty? arguments))) (try (json/decode arguments) ([_] nil))))
  (when (dictionary? root) (some |(let [v (root $)] (when (string? v) v)) keys)))

(defn tool-arguments-activity
  "The activity of a call of NAME over its ARGUMENTS."
  [name arguments &named error]
  (tool-call-activity name (argument-text arguments command-keys) :error error))

(defn- clip [text n]
  (if (> (length text) n) (string (string/slice text 0 (dec n)) "…") text))

(defn- number-text? [t] (truthy? (peg/match '(* (+ (* :d+ (? (* "." :d*))) (* "." :d+)) -1) t)))

(defn- source-text [family source]
  (def cut (clip (string/replace-all "\n" " " (string/trim source)) 60))
  (cond (= :pattern (get (family-plist family) :source)) (string "'" cut "'")
        (and (= family :wait) (number-text? cut)) (string cut "s")
        (and (= family :poll) (digits? cut)) "the background job's result"
        (and (= family :list) (index-of cut ["." "./"])) "the folder"
        cut))

(defn- waits-text [sources]
  (def seconds (map |(when (and $ (number-text? $)) (scan-number (if (string/has-prefix? "." $) (string "0" $) $))) sources))
  (if (all number? seconds)
    (let [total (sum seconds)]
      (cond (>= total 60) (string (math/floor (/ total 60)) "m" (let [s (% total 60)] (if (zero? s) "" (string " " (math/round s) "s"))))
            (= total (math/floor total)) (string total "s")
            (string (string/trimr (string/trimr (string/format "%.2f" total) "0") ".") "s")))
    (case (length sources) 1 "" 2 "twice" (string (length sources) " times"))))

(defn entries-phrases
  "ENTRIES as phrases, one per family in first-appearance order: [verb text detail]."
  [entries &opt running]
  (def order (distinct (map first entries)))
  (seq [family :in order
        :let [mine (filter |(= family ($ 0)) entries)
              plist (family-plist family)
              sources (distinct (filter truthy? (map |($ 1) mine)))
              count (if (= family :wait) (length mine) (+ (length sources) (count |(nil? ($ 1)) mine)))
              source (when (and (= 1 count) (not (empty? sources))) (first sources))]]
    [(plist (if running :present :past))
     (cond source (source-text family source)
           (= family :wait) (waits-text (map |($ 1) mine))
           (string count " " (plist (if (= 1 count) :one :many))))
     (when (and source (= 1 (length mine))) (get-in mine [0 2]))]))

(defn title
  "ACTIVITY in words, as its card titles it."
  [activity &opt running]
  (def eval? (= :eval (activity :family)))
  (def phrases
    (cond (and eval? (activity :note)) [[nil (activity :note) nil]]
          (or (not (empty? (activity :entries))) (not eval?)) (entries-phrases (activity :entries) running)
          (activity :head) [[nil (activity :head) nil]]
          [[(get (family-plist :eval) (if running :present :past)) "" nil]]))
  (string/join (seq [[verb text detail] :in phrases
                     :let [rest (string text (if detail (string " (" detail ")") ""))]]
                 (cond (nil? verb) rest (empty? rest) verb (string verb " " rest)))
               ", "))

(defn step-families
  "What one call of tool NAME with ARGUMENTS did: [[family items]...] in the
  order it did them, or nil when no family names it."
  [name arguments]
  (when-let [a (try (tool-arguments-activity name arguments) ([_] nil))]
    (def entries (a :entries))
    (if (empty? entries)
      [[(a :family) 1]]
      (seq [f :in (distinct (map first entries))] [f (count |(= f ($ 0)) entries)]))))

(defn step-title
  "One call of tool NAME in words, as its card titles it, else NAME."
  [name arguments]
  (or (when-let [a (try (tool-arguments-activity name arguments) ([_] nil))]
        (clip (string/join (filter |(not (empty? $)) (string/split " " (string/replace-all "\n" " " (title a)))) " ") 120))
      name))
