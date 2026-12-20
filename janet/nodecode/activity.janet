# activity.janet -- what a tool call did, said in words.
#
# SPDX-License-Identifier: MIT
#
# Port of src/engine/tool-summary.lisp with the grammar of
# src/engine/shell.lisp.  The model's whole surface is the eval tool, and
# nearly every call is a snippet of free Janet; a transcript that prints the
# snippet makes the operator read Janet to learn that the organism read a
# file.  This module turns a call into the words a person would use --
# `Read src/tui/ui.janet', `Searched 'tool-row'', `Ran just lint' -- and
# says whether the call is routine enough to fold into a group.
#
# Two sources, observed before inferred:
#
#   receipts     the verbs a snippet calls stamp what they were asked to do
#                on the call's result fact, under the metadata's "calls" key
#                (exec/receipt): {"verb": "sh", "source": "rg -n x"}.
#   the snippet  read into a light tree (never evaluated) and walked for its
#                operators, allowlist only: a head in `activity-heads` is a
#                call, a pure Janet operator is transparent, and any other
#                operator makes the snippet unknown -- it may have done
#                anything, so it never groups.  This is what a streaming
#                snippet, a backgrounded snippet and an old log have.
#
# The note a snippet opens with (its leading `#' comment lines) titles an
# unknown snippet and never decides a family.  The snippet reader is Janet's
# grammar where upstream reads Lisp: tuples and structs are walked as the
# forms they evaluate, `'' quotes, `~' quasiquotes and `,' unquotes; a
# `(def NAME ...)' family at a snippet's top is a definition, `hook' and
# `revert' its live-only kin.  One engine for every reader, as upstream's
# tool-summary.lisp is: the transcript's cards and the live bar, and the
# gateway's reads (observe.janet's Run view step titles and the activity
# read's step families, through `title`, `step-families` and `step-title`
# below).  It loads before the seal (main.janet), since it registers its head
# table (registry/defl).

(import ./json)
(import ./util)
(import ./registry)
(import ./config)

# ------------------------------------------------------------------ families

(def activity-families
  "Every family a call can land in, in severity order (most severe last), as
  [FAMILY props]: the verb in both tenses, the noun a count takes, whether
  the family groups (:group) and what one of its sources is (:source)."
  [[:read {:past "Read" :present "Reading" :one "file" :many "files" :group true :source :path}]
   [:search {:past "Searched" :present "Searching" :one "pattern" :many "patterns" :group true :source :pattern}]
   [:list {:past "Listed" :present "Listing" :one "directory" :many "directories" :group true :source :path}]
   [:fetch {:past "Fetched" :present "Fetching" :one "page" :many "pages" :group true :source :url}]
   [:recall {:past "Recalled" :present "Recalling" :one "entry" :many "entries" :group true :source :pattern}]
   [:poll {:past "Checked" :present "Checking" :one "background job" :many "background jobs" :group true}]
   [:wait {:past "Waited" :present "Waiting" :group true}]
   [:edit {:past "Edited" :present "Editing" :one "file" :many "files" :source :path}]
   [:write {:past "Wrote" :present "Writing" :one "file" :many "files" :source :path}]
   [:image {:past "Viewed" :present "Viewing" :one "image" :many "images" :source :path}]
   [:define {:past "Defined" :present "Defining" :one "definition" :many "definitions"}]
   [:command {:past "Ran" :present "Running" :one "command" :many "commands"}]
   [:eval {:past "Evaluated" :present "Evaluating" :one "snippet" :many "snippets"}]])

(def- family-table (tabseq [[f p] :in activity-families] f p))

(defn family-props "FAMILY's props, or {}." [family] (or (family-table family) {}))

(registry/defl activity-head-rows
  "The operators a snippet calls that say what it does, as [FAMILY SOURCE
  NAME...]: SOURCE the argument naming what the call is about -- an index
  into the arguments, a keyword whose value it is, or nil.  :shell takes a
  command string classified by its words; :define takes its arguments as
  data.  A cell names its own verbs from inside them (exec/receipt with a
  family), never by changing this table."
  []
  [[:shell 0 "sh"]
   [:edit 0 "edit"]
   [:write 0 "write-file" "spit"]
   [:define 0 "hook" "revert"]
   [:image 0 "look"]
   [:poll 0 "eval-status" "eval-await" "eval-await-all" "eval-await-any" "eval-interrupt"]
   [:poll nil "list-evals"]
   [:wait 0 "sleep" "ev/sleep" "os/sleep"]
   [:recall 0 "recall-entry"]
   [:read 0 "read-file" "slurp"]
   [:list 0 "os/dir" "os/stat" "os/lstat"]])

(defn activity-heads
  "NAME -> [FAMILY SOURCE] for every head of `activity-head-rows`."
  []
  (def t @{})
  (each [family source & names] (activity-head-rows)
    (each n names (put t n [family source])))
  t)

# ------------------------------------------------------- the shell command
# A command string split the way sh would split it, far enough to name the
# program each command runs and the files it reads or writes.  Not a shell:
# quoting, escapes, operators, redirections and here-documents, and any
# command substitution marks the command as one that may do anything.

(defn shell-flag? [word] (and (> (length word) 1) (= (word 0) (chr "-"))))

(defn shell-program-name "WORD's last path component: /usr/bin/rg is rg." [word]
  (if-let [i (last (string/find-all "/" word))] (string/slice word (inc i)) word))

(defn- digits? [s] (and (pos? (length s)) (all |(<= 48 $ 57) s)))

(defn shell-pipelines
  "COMMAND as an array of pipelines, each an array of commands in pipe
  order: @{:words :redirects [[op target]...] :substitution :start :end},
  the first also :background when a lone & ends it.
  Lists split on ; & && || and newlines; a here-document's body is skipped;
  a compound command (for/while/until ... done, if ... fi, case ... esac,
  { }, ( )) is one command.  Never raises: an unterminated quote closes
  where the text stops."
  [command]
  (def len (length command))
  (var pos 0)
  (def pipelines @[]) (var pipeline @[]) (var words @[]) (var redirects @[])
  (var substitution false) (var word nil) (var start nil) (var pending nil)
  (var heredocs @[]) (var head true) (def closers @[]) (var nested 0) (var background false)
  (defn ch [i] (when (< i len) (command i)))
  (defn out [] (unless start (set start pos)) (or word (set word @"")))
  (defn reserve [text]
    (def closer (and head ({"for" "done" "select" "done" "while" "done" "until" "done"
                            "if" "fi" "case" "esac" "{" "}"} text)))
    (cond (pos? nested) nil
          closer (do (array/insert closers 0 closer)
                   (set head (not (index-of text ["for" "select" "case"]))))
          (and head (= text (first closers))) (array/remove closers 0)
          (and head (index-of text ["do" "then" "else" "elif" "!"])) nil
          (set head false)))
  (defn flush-word [&opt descriptor]
    (when word
      (def text (string word))
      (set word nil)
      (unless (and descriptor (nil? pending) (digits? text))
        (cond (nil? pending) (do (array/push words text) (reserve text))
              (index-of pending ["<<" "<<-"]) (array/push heredocs [text (= pending "<<-")])
              (array/push redirects [pending text]))
        (set pending nil))))
  (defn flush-command []
    (flush-word)
    (when (or (not (empty? words)) (not (empty? redirects)))
      (array/push pipeline @{:words words :redirects redirects :substitution substitution :start start :end pos}))
    (set words @[]) (set redirects @[]) (set substitution false) (set start nil) (set pending nil) (set head true))
  (defn flush-pipeline []
    (flush-command)
    (unless (empty? pipeline)
      (when background (put (first pipeline) :background true))
      (array/push pipelines pipeline))
    (set background false)
    (set pipeline @[]))
  (defn separate [width flush]
    (if (pos? nested)
      (buffer/push (out) (string/slice command pos (min len (+ pos width))))
      (do (flush-word)
        (if (empty? closers) (flush) (set head true))))
    (+= pos width))
  (defn substitution-at? [i]
    (or (= (ch i) (chr "`")) (and (= (ch i) (chr "$")) (= (ch (inc i)) (chr "(")))))
  (defn keep [] (buffer/push-byte (out) (command pos)) (++ pos))
  (while (< pos len)
    (def c (command pos))
    (cond
      (= c 10)
      (do (separate 1 flush-pipeline)
        (unless (empty? heredocs)
          (each [tag strip] heredocs
            (var done false)
            (while (and (not done) (< pos len))
              (def eol (or (string/find "\n" command pos) len))
              (def line (string/slice command pos eol))
              (set pos (min len (inc eol)))
              (when (= tag (if strip (string/triml line "\t") (string/trimr line "\r")))
                (set done true))))
          (set heredocs @[])))
      (index-of c [32 9 13]) (do (flush-word) (++ pos))
      (and (= c (chr "#")) (nil? word)) (set pos (or (string/find "\n" command pos) len))
      (= c (chr "'"))
      (let [close (string/find "'" command (inc pos))]
        (buffer/push (out) (string/slice command (inc pos) (or close len)))
        (set pos (if close (inc close) len)))
      (= c (chr "\""))
      (let [b (out)]
        (++ pos)
        (var done false)
        (while (and (not done) (< pos len))
          (def d (command pos))
          (cond (= d (chr "\"")) (do (++ pos) (set done true))
                (and (= d (chr "\\")) (index-of (ch (inc pos)) [(chr "\"") (chr "\\") (chr "$") (chr "`")]))
                (do (buffer/push-byte b (ch (inc pos))) (+= pos 2))
                (do (when (substitution-at? pos) (set substitution true)) (keep)))))
      (= c (chr "\\"))
      (let [b (out) nx (ch (inc pos))]
        (when (and nx (not= nx 10)) (buffer/push-byte b nx))
        (set pos (min len (+ pos 2))))
      (substitution-at? pos) (do (set substitution true) (keep))
      (and (= c (chr "(")) (or (pos? nested) (and (pos? pos) (index-of (ch (dec pos)) [(chr "$") (chr "<") (chr ">")]))))
      (do (++ nested) (keep))
      (and (= c (chr ")")) (pos? nested)) (do (-- nested) (keep))
      (and (= c (chr "(")) head (nil? word))
      (do (unless start (set start pos))
        (array/push words "(")
        (array/insert closers 0 ")")
        (++ pos))
      (and (= c (chr ")")) (not (empty? closers)))
      (do (flush-word)
        (when (= ")" (first closers)) (array/remove closers 0))
        (set head true)
        (++ pos))
      (and (= c (chr "&")) (= (ch (inc pos)) (chr ">")))
      (do (flush-word)
        (unless start (set start pos))
        (+= pos 2)
        (when (= (ch pos) (chr ">")) (++ pos))
        (set pending ">"))
      (and (index-of c [(chr "&") (chr "|")]) (= (ch (inc pos)) c)) (separate 2 flush-pipeline)
      (index-of c [(chr ";") (chr "&")])
      (do (when (and (= c (chr "&")) (zero? nested) (empty? closers)) (set background true))
        (separate 1 flush-pipeline))
      (= c (chr "|")) (separate 1 flush-command)
      (index-of c [(chr ">") (chr "<")])
      (do (flush-word true)
        (unless start (set start pos))
        (def op (or (find |(= $ (string/slice command pos (min len (+ pos (length $)))))
                          ["<<<" "<<-" "<<" ">>" ">&" ">|" "<&" "<|"])
                    (string/from-bytes c)))
        (+= pos (length op))
        (def from pos)
        (when (index-of op [">&" "<&"])
          (while (and (ch pos) (or (<= 48 (ch pos) 57) (= (ch pos) (chr "-")))) (++ pos)))
        (when (= from pos) (set pending op)))
      (keep)))
  (flush-pipeline)
  pipelines)

(def- wrappers {"env" ["-u" "-C"] "command" [] "time" [] "nice" ["-n"] "nohup" []
                "stdbuf" [] "timeout" ["-s" "-k"] "exec" []})

(defn shell-strip-prefix
  "WORDS past the environment assignments and the wrappers that run the
  command after them (env, command, time, timeout 60, nice -n 5)."
  [words]
  (var ws (array/slice words))
  (var done false)
  (while (and (not done) (not (empty? ws)))
    (def w (first ws))
    (def wrapper (wrappers (shell-program-name w)))
    (cond (peg/match ~(* (some (+ :w "_")) "=") w) (array/remove ws 0)
          (nil? wrapper) (set done true)
          (do (array/remove ws 0)
            (while (and (not (empty? ws)) (shell-flag? (first ws)))
              (def flag (first ws))
              (array/remove ws 0)
              (when (and (index-of flag wrapper) (not (string/find "=" flag)) (not (empty? ws)))
                (array/remove ws 0)))
            (when (and (not (empty? ws)) (= "timeout" (shell-program-name w))) (array/remove ws 0)))))
  ws)

# ------------------------------------- what a transcript names of a command

(def shell-programs
  "The programs whose runs group: what they read, search, list, or wait on."
  {:read ["cat" "head" "tail" "sed" "nl" "less" "more" "bat" "wc" "file" "stat"
          "xxd" "od" "jq" "diff" "cmp" "md5sum" "sha256sum"]
   :search ["rg" "grep" "egrep" "fgrep" "ag" "ack" "find" "fd" "locate"]
   :list ["ls" "tree" "eza" "exa" "du"]
   :wait ["sleep"]})

(def shell-transparent-programs
  "Programs that neither read nor change anything a transcript should name."
  ["cd" "echo" "printf" "true" "false" ":" "test" "[" "export" "set" "unset"
   "which" "type" "command" "pwd" "exit" "local" "shift" "read" "date"
   "basename" "dirname" "realpath" "readlink"])

(def shell-filters
  "Programs that, after a pipe, only shape what the pipeline already read."
  ["sort" "uniq" "cut" "tr" "awk" "column" "fold" "fmt" "rev" "tac" "paste"
   "comm" "xargs" "cat" "head" "tail" "sed" "nl" "wc" "grep" "egrep" "fgrep"
   "rg" "jq" "less" "more"])

(def shell-flag-values
  "The flags, per program, whose value is the next word."
  {"rg" ["-e" "--regexp" "-f" "--file" "-g" "--glob" "--iglob" "-t" "--type"
         "-T" "--type-not" "-A" "-B" "-C" "--after-context" "--before-context"
         "--context" "-m" "--max-count" "-j" "--threads" "-M" "--max-columns"
         "--color" "--colors" "--sort" "--sortr" "-r" "--replace" "-d" "--max-depth"
         "--max-filesize" "--pre" "--pre-glob" "--type-add" "-E" "--encoding"]
   "grep" ["-e" "--regexp" "-f" "--file" "-A" "-B" "-C" "-m" "--max-count" "-d" "-D" "--label" "--color"]
   "egrep" ["-e" "-f" "-A" "-B" "-C" "-m"] "fgrep" ["-e" "-f" "-A" "-B" "-C" "-m"]
   "ag" ["-G" "-A" "-B" "-C" "-m"] "ack" ["-A" "-B" "-C" "-m"]
   "head" ["-n" "-c" "--lines" "--bytes"] "tail" ["-n" "-c" "--lines" "--bytes"]
   "sed" ["-e" "--expression" "-f" "--file" "-l"]
   "fd" ["-e" "--extension" "-t" "--type" "-d" "--max-depth" "-E" "--exclude" "-c" "--color" "-j" "--threads" "-S" "--size"]
   "nl" ["-b" "-s" "-w" "-v" "-i"] "wc" ["--files0-from"]
   "tree" ["-L" "-I" "-P"] "eza" ["-L" "--level" "-I" "--ignore-glob"]
   "exa" ["-L" "--level" "-I"] "ls" ["-I" "--ignore" "-w" "--width"]
   "du" ["-d" "--max-depth"] "xxd" ["-l" "-s" "-c"] "od" ["-N" "-j" "-t"]
   "jq" ["--arg" "--argjson" "--slurpfile" "--rawfile" "-L"]})

(defn shell-positional-args "ARGS without their flags and the values those flags take." [program args]
  (def valued (or (shell-flag-values program) []))
  (def out @[])
  (var flags-done false)
  (var i 0)
  (while (< i (length args))
    (def w (args i))
    (++ i)
    (cond flags-done (array/push out w)
          (= w "--") (set flags-done true)
          (shell-flag? w) (when (and (index-of w valued) (not (string/find "=" w))) (++ i))
          (array/push out w)))
  out)

(defn shell-flag-value "The value after the first of FLAGS in ARGS, next word or after an =." [args & flags]
  (var found nil)
  (loop [i :range [0 (length args)] :until found
         flag :in flags :until found]
    (def w (args i))
    (cond (= w flag) (set found (or (get args (inc i)) false))
          (and (> (length w) (inc (length flag))) (string/has-prefix? (string flag "=") w))
          (set found (string/slice w (inc (length flag))))))
  (or found nil))

(def- shell-command-entries-ref @[nil])

(defn shell-program-entries
  "The entries one simple command contributes: PROGRAM with ARGS, TEXT its
  source span, each [FAMILY SOURCE DETAIL]."
  [program args text]
  (def family (some (fn [[f names]] (when (index-of program names) f)) (pairs shell-programs)))
  (def positional (shell-positional-args program args))
  (defn each-of [family paths &opt detail] (map |[family $ detail] paths))
  (cond
    (index-of program shell-transparent-programs) @[]
    (index-of program ["sh" "bash" "zsh" "dash"])
    (if-let [i (find-index |(and (shell-flag? $) (string/find "c" $)) args)
             script (get args (inc i))]
      ((shell-command-entries-ref 0) script)
      (each-of :command [text]))
    (and (= program "git") (= (first positional) "grep"))
    (each-of :search [(first (shell-positional-args "grep" (array/slice args (inc (index-of "grep" args)))))])
    (nil? family) (each-of :command [text])
    (= program "sed")
    (let [in-place (some |(or (string/has-prefix? "--in-place" $)
                              (and (shell-flag? $) (not (string/has-prefix? "--" $)) (string/find "i" $))) args)
          script (shell-flag-value args "-e" "--expression")
          files (if (or script (shell-flag-value args "-f" "--file")) positional (array/slice positional 1))
          script (string/trim (or script (first positional) "") " \t")]
      (if in-place
        (each-of :edit files)
        (each-of :read files (and (= 1 (length files))
                                  (when-let [m (peg/match ~(* (<- :d+) (? (* "," (<- :d+))) "p" -1) script)]
                                    (if (m 1) (string (m 0) "-" (m 1)) (m 0)))))))
    (index-of program ["head" "tail"])
    (let [count (string/triml (or (shell-flag-value args "-n" "--lines")
                                  (some |(and (shell-flag? $) (digits? (string/slice $ 1)) (string/slice $ 1)) args)
                                  "") "+-")]
      (each-of :read positional (and (digits? count) (if (= program "head") (string "1-" count) (string "last " count)))))
    (= program "jq") (each-of :read (array/slice positional 1))
    (= family :read) (each-of :read positional)
    (= program "find")
    (if (some |(index-of $ ["-delete" "-exec" "-execdir" "-ok" "-fprint"]) args)
      (each-of :command [text])
      (each-of :search [(or (shell-flag-value args "-name" "-iname" "-path" "-ipath" "-regex" "-iregex")
                            (and (not (empty? args)) (not (shell-flag? (first args))) (first args))
                            ".")]))
    (= program "fd")
    (if (some |(index-of $ ["-x" "--exec" "-X" "--exec-batch"]) args)
      (each-of :command [text])
      (each-of :search [(first positional)]))
    (= family :search) (each-of :search [(or (shell-flag-value args "-e" "--regexp") (first positional))])
    (= family :list) (each-of :list (if (empty? positional) ["."] positional))
    (= family :wait) (each-of :wait [(first positional)])
    @[]))

(defn shell-command-entries
  "The entries COMMAND -- a shell command string -- contributes, in order, as
  [FAMILY SOURCE DETAIL]: what each simple command reads, searches, lists or
  waits on, a command for anything else (named by its whole pipeline), a
  write for every redirect into a file."
  [command]
  (def command (or command ""))
  (def all @[])
  (each pipeline (shell-pipelines command)
    (def out @[])
    (def text (string/trim (string/slice command ((first pipeline) :start) (min (length command) ((last pipeline) :end))) " \t\n"))
    (eachp [i stage] pipeline
      (def filters (if (zero? i) [] shell-filters))
      (def words (shell-strip-prefix (stage :words)))
      (def program (and (not (empty? words)) (shell-program-name (first words))))
      (cond (stage :substitution) (array/push out [:command text nil])
            (or (nil? program) (index-of program filters)) nil
            (array/concat out (shell-program-entries program (array/slice words 1) text)))
      (each [op target] (stage :redirects)
        (cond (and (= op "<") (zero? i)) (array/push out [:read target nil])
              # NUL is Windows' /dev/null, whatever its case.
              (and (index-of op [">" ">>" ">|" "&>" "<>"]) (not= target "/dev/null")
                   (not= "nul" (string/ascii-lower (string target))))
              (array/push out [:write target nil]))))
    # Sent to the background it returns at once: what it sleeps on is not
    # waited for, and a call that only starts it ran a command.
    (if ((first pipeline) :background)
      (let [kept (filter |(not= :wait ($ 0)) out)]
        (array/concat all (if (= (length kept) (length out)) out [[:command text nil] ;kept])))
      (array/concat all out)))
  all)

(put shell-command-entries-ref 0 shell-command-entries)

# ------------------------------------------------------------- the snippet
# A snippet read into a light tree: [:list ...] for a call, [:tuple ...],
# [:struct ...] for the constructors, [:string text], [:quote n], [:quasi n],
# [:unquote n], and tokens as the text spells them.  Nothing evaluates, so a
# half-streamed snippet is just text whose open forms close at its end.

(def snippet-transparent-operators
  "Janet operators that only compute: a snippet made of these and the heads
  did nothing but what its heads say."
  ["do" "if" "when" "unless" "and" "or" "not" "cond" "case" "match" "let" "if-let"
   "when-let" "if-not" "when-not" "fn" "loop" "seq" "catseq" "tabseq" "generate" "for" "each" "eachp" "eachk"
   "eachy" "repeat" "forever" "while" "break" "try" "defer" "edefer" "with-dyns" "label" "return"
   "quote" "quasiquote" "unquote" "splice" "->" "->>" "-?>" "-?>>" "as->" "comment"
   "map" "mapcat" "filter" "keep" "reduce" "reduce2" "accumulate" "find" "find-index" "count" "all"
   "some" "any?" "every?" "sum" "product" "+" "-" "*" "/" "%" "mod" "rem" "div" "<" ">" "<=" ">=" "="
   "not=" "deep=" "deep-not=" "compare" "compare=" "compare<" "compare>" "inc" "dec" "max" "min" "max-of"
   "min-of" "mean" "abs" "string" "describe" "buffer" "tuple" "array" "table" "struct" "symbol" "keyword"
   "get" "get-in" "in" "length" "keys" "values" "pairs" "kvs" "frequencies" "distinct" "sort" "sort-by"
   "sorted" "sorted-by" "reverse" "first" "last" "slice" "take" "drop" "take-while" "drop-while"
   "take-until" "drop-until" "interpose" "interleave" "partition" "partition-by" "flatten" "zipcoll"
   "merge" "invert" "type" "print" "printf" "prin" "prinf" "eprint" "eprintf" "eprin" "pp" "tracev"
   "identity" "comp" "partial" "apply" "complement" "juxt" "error" "errorf" "assert" "range" "index-of"
   "has-key?" "has-value?" "group-by" "update" "freeze" "thaw" "tuple/slice" "array/slice"
   "array/new" "table/clone" "table/to-struct" "struct/to-table" "scan-number" "parse" "json/encode"
   "json/decode" "os/clock" "os/time" "os/date" "os/cwd" "os/getenv" "os/environ" "dyn" "help" "doc" "$"
   "util/lines" "util/trim"])

(def snippet-pure-prefixes
  "Module prefixes whose every function only computes."
  ["string/" "peg/" "math/" "buffer/slice" "tuple/" "int/"])

(def snippet-definition-operators
  "Operators that define: the snippet changed the running image by name."
  ["def" "def-" "defn" "defn-" "var" "var-" "defmacro" "defmacro-" "varfn" "defglobal" "varglobal"
   "define-hook" "define-memory" "define-skill" "define-tool" "defl" "registry/defl"])

(def snippet-mutators
  "Operators that change the place their first argument names: a local's,
  harmless; anything else, the running image."
  ["set" "put" "put-in" "update-in" "array/push" "array/pop" "array/concat" "array/insert"
   "array/remove" "array/fill" "buffer/push" "buffer/push-string" "buffer/push-byte" "table/setproto"
   "setdyn"])

(defn- read-tree
  "TEXT read tolerantly into the light tree's top-level nodes."
  [text]
  (def len (length text))
  (var pos 0)
  (defn ch [i] (when (< i len) (text i)))
  (defn skip-blank []
    (var going true)
    (while (and going (< pos len))
      (def c (text pos))
      (cond (index-of c [32 9 10 13]) (++ pos)
            (= c (chr "#")) (set pos (or (string/find "\n" text pos) len))
            (set going false))))
  (defn terminator? [c] (or (index-of c [32 9 10 13]) (string/find (string/from-bytes c) "()[]{}\"'`~,;")))
  (defn token []
    (def start pos)
    (while (and (< pos len) (not (terminator? (text pos)))) (++ pos))
    (when (= start pos) (++ pos))
    (string/slice text start pos))
  (var node nil)
  (defn items [close]
    (def out @[])
    (var done false)
    (while (not done)
      (skip-blank)
      (cond (>= pos len) (set done true)
            (= (text pos) close) (do (++ pos) (set done true))
            (index-of (text pos) [(chr ")") (chr "]") (chr "}")]) (++ pos)
            (array/push out (node))))
    out)
  (defn next-node []
    (skip-blank)
    (if (or (>= pos len) (index-of (text pos) [(chr ")") (chr "]") (chr "}")])) nil (node)))
  (set node
       (fn []
         (def c (text pos))
         (cond
           (= c (chr "@"))
           (do (++ pos) (if (and (< pos len) (index-of (text pos) [(chr "(") (chr "[") (chr "{") (chr "\"") (chr "`")]))
                          (let [n (node)] (if (= :list (first n)) [:tuple ;(array/slice n 1)] n))
                          (string "@" (token))))
           (= c (chr "(")) (do (++ pos) [:list ;(items (chr ")"))])
           (= c (chr "[")) (do (++ pos) [:tuple ;(items (chr "]"))])
           (= c (chr "{")) (do (++ pos) [:struct ;(items (chr "}"))])
           (= c (chr "\""))
           (do (++ pos)
             (def b @"")
             (var done false)
             (while (and (not done) (< pos len))
               (def d (text pos))
               (cond (= d (chr "\\"))
                     (do (when-let [e (ch (inc pos))]
                           (buffer/push-byte b (case e (chr "n") 10 (chr "t") 9 (chr "r") 13 (chr "0") 0 e)))
                       (+= pos 2))
                     (= d (chr "\"")) (do (++ pos) (set done true))
                     (do (buffer/push-byte b d) (++ pos))))
             (set pos (min pos len))
             [:string (string b)])
           (= c (chr "`"))
           (do (var n 0)
             (while (= (ch pos) (chr "`")) (++ n) (++ pos))
             (def fence (string/repeat "`" n))
             (def close (string/find fence text pos))
             (def body (string/slice text pos (or close len)))
             (set pos (if close (+ close n) len))
             [:string (if (string/has-prefix? "\n" body) (string/slice body 1) body)])
           (= c (chr "'")) (do (++ pos) [:quote (next-node)])
           (= c (chr "~")) (do (++ pos) [:quasi (next-node)])
           (= c (chr ",")) (do (++ pos) [:unquote (next-node)])
           (= c (chr ";")) (do (++ pos) (or (next-node) ""))
           (token))))
  (items nil))

(defn- number-token? [s] (and (string? s) (truthy? (peg/match ~(* (? "-") (+ (* :d+ (? (* "." :d*))) (* "." :d+)) -1) s))))

(defn number-text?
  "Whether TEXT spells a plain number: digits with at most one point, 12, 0.5 or .5."
  [text]
  (truthy? (peg/match ~(* (+ (* :d+ (? (* "." :d*))) (* "." :d+)) -1) text)))

(defn snippet-calls
  "The calls TEXT -- a snippet -- makes, read statically: [CALLS UNKNOWN],
  CALLS as [VERB SOURCE] in order with SOURCE the literal text the head's
  source argument spells, [:argv WORDS] for a literal vector of strings,
  [:dynamic GUESS] when the argument is computed
  (GUESS its last string literal), or nil when the head names none; UNKNOWN
  the operators neither the heads nor the transparent operators name."
  [text]
  (def heads (activity-heads))
  (def calls @[])
  (def unknown @[])
  (def locals @{})
  (defn call [verb source] (array/push calls [verb source]))
  (defn unknown! [name] (unless (index-of name unknown) (array/push unknown name)))
  (defn guess [n]
    (when (tuple? n)
      (if (= :string (first n))
        (let [t (n 1)] (and (pos? (length t)) (not (string/find "%" t)) t))
        (some guess (reverse (tuple/slice n 1))))))
  (defn source-of [n]
    (when (not (nil? n))
      (cond (and (tuple? n) (= :string (first n))) (n 1)
            (and (string? n) (pos? (length n)) (or (= (n 0) (chr ":")) (number-token? n))) n
            # A literal argv, (sh ["printf" "a\nb"]): the command it runs,
            # each word as the shell would spell it, the receipt's spelling.
            (and (tuple? n) (= :tuple (first n)) (> (length n) 1)
                 (all |(and (tuple? $) (= :string (first $))) (tuple/slice n 1)))
            [:argv (map |($ 1) (tuple/slice n 1))]
            [:dynamic (guess n)])))
  (var walk nil)
  (defn forms [nodes] (each n nodes (walk n)))
  (defn walk-quasi [n]
    (when (tuple? n)
      (case (first n)
        :unquote (walk (n 1))
        (each m (tuple/slice n 1) (walk-quasi m)))))
  (defn bind-locals [binding]
    (when (and (tuple? binding) (= :tuple (first binding)))
      (loop [i :range [1 (length binding) 2]]
        (def b (binding i))
        (when (string? b) (put locals b true)))))
  (defn operator [name args]
    (def row (heads name))
    (cond
      (or (locals name) (string/has-prefix? ":" name)) (forms args)
      row
      (let [[family spec] row]
        (call name (cond (number? spec) (source-of (get args spec))
                         (keyword? spec) (source-of (get args (inc (or (index-of (string spec) args) -2))))))
        (unless (= family :define) (forms args)))
      (index-of name snippet-definition-operators)
      (call name (let [a (first args)] (and (string? a) a)))
      (index-of name ["let" "if-let" "when-let" "loop" "seq" "catseq" "tabseq" "generate" "for" "each" "eachp" "eachk"])
      (do (bind-locals (first args)) (forms args))
      (index-of name ["quote" "comment"]) nil
      (index-of name snippet-mutators)
      (do (def place (first args))
        (when (and (string? place) (not (locals place))) (unknown! name))
        (forms args))
      (do (unless (or (index-of name snippet-transparent-operators)
                      (some |(string/has-prefix? $ name) snippet-pure-prefixes)
                      (string/has-suffix? "?" name))
            (unknown! name))
        (forms args))))
  (set walk
       (fn [n]
         (when (tuple? n)
           (case (first n)
             :list (let [h (get n 1)]
                     (if (and (string? h) (pos? (length h)))
                       (operator h (tuple/slice n 2))
                       (forms (tuple/slice n 1))))
             :tuple (forms (tuple/slice n 1))
             :struct (forms (tuple/slice n 1))
             :quasi (walk-quasi (n 1))
             :unquote (walk (n 1))
             nil))))
  (forms (read-tree (or text "")))
  [calls unknown])

(def snippet-note-limit "How many characters of a snippet's note a title keeps." 240)

(defn snippet-note
  "The note a snippet opens with: its leading comment lines (`#', or a
  model's `;;'), the marks and blanks stripped and joined by a space; nil
  when the snippet opens with a form."
  [text]
  (def lines @[])
  (var done false)
  (each raw (string/split "\n" (or text ""))
    (unless done
      (def line (string/trim raw " \t\r"))
      (cond (empty? line) nil
            (index-of (line 0) [(chr "#") (chr ";")])
            (let [body (string/trim (string/triml line "#;") " \t")]
              (unless (empty? body) (array/push lines body)))
            (set done true))))
  (unless (empty? lines) (util/clip-ellipsis (string/join lines " ") snippet-note-limit)))

(defn snippet-head-line "TEXT's first line that is code -- not blank, not a comment." [text]
  (find |(and (pos? (length $)) (not (index-of ($ 0) [(chr "#") (chr ";")])))
        (map |(string/trim $ " \t\r") (string/split "\n" (or text "")))))

# -------------------------------------------------------- a call's entries

(defn receipt-calls "The calls stamped on a result's METADATA, [VERB SOURCE] in order." [metadata]
  (def stamps (and (dictionary? metadata) (metadata "calls")))
  (seq [s :in (if (indexed? stamps) stamps [])
        :when (and (dictionary? s) (string? (s "verb")))
        :let [src (s "source")]]
    [(s "verb") (cond (string? src) src (number? src) (string src))]))

(defn distinct-entries
  "ENTRIES in order without one an earlier entry already names (family and
  source), but for waits: two pauses of a second are two seconds waited."
  [entries]
  (def seen @{})
  (seq [e :in entries
        :let [k [(e 0) (e 1)]]
        :when (or (= :wait (e 0)) (not (seen k)))]
    (put seen k true)
    e))

(defn activity-from-entries
  "The activity ENTRIES make: distinct entries, the family by severity, and
  whether it groups."
  [entries &named unknown note head error]
  (def entries (distinct-entries entries))
  (def family (or (some (fn [[f p]] (and (not (p :group)) (not= f :eval) (find |(= f ($ 0)) entries) f))
                        (reverse activity-families))
                  (and unknown :eval)
                  (get-in entries [0 0])
                  :eval))
  @{:family family :entries entries :note note :head head
    :groupable (and (not (empty? entries)) (not unknown) (not error)
                    (all |((family-props ($ 0)) :group) entries))})

(defn activity-same-file? "Whether SOURCE as a call spelled it is PATH the diff names." [source path]
  (and (string? source)
       (let [s (if (string/has-prefix? "./" source) (string/slice source 2) source)]
         (or (= s path) (string/has-suffix? (string "/" path) s)))))

(def shell-tool-names
  "The tool names whose command string is a shell command, not a snippet."
  ["snippet" "run" "bash" "shell" "sh" "exec_command" "evolved_shell"])

(def tool-command-keys "The keys whose string is a call's executable text." ["command" "cmd" "code" "form"])

(defn- diff-files
  "[path family] for each file METADATA's workspace diff names: :write for
  a file the diff creates (its patch from /dev/null), :edit otherwise."
  [metadata]
  (def files (get-in (if (dictionary? metadata) metadata {}) ["workspace_diff" "files"]))
  (seq [f :in (if (indexed? files) files []) :when (and (dictionary? f) (string? (f "path")))]
    (def patch (string (or (f "patch") "")))
    [(f "path") (if (or (string/find "new file mode" patch) (string/find "--- /dev/null" patch)) :write :edit)]))

(defn tool-call-activity
  "The activity of one tool call NAME over COMMAND, its executable text
  (complete or streaming).  METADATA, the result's once it exists, carries
  receipts and the workspace diff that outrank what the text suggests.  Nil
  for a tool this module has no words for, or a call not yet saying what
  it runs."
  [name command &named metadata error]
  (defn with-diff [entries]
    [;entries
     ;(seq [[path family] :in (diff-files metadata)
            :when (not (some (fn [[f s]] (and (index-of f [:write :edit]) (activity-same-file? s path))) entries))]
        [family path nil])])
  (cond
    (nil? command) nil
    (= name "eval")
    (let [heads (activity-heads)
          [static unknown] (snippet-calls command)
          receipts (receipt-calls metadata)
          stamps (let [c (and (dictionary? metadata) (metadata "calls"))] (if (indexed? c) c []))
          families (tabseq [s :in stamps
                            :when (and (dictionary? s) (string? (s "verb")) (string? (s "family"))
                                       (family-table (keyword (s "family"))))]
                     (s "verb") (keyword (s "family")))
          verbs (filter |(or (heads $) (families $)) (map first receipts))
          dynamic @[] kept @[]]
      # A literal argv's receipt joined its words with spaces before
      # receipts quoted them: such a receipt is that argv, not a script
      # whose newlines start more commands.
      (def argv-text @{})
      (each [verb source] static
        (def shell (= :shell (get-in heads [verb 0])))
        (def guessed (and (tuple? source) (= :dynamic (first source))))
        (def argv (and (tuple? source) (= :argv (first source)) (source 1)))
        (def text (and argv (string/join (map util/shell-word argv) " ")))
        (when (and argv shell) (put argv-text [verb (string/join argv " ")] text))
        (cond (and guessed shell) (array/push dynamic verb)
              argv (array/push kept [verb (if shell text (last argv))])
              (array/push kept [verb (if guessed (source 1) source)])))
      (def calls (distinct [;(map (fn [[verb text]] [verb (get argv-text [verb text] text)]) receipts) ;kept]))
      (def entries @[])
      (each [verb text] calls
        (def source (when (string? text) text))
        (def kind (if (index-of verb snippet-definition-operators) :define
                      (or (get-in heads [verb 0]) (families verb))))
        (cond (and kind (not= kind :shell)) (array/push entries [kind source nil])
              (nil? kind) nil
              source (array/concat entries (shell-command-entries source))
              (array/push entries [:command nil nil])))
      (activity-from-entries (with-diff entries)
                             :unknown (or (some |(not (index-of $ verbs)) unknown)
                                          (some |(not (index-of $ verbs)) dynamic))
                             :note (snippet-note command)
                             :head (snippet-head-line command)
                             :error error))
    (index-of name shell-tool-names)
    (let [line (string/trim command " \t\n\r")]
      (unless (empty? line)
        (activity-from-entries (with-diff (let [e (shell-command-entries command)]
                                            (if (empty? e) [[:command line nil]] e)))
                               :head (snippet-head-line command) :error error)))))

(defn partial-json-string
  "The string value TEXT -- a JSON object, perhaps cut short -- gives the
  earliest-named of KEYS, its streamed prefix when unterminated; nil when
  that key names no string."
  [text keys]
  (def hits (seq [k :in keys :let [i (string/find (string "\"" k "\"") text)] :when i] [i k]))
  (when-let [[i k] (first (sort hits))]
    (def m (peg/match ~(* (any (set " \t\n\r")) ":" (any (set " \t\n\r")) "\"" ($)) text (+ i 2 (length k))))
    (when m
      (def b @"")
      (var p (m 0))
      (var done false)
      (while (and (not done) (< p (length text)))
        (def c (text p))
        (cond (= c (chr "\"")) (set done true)
              (= c (chr "\\"))
              (let [e (get text (inc p))]
                (cond (nil? e) (set done true)
                      (= e (chr "u"))
                      (let [hex (string/slice text (+ p 2) (min (length text) (+ p 6)))]
                        (if (= 4 (length hex))
                          (do (buffer/push b (json/decode (string "\"\\u" hex "\""))) (+= p 6))
                          (set done true)))
                      (do (buffer/push-byte b (case e (chr "n") 10 (chr "t") 9 (chr "r") 13 (chr "b") 8 (chr "f") 12 e))
                        (+= p 2))))
              (do (buffer/push-byte b c) (++ p))))
      (string b))))

(defn- whole-json [arguments]
  (when (and (string? arguments) (string/has-suffix? "}" (string/trimr arguments)))
    (try (json/decode arguments) ([_] nil))))

(defn quoted-string "V as a Janet string literal: its \\ and \" escaped." [v]
  (string "\"" (string/replace-all "\"" "\\\"" (string/replace-all "\\" "\\\\" v)) "\""))

(def- string-ref (peg/compile ~(* "($" (any (set " \t\n")) "\"" (<- (any (if-not "\"" 1))) "\")" ($))))

(defn resolve-string-refs
  "TEXT with each ($ \"name\") a call's STRINGS table holds replaced by
  (SHOW value), by default the value as a Janet string literal, so the form
  reads as the one that ran."
  [text strings &opt show]
  (default show quoted-string)
  (if (or (not (dictionary? strings)) (not (string/find "($" text)))
    text
    (let [out @""]
      (var i 0)
      (while (< i (length text))
        (def m (peg/match string-ref text i))
        (def v (and m (strings (m 0))))
        (if (bytes? v)
          (do (buffer/push out (show v)) (set i (m 1)))
          (do (buffer/push-byte out (in text i)) (++ i))))
      (string out))))

(defn tool-argument-text
  "The string value of the first of KEYS that tool ARGUMENTS -- complete or
  streaming JSON -- names, its ($ \"name\") references resolved from the
  call's strings."
  [arguments keys]
  (defn named [root]
    (when-let [v (some |(let [v (root $)] (and (string? v) v)) keys)]
      (resolve-string-refs v (root "strings"))))
  (when (dictionary? arguments)
    (break (named arguments)))
  (when (and (bytes? arguments) (pos? (length arguments)))
    (def root (whole-json (string arguments)))
    (if (dictionary? root)
      (named root)
      (partial-json-string (string arguments) keys))))

(defn tool-arguments-activity
  "`tool-call-activity` over a call's raw ARGUMENTS JSON, the command under
  `tool-command-keys`."
  [name arguments &named metadata error]
  (tool-call-activity name (tool-argument-text arguments tool-command-keys) :metadata metadata :error error))

# --------------------------------------------- a tool no family names

(def tool-action-keys "The keys whose value names which action a call takes." ["action" "operation" "op"])
(def tool-qualifier-keys "Keys whose one-word value names what sort of call it is." ["method" "kind" "mode" "type"])
(def tool-query-keys "Keys whose value is what a call searches for or asks."
  ["query" "q" "search" "search_query" "keywords" "keyword" "prompt" "question"])


(defn redact-url-credentials
  "TEXT with a URL's user:password@ and its secret query values read as
  `config/redacted-secret`; any other text as it is."
  [text]
  (def scheme (string/find "://" text))
  (if (nil? scheme) text
    (let [host (+ scheme 3)
          path (or (some |(string/find $ text host) ["/" "?" "#"]) (length text))
          path (min path (or (string/find "/" text host) path) (or (string/find "?" text host) path) (or (string/find "#" text host) path))
          at (last (filter |(< $ path) (string/find-all "@" text host)))
          query (string/find "?" text path)
          fragment (and query (string/find "#" text query))]
      (defn parameter [pair]
        (def is (string/find "=" pair))
        (if (and is (let [n (string/slice pair 0 is)] (or (= "key" (string/ascii-lower n)) (config/secret-key? n))))
          (string (string/slice pair 0 (inc is)) config/redacted-secret)
          pair))
      (string (string/slice text 0 host) (if at config/redacted-secret "")
              (string/slice text (or at host) (or query (length text)))
              (if query (string "?" (string/join (map parameter (string/split "&" (string/slice text (inc query) (or fragment (length text))))) "&")) "")
              (if fragment (string/slice text fragment) "")))))

(defn tool-name-words "Tool NAME as words: `spotify_search' reads `Spotify search'." [name]
  (def words (string/join (filter |(not (empty? $)) (peg/match ~(any (+ (set "_-. ") (<- (some (if-not (set "_-. ") 1))))) name)) " "))
  (if (pos? (length words)) (util/capitalized words) name))

(defn tool-id-key?
  "Whether argument KEY holds an id -- `id', `playlist_id', `trackIds'."
  [key]
  (def lower (string/ascii-lower key))
  (truthy? (or (index-of lower ["id" "ids" "uuid" "guid" "cursor"])
               (some |(and (> (length key) (length $)) (string/has-suffix? $ lower)) ["_id" "_ids" "-id" "-ids" "_uuid"])
               (some |(let [start (- (length key) (length $))]
                        (and (pos? start) (string/has-suffix? $ key) (<= 97 (key (dec start)) 122)))
                     ["Id" "Ids" "ID" "IDs"]))))

(defn- ordered-keys
  "ROOT's keys in the order ARGUMENTS spells them (a decoded table forgets it)."
  [root arguments]
  (sort-by |(or (string/find (string "\"" $ "\"") arguments) math/inf) (keys root)))

(defn tool-argument-action
  "The action ROOT takes in words and the key it is under: [WORDS KEY] or nil."
  [root]
  (some (fn [k]
          (def v (root k))
          (def t (and (string? v) (string/trim v " ")))
          (when (and t (pos? (length t))
                     (or (index-of k tool-action-keys)
                         (and (<= (length t) 24) (peg/match ~(* :a (any (+ :w (set "_-"))) -1) t))))
            [(string/ascii-lower (string/replace-all "_" " " t)) k]))
        [;tool-action-keys ;tool-qualifier-keys]))

(defn tool-argument-subject
  "The subject of ROOT as a title prints it: the first query quoted, else
  the first other text that is no id, else an id, else the first number; an
  array by its first member and how many more.  Never the action's text or
  a secret's value."
  [root arguments &opt action-key]
  (defn text [v]
    (cond (string? v)
          (let [line (string/trim (string/replace-all "\n" " " (redact-url-credentials v)) " \t\r")]
            (and (pos? (length line)) (util/clip-ellipsis line 60)))
          (indexed? v)
          (when-let [line (and (pos? (length v)) (string? (v 0)) (text (v 0)))]
            (if (> (length v) 1) (string line " +" (dec (length v))) line))))
  (def ks (filter |(not (config/secret-key? $)) (ordered-keys root arguments)))
  (or (some |(when-let [l (text (root $))] (string "'" l "'")) tool-query-keys)
      (some |(and (not= $ action-key) (not (tool-id-key? $)) (text (root $))) ks)
      (some |(and (not= $ action-key) (text (root $))) ks)
      (some |(let [v (root $)] (and (number? v) (string v))) ks)))

(defn tool-arguments-parts "[ACTION SUBJECT] of a call's ARGUMENTS JSON, nil each while not whole." [arguments]
  (def root (whole-json arguments))
  (if (dictionary? root)
    (let [[action key] (or (tool-argument-action root) [nil nil])]
      [action (tool-argument-subject root arguments key)])
    [nil nil]))

(defn tool-arguments-words
  "What a call of a tool no family names did, in words: its name as words,
  the action its ARGUMENTS take and their subject.  Nil for eval, a shell
  tool and a call not yet named."
  [name arguments]
  (when (and (string? name) (pos? (length name)) (not= name "eval") (not (index-of name shell-tool-names)))
    (def [action subject] (tool-arguments-parts arguments))
    (string (tool-name-words name) (if action (string ": " action) "") (if subject (string " " subject) ""))))

(defn tool-arguments-detail "The action and subject a card's title prints after the tool's name, or nil." [arguments]
  (def [action subject] (tool-arguments-parts arguments))
  (when (or action subject) (string/join (filter identity [action subject]) " ")))

# --------------------------------------------------------------------- words

(def activity-source-limit "How many characters of one source a title prints." 60)

(defn activity-source-text "SOURCE as a title prints it for FAMILY." [family source]
  (def cut (util/clip-ellipsis (string/replace-all "\n" " " (string/trim source " \n")) activity-source-limit))
  (cond (= :pattern ((family-props family) :source)) (string "'" cut "'")
        (and (= family :wait) (number-text? cut)) (string cut "s")
        (and (= family :poll) (digits? cut)) "the background job's result"
        (and (= family :list) (index-of cut ["." "./"])) "the folder"
        cut))

(def- duration-units
  {"s" 1 "sec" 1 "secs" 1 "second" 1 "seconds" 1 "m" 60 "min" 60 "mins" 60 "minute" 60 "minutes" 60
   "h" 3600 "hr" 3600 "hrs" 3600 "hour" 3600 "hours" 3600 "d" 86400 "day" 86400 "days" 86400})

(defn parse-duration "Seconds for TEXT, a sum of terms like 2h, 30 min, 1h 30m; nil otherwise." [text]
  (def m (peg/match ~(* (some (* (<- (any :d)) (any " ") (<- (some (range "az"))) (any " "))) -1) text))
  (when m
    (var total 0)
    (var ok true)
    (each [n unit] (partition 2 m)
      (if-let [s (duration-units unit)]
        (+= total (* s (if (empty? n) 1 (scan-number n))))
        (set ok false)))
    (and ok total)))

(defn waits-text
  "Several waits in words: the time they took together when every one says
  it, else how many there were."
  [sources]
  (def seconds (map |(cond (nil? $) nil (number-text? $) (scan-number (if (string/has-prefix? "." $) (string "0" $) $))
                           (parse-duration $))
                    sources))
  (if (all identity seconds)
    (let [total (sum seconds)]
      (cond (>= total 60) (util/duration-text total)
            (= total (math/floor total)) (string/format "%ds" total)
            (string (string/trimr (string/trimr (string/format "%.2f" total) "0") ".") "s")))
    (case (length sources) 1 "" 2 "twice" (string (length sources) " times"))))

(defn activity-source-target
  "What a click on SOURCE opens for FAMILY: [:path SOURCE] or [:url SOURCE],
  nil where a source is a pattern, a count or code."
  [family source]
  (def kind ((family-props family) :source))
  (when (and (index-of kind [:path :url]) (string? source) (not (empty? (string/trim source))))
    [kind source]))

(defn activity-entries-phrases
  "ENTRIES as phrases, one per family in first-appearance order: [VERB TEXT
  DETAIL TARGET]."
  [entries &named running]
  (seq [family :in (distinct (map first entries))
        :let [es (filter |(= family ($ 0)) entries)
              props (family-props family)
              sources (distinct (filter identity (map |($ 1) es)))
              n (if (= family :wait) (length es) (+ (length sources) (count |(nil? ($ 1)) es)))
              source (and (= 1 n) (first sources))]]
    [(props (if running :present :past))
     (cond source (activity-source-text family source)
           (= family :wait) (waits-text (map |($ 1) es))
           (string n " " (props (if (= 1 n) :one :many))))
     (and source (= 1 (length es)) (get-in es [0 2]))
     (and source (activity-source-target family source))]))

(defn activity-title-phrases
  "ACTIVITY's title as phrases: an unknown snippet by its note, else what
  its known calls did, else its first line of code."
  [activity &named running]
  (def entries (activity :entries))
  (def eval? (= :eval (activity :family)))
  (cond (and eval? (activity :note)) [[nil (activity :note) nil nil]]
        (or (not (empty? entries)) (not eval?)) (activity-entries-phrases entries :running running)
        (activity :head) [[nil (activity :head) nil nil]]
        [[((family-props :eval) (if running :present :past)) "" nil nil]]))

(defn activity-phrases-text "PHRASES joined as a title reads: `Read 4 files, Searched 'x''." [phrases]
  (string/join (seq [[verb text detail] :in phrases
                     :let [rest (string text (if detail (string " (" detail ")") ""))]]
                 (cond (nil? verb) rest (empty? rest) verb (string verb " " rest)))
               ", "))

(defn activity-entries-title "ENTRIES in words, nil for none." [entries &named running]
  (unless (empty? entries) (activity-phrases-text (activity-entries-phrases entries :running running))))

(defn activity-title "ACTIVITY in words -- a card's title." [activity &named running]
  (activity-phrases-text (activity-title-phrases activity :running running)))

(defn activity-bar-verb
  "ACTIVITY as a running call's verb: its note as the model wrote it, else
  its words lower case and present tense: `reading src/x.janet'."
  [activity]
  (def text (or (activity :note)
                (let [t (or (activity-entries-title (activity :entries) :running true) "evaluating")]
                  (string (string/ascii-lower (string/slice t 0 1)) (string/slice t 1)))))
  (util/clip-ellipsis (string/replace-all "\n" " " text) 48))

(defn tool-activity-verb
  "The verb a running call reads by and its family: [VERB KIND], `running
  NAME' and :default for a call with no words (`running tool' before the
  provider names it)."
  [name &opt arguments]
  (def named (and (bytes? name) (pos? (length name))))
  (def activity (and named (tool-arguments-activity (string name) (or arguments ""))))
  (if activity
    [(activity-bar-verb activity) (activity :family)]
    [(string "running " (if named name "tool")) :default]))

# --------------------------------------------- the gateway's reads

(def families
  "Every family, in severity order, as the activity read lists them:
  [family past present one many group? source-kind]."
  (seq [[f p] :in activity-families]
    [f (p :past) (p :present) (p :one) (p :many) (truthy? (p :group)) (p :source)]))

(defn family-plist
  "FAMILY's words: {:past :present :one :many :group :source}, or nil."
  [family]
  (family-table family))

(defn title
  "ACTIVITY in words, as its card titles it (RUNNING: present tense)."
  [activity &opt running]
  (activity-title activity :running running))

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
  "One call of tool NAME with ARGUMENTS in words, as its card titles it,
  else NAME."
  [name arguments]
  (or (when-let [a (try (tool-arguments-activity name arguments) ([_] nil))]
        (util/clip-ellipsis (string/join (filter |(not (empty? $)) (string/split " " (string/replace-all "\n" " " (title a)))) " ") 120))
      name))
