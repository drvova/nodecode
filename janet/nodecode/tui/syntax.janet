# syntax.janet -- the code tokenizers a fenced block and a shell call paint by.
#
# SPDX-License-Identifier: MIT
#
# Port of the syntax section of src/tui/theme.lisp (itself the Zig
# syntax_highlight.zig tokenizeLine / tokenizeShell).  A token is a tuple
# [start end kind] over byte offsets; :plain runs are absent.

(defn token-tone
  "The palette tone a token KIND paints with, or nil for :plain."
  [kind]
  (when (and kind (not= kind :plain)) (keyword "syntax-" kind)))

(defn- word-set [& words] (tabseq [w :in words] w true))

(def keyword-set
  (word-set "abstract" "as" "async" "await" "break" "case" "catch"
            "class" "const" "continue" "default" "defer" "do" "else"
            "enum" "export" "extends" "extern" "finally" "fn" "for"
            "from" "function" "if" "impl" "implements" "import" "in"
            "inline" "interface" "is" "let" "match" "mod" "module"
            "namespace" "new" "package" "private" "protected" "public"
            "pub" "return" "static" "struct" "switch" "this" "throw"
            "trait" "try" "type" "union" "unsafe" "use" "using" "var"
            "while" "with" "yield"))
(def zig-keyword-set
  (word-set "allowzero" "align" "and" "anyframe" "anytype" "asm"
            "callconv" "comptime" "errdefer" "error" "linksection"
            "noalias" "nosuspend" "opaque" "orelse" "or" "packed"
            "resume" "suspend" "test" "threadlocal" "unreachable"
            "usingnamespace" "volatile"))
(def python-keyword-set
  (word-set "assert" "def" "del" "elif" "except" "global" "lambda" "nonlocal" "pass" "raise"))
(def shell-keyword-set
  (word-set "case" "coproc" "done" "elif" "esac" "fi" "select" "then" "time" "until"))
(def go-keyword-set
  (word-set "chan" "fallthrough" "func" "go" "goto" "map" "select"))
(def kotlin-keyword-set
  (word-set "data" "fun" "object" "override" "val" "when"))
(def swift-keyword-set
  (word-set "extension" "func" "guard" "init" "override" "protocol"))
(def sql-keyword-set
  (word-set "all" "alter" "and" "asc" "between" "by" "create" "delete"
            "desc" "distinct" "drop" "end" "exists" "group" "having"
            "inner" "insert" "into" "join" "key" "left" "like" "limit"
            "not" "offset" "on" "or" "order" "outer" "primary" "right"
            "select" "set" "table" "then" "update" "values" "view" "when"
            "where"))
(def constant-set
  (word-set "False" "Infinity" "NaN" "None" "True" "false" "nil" "null"
            "self" "super" "true" "undefined"))
(def builtin-type-set
  (word-set "Array" "Bool" "Boolean" "Error" "Map" "Object" "Option"
            "Result" "Self" "Set" "String" "Vec" "anyerror" "bool"
            "boolean" "byte" "char" "dict" "f16" "f32" "f64" "f80"
            "f128" "float" "i8" "i16" "i32" "i64" "i128" "isize" "list"
            "number" "str" "string" "tuple" "u8" "u16" "u32" "u64"
            "u128" "usize" "void"))
(def builtin-set
  (word-set "Array" "Boolean" "Date" "JSON" "Math" "Object" "Promise"
            "String" "console" "dict" "echo" "eprint" "eprintln" "len"
            "list" "map" "print" "printf" "println" "range" "set" "std"))
(def command-prefix-set
  (word-set "sudo" "env" "command" "time" "exec" "xargs" "nice" "nohup"
            "then" "do" "else" "elif"))

(def language-profiles
  "[aliases profile] rows: a language's keyword set, builtin prefix byte and
  the marks its comments open with, :comments (// and /* where a row names
  none; `#[' opens a PHP attribute).  In a :data language the words are a
  file's own, constants aside; :any-case words are known in capitals too;
  :shell is read as tokenize-shell does; :char-quotes has ' around one
  character only, a lifetime or a quoted form otherwise; :triple-quotes has
  ''' strings; :backtick is what a ` opens where that is no string of one
  line: a :template or a :raw string, which run over lines, or :plain;
  :elements has <p>text</p>, its text the page's own words;
  :bare-urls has url(...) with no quotes; :word-bytes go on a word,
  `font-family'.  A language no row names takes no tokens."
  [[["zig"] {:keywords zig-keyword-set :builtin-prefix (chr "@")}]
   [["python" "py"] {:keywords python-keyword-set :comments ["#"] :triple-quotes true}]
   [["bash" "sh" "shell" "zsh" "fish"] {:shell true}]
   [["sql"] {:keywords sql-keyword-set :comments ["--" "/*"] :any-case true}]
   [["go" "golang"] {:keywords go-keyword-set :backtick :raw}]
   [["kotlin" "kt"] {:keywords kotlin-keyword-set}]
   [["swift"] {:keywords swift-keyword-set}]
   [["ruby" "rb" "r" "perl" "pl"] {:comments ["#"]}]
   [["yaml" "yml" "make" "makefile"] {:comments ["#"] :data true}]
   [["toml"] {:comments ["#"] :data true :triple-quotes true}]
   [["lua"] {:comments ["--"]}]
   [["haskell" "hs"] {:comments ["--"] :char-quotes true}]
   [["rust" "rs"] {:char-quotes true}]
   [["css"] {:comments ["/*"] :bare-urls true :word-bytes "-"}]
   [["scss"] {:bare-urls true :word-bytes "-"}]
   [["lisp" "cl" "common-lisp" "elisp" "emacs-lisp" "scheme" "clojure" "clj" "racket"]
    {:comments [";"] :char-quotes true :backtick :plain :word-bytes "-"}]
   [["js" "javascript" "mjs" "ts" "typescript"] {:backtick :template}]
   [["jsx" "tsx"] {:backtick :template :elements true}]
   [["php"] {:comments ["//" "/*" "#"] :attributes "#["}]
   [["c" "h" "cc" "cpp" "c++" "hpp" "cs" "csharp" "java" "scala"
     "json" "jsonc" "json5" "dart" "proto" "graphql"] {}]])

(defn- digit? [b] (and b (<= 48 b 57)))
(defn- alnum? [b] (and b (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122))))
(defn- whitespace? [b] (or (= b 32) (= b 9) (= b 10) (= b 13) (= b 12)))
(defn- blank? [b] (or (= b 32) (= b 9) (= b 13) (= b 10)))
(defn- in-set? [chars b] (and b (string/find (string/from-bytes b) chars)))
(defn- char-kind [b]
  (cond (in-set? "+-*/%=!<>&|^~?:.@" b) :operator
        (in-set? "(){}[],;" b) :punctuation
        :plain))

(defn scan-quoted-string
  "End of the quoted run opened at START; backslash escapes skip a byte and an
  unterminated quote runs to the end."
  [text start quote]
  (def len (length text))
  (var i (inc start))
  (var done false)
  (while (and (< i len) (not done))
    (def b (in text i))
    (set i (min (+ i (if (= b 92) 2 1)) len))
    (when (= b quote) (set done true)))
  i)

(defn- number-start? [text i]
  (def b (in text i))
  (or (digit? b) (and (= b 46) (< (inc i) (length text)) (digit? (in text (inc i))))))

(defn scan-run
  "End of the run of ASCII letters, digits and the bytes of EXTRA from START."
  [text start extra]
  (var i start)
  (while (and (< i (length text)) (let [b (in text i)] (or (alnum? b) (in-set? extra b)))) (++ i))
  i)

(defn- prefix-at? [text i prefix]
  (def e (+ i (length prefix)))
  (and (<= e (length text)) (= prefix (string/slice text i e))))

(defn- collector []
  (def tokens @[])
  (def state @{:index 0})
  (defn emit [start end kind]
    (unless (or (>= start end) (= kind :plain))
      (def l (last tokens))
      (cond (and l (= (l 1) start) (= (l 2) kind)) (put tokens (dec (length tokens)) [(l 0) end kind])
            (< (length tokens) 512) (array/push tokens [start end kind]))))
  (defn take [end kind] (emit (state :index) end kind) (put state :index end))
  [tokens state emit take])

(defn- profile-for [language]
  (when language
    (def l (string/ascii-lower language))
    (find |(index-of l ($ 0)) language-profiles)))

(defn- scan-shell-variable [text start]
  (def len (length text))
  (cond (>= (inc start) len) (inc start)
        (= (in text (inc start)) 123)
        (if-let [close (string/find "}" text (+ start 2))] (inc close) len)
        (in-set? "?$!#@*" (in text (inc start))) (+ start 2)
        (scan-run text (inc start) "_")))

(def- shell-separators [["|&" 2] ["&&" 2] ["||" 2] [";;" 2] ["|" 1] [";" 1] ["&" 1]])
(def- shell-redirects
  [[">>" 2] ["<<" 2] ["0>>" 3] ["1>>" 3] ["2>>" 3] ["0>&" 4] ["1>&" 4] ["2>&" 4]
   ["0>" 2] ["1>" 2] ["2>" 2] [">" 1] ["<" 1]])

(defn- operator-end [text i ops]
  (when-let [r (find |(prefix-at? text i ($ 0)) ops)] (+ i (r 1))))

(def- here-document
  "A `<<' that opens a here-document: where its mark ends, whether its end
  may be indented (`<<-'), and the word that ends it."
  (peg/compile ~(* "<<" (not "<") (+ (* "-" ($) (constant true)) (* ($) (constant false))) (any (set " \t"))
                   (+ (* "'" '(some (if-not "'" 1)) "'")
                      (* `"` '(some (if-not `"` 1)) `"`)
                      (* (? "\\") '(* (range "az" "AZ" "__") (any (range "az" "AZ" "09" "__"))))))))

(defn- in-arithmetic?
  "Whether an open `((' stands before POS on its line: a `<<' there is a shift."
  [text pos]
  (def line (last (string/split "\n" (string/slice text 0 pos))))
  (> (length (string/find-all "((" line)) (length (string/find-all "))" line))))

(defn tokenize-shell
  "Classified tokens over full shell command TEXT, which may span newlines:
  command position, flags, $VARs, env-assignment prefixes, redirects and #
  comments; a here-document's lines are its own words, plain up to the one
  that ends it.  OPEN, a table tokenize-line passes, says for the next line
  whether a command may stand there after a \\, and which here-documents wait."
  [text &opt open]
  (default open @{})
  (def [tokens st emit take] (collector))
  (def len (length text))
  (def continued (has-key? open :command-position))
  (var command-position (get open :command-position true))
  (put open :command-position nil)
  (def waiting (or (open :here-documents) @[]))
  (put open :here-documents waiting)
  (defn advance [end kind position] (take end kind) (set command-position position))
  (defn start-line [from]
    # A new line at FROM: past the lines of the here-documents that wait.
    (put st :index from)
    (while (and (< (st :index) len) (not (empty? waiting)))
      (def end (or (string/find "\n" text (st :index)) len))
      (def line (string/slice text (st :index) end))
      (def [indented word] (first waiting))
      (when (= word (if indented (string/triml line) line)) (array/remove waiting 0))
      (put st :index (min len (inc end))))
    (set command-position true))
  (unless continued (start-line 0))
  (while (< (st :index) len)
    (def i (st :index))
    (def b (in text i))
    (cond
      # A \ and what it escapes: a line's end does not end the command.
      (= b 92) (do (put st :index (min len (+ i (if (alnum? (get text (inc i))) 1 2))))
                 (when (= (inc i) len) (put open :command-position command-position)))
      (= b 10) (start-line (inc i))
      (blank? b) (put st :index (inc i))
      (and (= b 35) (or (zero? i) (blank? (in text (dec i)))))
      (take (or (string/find "\n" text i) len) :comment)
      (or (= b 34) (= b 39) (= b 96)) (advance (scan-quoted-string text i b) :string false)
      (= b 36)
      (cond (prefix-at? text i "$(") (advance (+ i 2) :operator true)
            (< (inc i) (scan-shell-variable text i)) (advance (scan-shell-variable text i) :variable false)
            (put st :index (inc i)))
      (operator-end text i shell-separators) (advance (operator-end text i shell-separators) :operator true)
      (and (= b 60) (peg/match here-document text i) (not (in-arithmetic? text i)))
      (let [[end indented word] (peg/match here-document text i)]
        (array/push waiting [indented word])
        (take end :operator))
      (operator-end text i shell-redirects) (take (operator-end text i shell-redirects) :operator)
      (in-set? "({)}" b) (advance (inc i) :punctuation (or (in-set? "({" b) command-position))
      (number-start? text i) (advance (scan-run text i "_.+-") :number false)
      (< i (scan-run text i "_-./+@~:=,%"))
      (let [end (scan-run text i "_-./+@~:=,%")
            word (string/slice text i end)
            eq-pos (string/find "=" word)]
        (cond (and (= b 45) (not command-position)) (take end :flag)
              (and command-position eq-pos (pos? eq-pos) (not (digit? (in word 0)))
                   (= eq-pos (scan-run word 0 "_")))
              (do (emit i (+ i eq-pos) :variable)
                (emit (+ i eq-pos) (+ i eq-pos 1) :operator)
                (put st :index end))
              command-position
              (advance end (if (or (keyword-set word) (shell-keyword-set word)) :keyword :command)
                       (truthy? (command-prefix-set word)))
              (take end :plain)))
      (take (inc i) (char-kind b))))
  tokens)

(def- char-literal
  "A ' around one character or an escape."
  (peg/compile ~(* "'" (+ (* "\\" (+ (* "u{" (thru "}")) (* "x" 2) 1)) (* (range "\xC0\xFF") (some (range "\x80\xBF"))) (if-not "'" 1)) "'" ($))))

(def- single-quoted (peg/compile ~(* "'" (any (+ (* "\\" 1) (if-not "'" 1))) "'" ($))))

(def- string-prefix
  "The letters a language puts right before a string's quote, f'x' or N'x'."
  (peg/compile ~(* (+ (* (set "rbfRBF") (set "rbfRBF")) (set "rbfuntexlRBFUNTEXL")) -1)))

(defn- single-quote-end
  "The end of the string or the character the ' at POS opens; nil at an
  apostrophe, a lifetime or a quoted form."
  [line pos profile]
  (if (profile :char-quotes)
    (get (peg/match char-literal line pos) 0)
    (do
      (var from pos)
      (while (and (pos? from) (alnum? (in line (dec from)))) (-- from))
      (when (or (= from pos) (peg/match string-prefix (string/slice line from pos)))
        (get (peg/match single-quoted line pos) 0)))))

(def- bare-url
  "A CSS url(...) with no quotes: where it opens and where its address ends."
  (peg/compile ~(* "url(" ($) (any (set " \t")) (not (set `"'`)) (any (if-not ")" 1)) ($))))

(defn- comment-at
  "The mark of PROFILE's comments that opens one at POS of LINE, or nil: a #
  only at a word's start, a ; not as a character (`\\;')."
  [line pos profile]
  (def before (when (pos? pos) (in line (dec pos))))
  (find |(and (prefix-at? line pos $)
              (case $
                "#" (and (or (nil? before) (whitespace? before))
                         (not (and (profile :attributes) (prefix-at? line pos (profile :attributes)))))
                ";" (not= before 92)
                true))
        (or (profile :comments) ["//" "/*"])))

(def- element-tag
  "The start of an element's tag: a `<b', `<b x', `</b' or a bare `<>'; never
  a comparison (`a <b && c') or a type parameter (`<T,>', `<T extends X>')."
  (peg/compile ~(* "<" (+ (* "/" (constant :close)) (constant :tag))
                   (+ (> 0 ">")
                      (* :a (any (+ :w (set "-_.:"))) :s* (+ -1 (set ">/{") (* (not "extends") :a)))))))

(def- element-text
  "Where an element's text ends: at the next tag, brace or bare >."
  (peg/compile ~(* (any (if-not (set "<{>") 1)) ($))))

(defn- note-element-byte
  "Bring INSIDE, what stands open around the code of a JSX block, past the
  byte at I of LINE: :tag or :close until a tag's >, :text between an
  element's tags, :braces in the code a { opens there."
  [inside line i]
  (def top (last inside))
  (def before (when (pos? i) (in line (dec i))))
  (case (in line i)
    123 (unless (empty? inside) (array/push inside :braces))
    125 (when (= top :braces) (array/pop inside))
    # In code a tag never stands right after a name: that is `Array<b>'.
    60 (when (or (= top :text) (nil? before) (in-set? " \t([{}=,;?:&|>!" before))
         (when-let [[kind] (peg/match element-tag line i)] (array/push inside kind)))
    62 (when (index-of top [:tag :close])
         (array/pop inside)
         (cond (= top :tag) (unless (= before 47) (array/push inside :text))
               (= :text (last inside)) (array/pop inside)))))

(defn- closer-end
  "Past the first CLOSER in LINE from FROM on, or nil; ESCAPES, a \\ passes
  over the byte after it."
  [line from closer escapes]
  (get (peg/match ~(* (any (+ ,(if escapes ~(* "\\" 1) ~(not 0)) (if-not ,closer 1))) ,closer ($)) line from) 0))

(defn tokenize-line
  "Classified tokens over one code LINE under LANGUAGE; none when no profile
  knows LANGUAGE.  OPEN, one table for all the lines of a block in their
  order, carries what a line leaves open to the next: a comment, a string
  in three quotes or backticks, an element, a shell command its \\ goes on
  with, a here-document."
  [line language &opt open]
  (default open @{})
  (def known (profile-for language))
  (def profile (if known (known 1) {}))
  (def [tokens st emit take] (collector))
  (def len (length line))
  (def word-bytes (string "_$@" (profile :word-bytes)))
  (def known-word (if (profile :any-case) string/ascii-lower identity))
  (defn take-until [from closer kind &opt escapes]
    # Up to CLOSER, on a line to come when none stands from FROM on.
    (def end (closer-end line from closer escapes))
    (put open :until (unless end [closer kind escapes]))
    (take (or end len) kind))
  (when (profile :shell) (break (tokenize-shell line open)))
  (when (open :until) (take-until 0 ;(open :until)))
  (def inside (or (open :inside) @[]))
  (put open :inside inside)
  (while (and known (< (st :index) len))
    (def i (st :index))
    (def b (in line i))
    (def mark (comment-at line i profile))
    (var text-end (when (= :text (last inside)) (first (peg/match element-text line i))))
    # The outermost element's text holds no bare >: `<T>(x: T) => x' opened none.
    (when (and text-end (= 62 (get line text-end)) (= 1 (length inside)))
      (array/pop inside)
      (set text-end nil))
    (cond
      (and text-end (> text-end i)) (take text-end :plain)
      (= mark "/*") (take-until (+ i 2) "*/" :comment)
      mark (take len :comment)
      (prefix-at? line i `"""`) (take-until (+ i 3) `"""` :string)
      (and (profile :triple-quotes) (prefix-at? line i "'''")) (take-until (+ i 3) "'''" :string)
      (= b 39) (if-let [end (single-quote-end line i profile)] (take end :string) (take (inc i) :plain))
      (and (= b 96) (profile :backtick))
      (case (profile :backtick)
        :plain (take (inc i) :plain)
        (take-until (inc i) "`" :string (= :template (profile :backtick))))
      (and (profile :bare-urls) (peg/match bare-url line i))
      (let [[opens end] (peg/match bare-url line i)]
        (take (dec opens) :function)
        (take opens :punctuation)
        (take end :string))
      (or (= b 34) (= b 96)) (take (scan-quoted-string line i b) :string)
      (number-start? line i) (take (scan-run line i "_.+-") :number)
      (< i (scan-run line i "_$@"))
      (let [end (scan-run line i word-bytes)
            id (string/slice line i end)
            word (known-word id)]
        (var j end)
        (while (and (< j len) (whitespace? (in line j))) (++ j))
        (take end
              (cond (constant-set word) :constant
                    (profile :data) :plain
                    (or (keyword-set word) (get-in profile [:keywords word])) :keyword
                    (or (builtin-type-set id) (<= 65 (in id 0) 90)) :type
                    (or (builtin-set id) (= (in id 0) (profile :builtin-prefix))) :builtin
                    (and (< j len) (= (in line j) 40)) :function
                    :plain)))
      (do
        (when (profile :elements) (note-element-byte inside line i))
        (take (inc i) (if (and text-end (= b 62)) :plain (char-kind b))))))
  tokens)
