# yaml.janet -- a YAML config file, and an environment file, as the decoded
# shape JSON takes.
#
# SPDX-License-Identifier: MIT
#
# Several agent homes write their settings with a block-style YAML dumper --
# PyYAML's is the one this reader was written against: `key: value' lines,
# nested blocks two columns in, sequences as `- item' lines that sit at
# their key's own column, `{}' and `[]' for what is empty, quotes only where
# a scalar needs them.  This reads that dialect and the few flow forms a
# hand edit adds -- `[a, b]', `{k: v}' -- into tables with string keys,
# arrays, strings, numbers, true, false and :null, so the classifier
# (shape.janet) reads every format the same way.  Anchors, tags, aliases and
# directives are refused by name, whole; any other damage costs only the
# top-level section it sits in.

(import ../util)
(import ./text)

# --- lines ------------------------------------------------------------------

(defn strip-comment
  "LINE without a trailing `# comment': a # at the start or after a blank,
  outside quotes."
  [line]
  (def n (length line))
  (var i 0)
  (while (< i n)
    (def c (line i))
    (cond
      (= c (chr "'")) (let [j (string/find "'" line (inc i))] (set i (if j (inc j) n)))
      (= c (chr "\""))
      (do (++ i)
        (while (and (< i n) (not= (line i) (chr "\"")))
          (if (= (line i) (chr "\\")) (+= i 2) (++ i)))
        (set i (min n (inc i))))
      (= c (chr "#")) (if (and (> i 0) (not (index-of (line (dec i)) [32 9]))) (++ i) (break))
      (++ i)))
  (string/slice line 0 (min i n)))

(defn- indent-of [s]
  (var i 0)
  (while (and (< i (length s)) (= (s i) 32)) (++ i))
  i)

(defn- sequence-line? [t] (or (= t "-") (string/has-prefix? "- " t)))
(defn- quoted? [t] (and (> (length t) 0) (index-of (t 0) [(chr "'") (chr "\"")])))
(defn- flow? [t] (and (> (length t) 0) (index-of (t 0) [(chr "[") (chr "{")])))
(def- block-peg (peg/compile ~(* (set "|>") (any (+ (set "-+") :d)) -1)))
(defn- block-scalar? [t] (not (nil? (peg/match block-peg t))))

# --- the parser -------------------------------------------------------------

(defn- ypeek [p] (get (p :lines) (p :pos)))
(defn- ynext [p] (def l (ypeek p)) (put p :pos (inc (p :pos))) l)

(defn- quote-end
  "Where the quoted scalar opening TEXT closes (the index after it), or nil."
  [t]
  (def q (t 0))
  (var i 1)
  (var found nil)
  (def n (length t))
  (while (and (< i n) (nil? found))
    (def c (t i))
    (cond
      (and (= q (chr "'")) (= c q)) (if (= (get t (inc i)) q) (+= i 2) (set found (inc i)))
      (and (= q (chr "\"")) (= c (chr "\\"))) (+= i 2)
      (= c q) (set found (inc i))
      (++ i)))
  found)

(var- parse-scalar nil)
(defn- simple-quote-end
  "Where a quote opening T at 0 closes as upstream's split regex reads it:
  a single quote at its next single quote, a double one past escapes; the
  end when it never closes."
  [t]
  (def n (length t))
  (if (= (t 0) (chr "'"))
    (let [j (string/find "'" t 1)] (if j (inc j) n))
    (do
      (var i 1)
      (var found nil)
      (while (and (< i n) (nil? found))
        (cond (= (t i) (chr "\\")) (+= i 2)
              (= (t i) (chr "\"")) (set found (inc i))
              (++ i)))
      (or found n))))

(defn split-key
  "[KEY REST] when TEXT is a `key: rest' or `key:' line, else nil. The colon
  that splits is the first one followed by a blank or the end, outside a
  leading quote, so a URL's `://' never splits. A quoted key is decoded."
  [t]
  (def n (length t))
  (var at 0)
  (if (quoted? t)
    (set at (min n (simple-quote-end t)))
    (do (var i 0)
      (while (and (< i n) (index-of (t i) [32 9])) (++ i))
      (when (and (< i n) (= (t i) (chr ":"))) (set at (inc i)))))
  (while (and (< at n)
              (or (not= (t at) (chr ":"))
                  (and (< (inc at) n) (not (index-of (t (inc at)) [32 9])))))
    (++ at))
  (when (< at n)
    (def k (string/trim (string/slice t 0 at) " \t"))
    [(if (quoted? k) (parse-scalar k) k) (string/slice t (inc at))]))

(var- parse-mapping nil)
(var- parse-sequence nil)


(defn- parse-node [p indent]
  (def line (ypeek p))
  (cond (nil? line) :null
        (sequence-line? (line :text)) (parse-sequence p indent)
        ((parse-mapping p indent) 0)))

(defn- fold-scalar
  "TEXT, a scalar begun on a `key:' or `- ' line at INDENT, with every deeper
  line that follows folded into it, one space per break; an open quote
  folds on until the line that closes it."
  [p indent t]
  (defn open? [t] (and (quoted? t) (nil? (quote-end t))))
  (if (or (flow? t) (and (quoted? t) (not (open? t))))
    t
    (let [open (open? t)]
      (var joined t)
      (forever
        (def nxt (ypeek p))
        (unless (and nxt (if open (open? joined) (> (nxt :indent) indent))) (break))
        (set joined (string joined " " (nxt :text)))
        (ynext p))
      joined)))

(defn- parse-block-scalar
  "The literal (|) or folded (>) block after LINE: the raw lines deeper than
  INDENT, their common indent stripped, joined by newlines or folded to
  blanks; `-' drops the final newline, `+' keeps the trailing ones."
  [p line indent header]
  (def folded (= (header 0) (chr ">")))
  (def chomp (cond (string/find "-" header) :strip (string/find "+" header) :keep :clip))
  (def raw (p :raw))
  (def lines @[])
  (var block-indent nil)
  (var number (inc (line :number)))
  (while (<= number (length raw))
    (def t (raw (dec number)))
    (def blank (empty? (string/trim t " \t")))
    (def this-indent (indent-of t))
    (unless (or blank (> this-indent indent)) (break))
    (unless (or blank block-indent) (set block-indent this-indent))
    (array/push lines (if blank "" (string/slice t (min block-indent (length t)))))
    (++ number))
  (while (and (ypeek p) (<= ((ypeek p) :number) (+ (line :number) (length lines)))) (ynext p))
  (def trimmed (array ;lines))
  (while (and (not (empty? trimmed)) (empty? (last trimmed))) (array/pop trimmed))
  (def body
    (if folded
      (let [out @""]
        (eachp [i piece] trimmed
          (cond (= piece "") (buffer/push out "\n")
                (zero? i) (buffer/push out piece)
                (buffer/push out " " piece)))
        (string out))
      (string/join trimmed "\n")))
  (case chomp
    :strip body
    :clip (string body "\n")
    :keep (string body "\n" (string/repeat "\n" (- (length lines) (length trimmed))))))

(defn- parse-value
  "The value after `key:' on LINE: REST when it says one, else the block that
  follows deeper -- or a sequence at the same column, PyYAML's habit."
  [p line indent rest]
  (def rest (string/trim rest " \t"))
  (cond
    (empty? rest)
    (let [nxt (ypeek p)]
      (cond (nil? nxt) :null
            (> (nxt :indent) indent) (parse-node p (nxt :indent))
            (and (= (nxt :indent) indent) (sequence-line? (nxt :text))) (parse-sequence p indent)
            :null))
    (block-scalar? rest) (parse-block-scalar p line indent rest)
    (parse-scalar (fold-scalar p indent rest))))

(set parse-mapping
     (fn [p indent &opt document]
       (def tbl @{})
       (def refusals @[])
       (forever
         (def line (ypeek p))
         (def start (p :pos))
         (unless (and line (= (line :indent) indent) (not (sequence-line? (line :text)))) (break))
         (try
           (do
             (def kv (split-key (line :text)))
             (unless kv
               (text/fail "config.yaml line " (line :number) ": not a `key: value' line: " (line :text)))
             (def k (kv 0))
             (when (and (string? k) (> (length k) 0) (index-of (k 0) (string/bytes "&*!")))
               (text/fail-document "config.yaml line " (line :number) ": anchors and tags are not read"))
             (ynext p)
             (put tbl (string k) (parse-value p line indent (kv 1))))
           ([e f]
             # The document's own keys: one that does not read costs itself
             # alone; a whole-document refusal stands.
             (when (or (not document) (text/document-error? e)) (propagate e f))
             (put p :pos (inc start))
             (while (and (ypeek p) (> ((ypeek p) :indent) indent)) (ynext p))
             (def kv (try (split-key (line :text)) ([_] nil)))
             (array/push refusals [(if kv (string (kv 0)) (line :text)) (text/error-text e)]))))
       (when-let [left (and document (ypeek p))]
         (array/push refusals [(left :text) (string "config.yaml line " (left :number) ": unexpected `" (left :text) "'")])
         (while (ypeek p) (ynext p)))
       [tbl refusals]))

(set parse-sequence
     (fn [p indent]
       (def items @[])
       (forever
         (def line (ypeek p))
         (unless (and line (= (line :indent) indent) (sequence-line? (line :text))) (break))
         (def rest (string/trim (string/slice (line :text) 1) " \t"))
         (cond
           (empty? rest)
           (do (ynext p)
             (def nxt (ypeek p))
             (array/push items (if (and nxt (> (nxt :indent) indent)) (parse-node p (nxt :indent)) :null)))
           # `- key: value': a mapping whose first line is this item, its body
           # two columns in -- the line is rewritten in place.
           (and (not (quoted? rest)) (not (flow? rest)) (split-key rest))
           (do (put line :indent (+ indent 2))
             (put line :text rest)
             (array/push items ((parse-mapping p (+ indent 2)) 0)))
           (block-scalar? rest)
           (do (ynext p) (array/push items (parse-block-scalar p line indent rest)))
           (do (ynext p) (array/push items (parse-scalar (fold-scalar p indent rest))))))
       items))

# --- scalars ----------------------------------------------------------------

(defn- quoted-scalar [t]
  (def q (t 0))
  (def close (or (last (string/find-all (string/from-bytes q) t)) 1))
  (def inner (string/slice t 1 (max 1 close)))
  (if (= q (chr "'"))
    (string/replace-all "''" "'" inner)
    (let [out @""]
      (var i 0)
      (def n (length inner))
      (while (< i n)
        (def c (inner i))
        (if (and (= c (chr "\\")) (< (inc i) n))
          (let [e (inner (inc i))
                code (and (= e (chr "u")) (<= (+ i 6) n) (text/hex-value (string/slice inner (+ i 2) (+ i 6))))]
            (cond
              code (do (buffer/push out (util/utf8-encode code)) (+= i 6))
              (do (buffer/push out (case e (chr "n") "\n" (chr "t") "\t" (chr "r") "\r" (string/from-bytes e)))
                (+= i 2))))
          (do (buffer/push-byte out c) (++ i))))
      (string out))))

(defn- split-flow
  "INNER split on the commas outside quotes, each piece trimmed, empties dropped."
  [inner]
  (def pieces @[])
  (def cur @"")
  (var i 0)
  (def n (length inner))
  (while (< i n)
    (def c (inner i))
    (cond
      (= c (chr ",")) (do (array/push pieces (string cur)) (buffer/clear cur) (++ i))
      (index-of c [(chr "'") (chr "\"")])
      (let [j (string/find (string/from-bytes c) inner (inc i))
            end (if j (inc j) n)]
        (buffer/push cur (string/slice inner i end))
        (set i end))
      (do (buffer/push-byte cur c) (++ i))))
  (array/push pieces (string cur))
  (filter |(not (empty? $)) (map |(string/trim $ " \t") pieces)))

(def- number-peg (peg/compile ~(* (? "-") (some :d) (? (* "." (some :d))) -1)))

(set parse-scalar
     (fn [t]
       (def t (string/trim t " \t"))
       (cond
         (empty? t) :null
         (index-of t ["null" "~" "Null" "NULL"]) :null
         (index-of t ["true" "True" "TRUE"]) true
         (index-of t ["false" "False" "FALSE"]) false
         (quoted? t) (quoted-scalar t)
         (flow? t)
         (let [sequence (= (t 0) (chr "["))
               close (last (string/find-all (if sequence "]" "}") t))
               pieces (split-flow (string/trim (string/slice t 1 (or close (length t))) " \t"))]
           (if sequence
             (map parse-scalar pieces)
             (let [tbl @{}]
               (each piece pieces
                 (def kv (split-key piece))
                 (unless kv (text/fail "config.yaml: `" piece "' is not a `key: value' member"))
                 (put tbl (string (kv 0)) (parse-scalar (kv 1))))
               tbl)))
         (index-of (t 0) (string/bytes "&*!"))
         (text/fail-document "config.yaml: anchors, aliases and tags are not read (`" t "')")
         # A YAML core-schema number: never a dotted version, never a plus-signed count.
         (peg/match number-peg t) (scan-number t)
         t)))

(defn read-yaml
  "TEXT, a YAML document in the block style PyYAML writes, as
  [VALUE REFUSALS]: REFUSALS names the top-level sections that did not read,
  as [KEY WHY] pairs. An empty document is an empty table."
  [s]
  (def raw (map |(string/trimr $ "\r") (string/split "\n" (string s))))
  (def lines @[])
  (eachp [i line] raw
    (def content (string/trimr (strip-comment line) " \t"))
    (def trimmed (string/trim content " \t"))
    (unless (index-of trimmed ["" "---" "..."])
      (when (string/has-prefix? "%" trimmed)
        (text/fail-document "config.yaml line " (inc i) ": directives are not read"))
      (def indent (indent-of content))
      (array/push lines @{:indent indent :text (string/slice content indent) :number (inc i)})))
  (def p @{:lines lines :raw raw :pos 0})
  (cond
    (nil? (ypeek p)) [@{} @[]]
    (sequence-line? ((ypeek p) :text))
    (let [v (parse-sequence p ((ypeek p) :indent))
          left (ypeek p)]
      (when left (text/fail "config.yaml line " (left :number) ": unexpected `" (left :text) "'"))
      [v @[]])
    (parse-mapping p ((ypeek p) :indent) true)))

# --- .env -------------------------------------------------------------------

(defn read-env-file
  "TEXT, a .env file, as [[NAME VALUE] ...]: `NAME=value' lines, an optional
  `export ', quotes stripped, blank and # lines skipped; a later line for a
  name wins, in its place."
  [s]
  (var entries @[])
  (each raw (string/split "\n" (string s))
    (def line0 (string/trim raw " \t\r"))
    (def line (if (string/has-prefix? "export " line0) (string/trim (string/slice line0 7) " \t") line0))
    (def eq (string/find "=" line))
    (when (and eq (> eq 0) (not (string/has-prefix? "#" line)))
      (def name (string/trim (string/slice line 0 eq) " \t"))
      (var value (string/trim (string/slice line (inc eq)) " \t"))
      (when (and (> (length value) 1) (quoted? value) (= (value 0) (last value)))
        (set value (string/slice value 1 -2)))
      (unless (empty? name)
        (set entries (array/push (filter |(not= name ($ 0)) entries) [name value])))))
  entries)
