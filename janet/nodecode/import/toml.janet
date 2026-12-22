# toml.janet -- a TOML config file as the decoded shape JSON takes.
#
# SPDX-License-Identifier: MIT
#
# Codex writes ~/.codex/config.toml, and several younger harnesses follow
# it.  This reads TOML v1.0 into the shape json.janet produces -- tables with
# string keys, arrays, strings, numbers, true and false -- so one shape
# classifier (shape.janet) walks a .toml tree exactly as it walks a .json
# or .yaml one.
#
# What it takes: comments, bare and quoted keys, dotted keys, tables,
# arrays of tables, basic and literal strings (multi-line included),
# integers in every base, floats, booleans, arrays and inline tables.
# Offset date-times and their kin come through as the strings they are
# written as.  A document that does not parse is refused naming its line:
# TOML's grammar gives a reader no way to resynchronize inside a table it
# has lost its place in.

(import ../util)
(import ./text)

# --- the cursor -------------------------------------------------------------

(defn- make-cursor [s] @{:text s :pos 0})
(defn- end? [in] (>= (in :pos) (length (in :text))))
(defn- peek [in &opt ahead]
  (def at (+ (in :pos) (or ahead 0)))
  (when (< at (length (in :text))) (get (in :text) at)))
(defn- take [in]
  (def c (peek in))
  (when c (put in :pos (inc (in :pos))))
  c)
(defn- looking-at? [in s]
  (def end (+ (in :pos) (length s)))
  (and (<= end (length (in :text))) (= s (string/slice (in :text) (in :pos) end))))

(defn- show-char [c] (if c (string/format "%j" (string/from-bytes c)) "end of input"))

(defn- toml-fail [in & parts]
  (def upto (string/slice (in :text) 0 (min (in :pos) (length (in :text)))))
  (text/fail "line " (inc (length (string/find-all "\n" upto))) ": " ;parts))

(defn- scan
  "What PEG matches at IN's cursor, taken; nil when it does not match there."
  [in patt]
  (def start (in :pos))
  (when-let [m (peg/match ~(* ,patt ($)) (in :text) start)]
    (def end (last m))
    (put in :pos end)
    (string/slice (in :text) start end)))

(def- word-char ~(+ (range "az" "AZ" "09") "_" (range "\x80\xff")))

(defn- skip-blanks [in] (scan in ~(any (set " \t"))))

(defn- skip-space
  "Blanks and comments; NEWLINES also crosses line ends."
  [in &opt newlines]
  (if newlines
    (while (let [r (scan in ~(+ (some (set " \t\r\n")) (* "#" (any (if-not "\n" 1)))))] (and r (not (empty? r)))))
    (scan in ~(* (any (set " \t")) (? (* "#" (any (if-not "\n" 1))))))))

(defn- end-of-line
  "Blanks, a comment, then the line end -- anything else is a refusal."
  [in]
  (forever (skip-space in) (unless (scan in "\r") (break)))
  (unless (or (end? in) (scan in "\n"))
    (toml-fail in (show-char (peek in)) " where the line should end")))

# --- strings ----------------------------------------------------------------

(defn- read-escape [in]
  (def c (take in))
  (case c
    (chr "b") "\b" (chr "t") "\t" (chr "n") "\n" (chr "f") "\f" (chr "r") "\r"
    (chr "\"") "\"" (chr "\\") "\\"
    (chr "u") (do
                (def end (+ (in :pos) 4))
                (unless (<= end (length (in :text))) (toml-fail in "a truncated \\u escape"))
                (def code (text/hex-value (string/slice (in :text) (in :pos) end)))
                (unless code (toml-fail in "a \\u escape that is not hex"))
                (put in :pos end)
                (util/utf8-encode code))
    (chr "U") (do
                (def end (+ (in :pos) 8))
                (unless (<= end (length (in :text))) (toml-fail in "a truncated \\U escape"))
                (def code (text/hex-value (string/slice (in :text) (in :pos) end)))
                (unless code (toml-fail in "a \\U escape that is not hex"))
                (put in :pos end)
                (util/utf8-encode code))
    (toml-fail in "\\" (if c (string/from-bytes c) "") " is not an escape")))

(defn- read-string [in]
  (def delimiter (or (scan in ~(+ "\"\"\"" "'''" (set "\"'"))) (toml-fail in "not a string")))
  (def literal (= (delimiter 0) (chr "'")))
  (def multi (> (length delimiter) 1))
  # A newline straight after a multi-line opener is dropped, as TOML says.
  (when multi (scan in ~(* (? "\r") (? "\n"))))
  (def out @"")
  (forever
    (when (looking-at? in delimiter)
      (put in :pos (+ (in :pos) (length delimiter)))
      # Up to two more quote characters belong to the value.
      (when multi
        (repeat 2 (when (= (peek in) (delimiter 0)) (buffer/push-byte out (take in)))))
      (break))
    (def c (take in))
    (cond
      (nil? c) (if multi (toml-fail in "a multi-line string with no closing delimiter")
                 (toml-fail in "a " (if literal "literal " "") "string with no closing quote"))
      (and (= c 10) (not multi)) (toml-fail in "a newline inside a one-line " (if literal "literal " "") "string")
      (or literal (not= c (chr "\\"))) (buffer/push-byte out c)
      # A backslash at a line end swallows the newline and the indentation after it.
      (and multi (let [r (scan in ~(some (set "\n\r \t")))] (and r (not (empty? r))))) nil
      (buffer/push out (read-escape in))))
  (string out))

# --- keys -------------------------------------------------------------------

(defn- read-key-part [in]
  (if (index-of (peek in) [(chr "\"") (chr "'")])
    (read-string in)
    (let [r (scan in ~(some (+ ,word-char "-")))]
      (if (and r (not (empty? r))) r (toml-fail in (show-char (peek in)) " is not a key")))))

(defn- read-key-path [in]
  (def parts @[(read-key-part in)])
  (while (scan in ~(* (any (set " \t")) "." (any (set " \t"))))
    (array/push parts (read-key-part in)))
  (skip-blanks in)
  parts)

# --- scalars ----------------------------------------------------------------

(defn- digits-in-base [s base]
  (var n 0)
  (each c s
    (def d (cond (text/digit? c) (- c 48)
                 (and (>= c 97) (<= c 122)) (+ 10 (- c 97))
                 (and (>= c 65) (<= c 90)) (+ 10 (- c 65))
                 99))
    (when (>= d base) (set n nil) (break))
    (set n (+ (* n base) d)))
  (when (and n (not (empty? s))) n))

(def- integer-peg (peg/compile ~(* (? (set "+-")) (some :d) -1)))
(def- float-peg (peg/compile ~(* (? (set "+-")) (some :d) (? (* "." (some :d))) (? (* (set "eE") (? (set "+-")) (some :d))) -1)))

(defn number-of
  "TOKEN as a number, or nil when it is not one: underscores are separators,
  0x, 0o and 0b name a base."
  [token]
  (def s (string/replace-all "_" "" token))
  (defn radix [prefix base]
    (when (and (> (length s) 2) (= prefix (string/ascii-lower (string/slice s 0 2))))
      (digits-in-base (string/slice s 2) base)))
  (or (radix "0x" 16) (radix "0o" 8) (radix "0b" 2)
      (when (peg/match integer-peg s) (scan-number (string/triml s "+")))
      (when (peg/match float-peg s) (scan-number (string/triml s "+")))))

# --- values -----------------------------------------------------------------

(var- put-at nil)

(defn- read-value [in]
  (def c (peek in))
  (cond
    (index-of c [(chr "\"") (chr "'")]) (read-string in)
    (= c (chr "["))
    (do (take in)
      (def items @[])
      (forever
        (skip-space in true)
        (cond
          (end? in) (toml-fail in "an array with no closing bracket")
          (= (peek in) (chr "]")) (do (take in) (break))
          (do (array/push items (read-value in))
            (skip-space in true)
            (unless (or (scan in ",") (= (peek in) (chr "]")))
              (toml-fail in (show-char (peek in)) " between array members")))))
      items)
    (= c (chr "{"))
    (do (take in)
      (def tbl @{})
      (skip-space in true)
      (unless (scan in "}")
        (forever
          (skip-space in true)
          (def path (read-key-path in))
          (unless (= (take in) (chr "=")) (toml-fail in "an inline-table member with no ="))
          (skip-blanks in)
          (put-at tbl path (read-value in) in)
          (skip-space in true)
          (cond
            (= (peek in) (chr ",")) (take in)
            (= (peek in) (chr "}")) (do (take in) (break))
            (toml-fail in (show-char (peek in)) " between inline-table members"))))
      tbl)
    # The run of characters a number, a boolean or a date-time is written with.
    (let [token (scan in ~(any (+ ,word-char (set "+.:-"))))]
      (when (empty? token) (toml-fail in (show-char (peek in)) " where a value should be"))
      (cond
        (= token "true") true
        (= token "false") false
        (or (number-of token)
            # A date-time may carry one space between its date and time.
            (and (>= (length token) 10) (text/digit? (token 0)) (text/digit? (peek in 1))
                 (when-let [t (scan in ~(* " " (any (+ ,word-char (set "+.:-")))))]
                   (string token t)))
            token)))))

# --- the tree ---------------------------------------------------------------

(defn- descend
  "The table PATH names under TBL, made on the way; ARRAY appends a fresh
  member to the array of tables the last part names."
  [tbl path in &opt array]
  (var at tbl)
  (eachp [i part] path
    (def rest? (< i (dec (length path))))
    (def nxt (get at part))
    (cond
      (and array (not rest?))
      (let [fresh @{}]
        (cond (nil? nxt) (put at part @[fresh])
              (array? nxt) (array/push nxt fresh)
              (toml-fail in part " is already a value, not an array of tables"))
        (set at fresh))
      (table? nxt) (set at nxt)
      # A path through an array of tables walks its last member.
      (and rest? (array? nxt) (not (empty? nxt)) (table? (last nxt))) (set at (last nxt))
      (nil? nxt) (let [fresh @{}] (put at part fresh) (set at fresh))
      (toml-fail in part " is already a value, not a table")))
  at)

(set put-at
     (fn [tbl path value in]
       (def at (if (> (length path) 1) (descend tbl (slice path 0 -2) in) tbl))
       (def k (last path))
       (when (not (nil? (get at k))) (toml-fail in k " is set twice"))
       (put at k value)))

(defn read-toml
  "TEXT, a TOML document, as a table with string keys -- the shape the
  classifier walks. Refuses naming the line it lost."
  [s]
  (def in (make-cursor (string s)))
  (def root @{})
  (var current root)
  (forever
    (skip-space in true)
    (when (end? in) (break))
    (if (= (peek in) (chr "["))
      (let [array (= "[[" (scan in ~(* "[" (? "["))))]
        (skip-blanks in)
        (def path (read-key-path in))
        (unless (if array (scan in "]]") (= (take in) (chr "]")))
          (toml-fail in (if array "an array-of-tables header with no ]]" "a table header with no ]")))
        (set current (descend root path in array))
        (end-of-line in))
      (let [path (read-key-path in)]
        (unless (scan in ~(* "=" (any (set " \t")))) (toml-fail in "a key with no ="))
        (put-at current path (read-value in) in)
        (end-of-line in))))
  root)
