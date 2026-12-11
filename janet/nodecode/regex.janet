# regex.janet -- a small backtracking regular-expression engine.
#
# SPDX-License-Identifier: MIT
#
# Upstream's text rules (src/lib/textrules.lisp) and the cells that ride
# them take Perl-style patterns from cl-ppcre, the operator's own included
# (`guard.deny`).  Janet has PEGs, not regexes, so this is the subset those
# patterns use, with cl-ppcre's default modes (`.` stops at a newline; `^`
# and `$` are the text's ends, `$` also before a final newline):
#   literals and escapes (\n \t \r \f \v \\ \. and any escaped punctuation),
#   . [...] [^...] with ranges, \s \S \w \W \d \D (also inside a class),
#   \b \B ^ $, groups ( ) (?: ), lookaround (?= ) (?! ) (?<= ) (?<! ),
#   alternation |, quantifiers * + ? {n} {n,} {n,m} and their lazy forms.
# Case-insensitive mode folds ASCII letters.  A pattern it cannot read
# raises, as a bad pattern does upstream.

(defn- word-byte? [c]
  (or (and (>= c 48) (<= c 57)) (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122)) (= c 95)))
(defn- digit-byte? [c] (and (>= c 48) (<= c 57)))
(defn- space-byte? [c] (or (= c 32) (and (>= c 9) (<= c 13))))
(defn- lower [c] (if (and (>= c 65) (<= c 90)) (+ c 32) c))

(def- escapes {(chr "n") 10 (chr "t") 9 (chr "r") 13 (chr "f") 12 (chr "v") 11 (chr "e") 27 (chr "a") 7})

# ------------------------------------------------------------------ parse
# AST nodes: [:char c] [:any] [:class negated items] [:seq nodes] [:alt nodes]
# [:group n node] [:look ahead? negate? node] [:repeat node min max lazy]
# [:bol] [:eol] [:wordb negate?].  Class items: [lo hi] ranges or [:pred f].

(defn- parse [pat]
  (def n (length pat))
  (var i 0)
  (var groups 0)
  (defn peek [] (when (< i n) (pat i)))
  (defn fail [msg] (error (string "bad pattern at " i ": " msg)))
  (defn class-escape [c]
    (case c
      (chr "s") [:pred space-byte? false]
      (chr "S") [:pred space-byte? true]
      (chr "w") [:pred word-byte? false]
      (chr "W") [:pred word-byte? true]
      (chr "d") [:pred digit-byte? false]
      (chr "D") [:pred digit-byte? true]
      nil))
  (defn parse-class []
    # at the byte after [
    (def negated (= (peek) (chr "^")))
    (when negated (++ i))
    (def items @[])
    (var first true)
    (while (or first (not= (peek) (chr "]")))
      (when (>= i n) (fail "unclosed ["))
      (set first false)
      (var c (pat i))
      (++ i)
      (var lo nil)
      (if (= c (chr "\\"))
        (do (when (>= i n) (fail "trailing \\"))
          (def e (pat i)) (++ i)
          (if-let [p (class-escape e)] (array/push items p)
            (set lo (or (escapes e) e))))
        (set lo c))
      (when lo
        (if (and (= (peek) (chr "-")) (< (inc i) n) (not= (pat (inc i)) (chr "]")))
          (do (++ i)
            (var hi (pat i)) (++ i)
            (when (= hi (chr "\\")) (set hi (let [e (pat i)] (++ i) (or (escapes e) e))))
            (when (< hi lo) (fail "range out of order"))
            (array/push items [lo hi]))
          (array/push items [lo lo]))))
    (++ i)
    [:class negated items])
  (var parse-alt nil)
  (defn parse-atom []
    (def c (pat i))
    (++ i)
    (case c
      (chr ".") [:any]
      (chr "^") [:bol]
      (chr "$") [:eol]
      (chr "[") (parse-class)
      (chr "(")
      (if (= (peek) (chr "?"))
        (do (++ i)
          (def k (pat i)) (++ i)
          (def node
            (case k
              (chr ":") (parse-alt)
              (chr "=") [:look true false (parse-alt)]
              (chr "!") [:look true true (parse-alt)]
              (chr "<") (let [k2 (pat i)] (++ i)
                          (case k2
                            (chr "=") [:look false false (parse-alt)]
                            (chr "!") [:look false true (parse-alt)]
                            (fail "unknown (?< group")))
              (fail "unknown (? group")))
          (unless (= (peek) (chr ")")) (fail "unclosed ("))
          (++ i)
          node)
        (do (def g (++ groups))
          (def node (parse-alt))
          (unless (= (peek) (chr ")")) (fail "unclosed ("))
          (++ i)
          [:group g node]))
      (chr "\\")
      (do (when (>= i n) (fail "trailing \\"))
        (def e (pat i)) (++ i)
        (cond
          (= e (chr "b")) [:wordb false]
          (= e (chr "B")) [:wordb true]
          (class-escape e) [:class false [(class-escape e)]]
          [:char (or (escapes e) e)]))
      (chr ")") (fail "unmatched )")
      (chr "*") (fail "nothing to repeat")
      (chr "+") (fail "nothing to repeat")
      (chr "?") (fail "nothing to repeat")
      [:char c]))
  (defn parse-number []
    (def start i)
    (while (and (peek) (digit-byte? (peek))) (++ i))
    (when (> i start) (scan-number (string/slice pat start i))))
  (defn parse-quant [atom]
    (var node atom)
    (var going true)
    (while going
      (def c (peek))
      (def q
        (case c
          (chr "*") (do (++ i) [0 math/inf])
          (chr "+") (do (++ i) [1 math/inf])
          (chr "?") (do (++ i) [0 1])
          (chr "{")
          (let [save i]
            (++ i)
            (def lo (parse-number))
            (cond
              (nil? lo) (do (set i save) nil)
              (= (peek) (chr "}")) (do (++ i) [lo lo])
              (= (peek) (chr ","))
              (do (++ i)
                (def hi (parse-number))
                (if (= (peek) (chr "}")) (do (++ i) [lo (or hi math/inf)]) (do (set i save) nil)))
              (do (set i save) nil)))
          nil))
      (if (nil? q) (set going false)
        (let [lazy (= (peek) (chr "?"))]
          (when lazy (++ i))
          (set node [:repeat node (q 0) (q 1) lazy]))))
    node)
  (defn parse-seq []
    (def items @[])
    (while (and (< i n) (not= (peek) (chr "|")) (not= (peek) (chr ")")))
      (if (= (peek) (chr "{"))
        # a brace that starts no quantifier is a literal
        (do (++ i) (array/push items (parse-quant [:char (chr "{")])))
        (array/push items (parse-quant (parse-atom)))))
    [:seq items])
  (set parse-alt
       (fn []
         (def alts @[(parse-seq)])
         (while (= (peek) (chr "|")) (++ i) (array/push alts (parse-seq)))
         (if (= 1 (length alts)) (alts 0) [:alt alts])))
  (def ast (parse-alt))
  (when (< i n) (fail "unmatched )"))
  [ast groups])

# ---------------------------------------------------------------- compile
# A node compiles to (fn [s i caps k]) calling k with the end position,
# answering what k answers (nil to backtrack).

(defn- single-pred
  "A byte predicate for NODE when it matches exactly one byte, else nil."
  [node icase]
  (case (node 0)
    :char (let [c (node 1)]
            (if (and icase (word-byte? c)) (let [l (lower c)] |(= (lower $) l)) |(= $ c)))
    :any |(not= $ 10)
    :class (let [[_ negated items] node
                 one (fn [b]
                       (var hit false)
                       (each it items
                         (when (not hit)
                           (if (= :pred (it 0))
                             (when (not= ((it 1) b) (it 2)) (set hit true))
                             (when (or (and (>= b (it 0)) (<= b (it 1)))
                                       (and icase (let [l (lower b)]
                                                    (or (and (>= l (it 0)) (<= l (it 1)))
                                                        (and (>= (- l 32) (it 0)) (<= (- l 32) (it 1)))))))
                               (set hit true)))))
                       hit)]
             (if negated |(not (one $)) one))
    nil))

(defn- compile-node [node icase]
  (def pred (single-pred node icase))
  (if pred
    (fn [s i caps k] (when (and (< i (length s)) (pred (s i))) (k (inc i))))
    (case (node 0)
      :seq (let [ms (map |(compile-node $ icase) (node 1))]
             (defn run [j idx caps k s]
               (if (= idx (length ms)) (k j)
                 ((ms idx) s j caps (fn [e] (run e (inc idx) caps k s)))))
             (fn [s i caps k] (run i 0 caps k s)))
      :alt (let [ms (map |(compile-node $ icase) (node 1))]
             (fn [s i caps k]
               (var r nil)
               (each m ms (when (nil? r) (set r (m s i caps k))))
               r))
      :group (let [g (node 1) m (compile-node (node 2) icase)]
               (fn [s i caps k]
                 (m s i caps (fn [e]
                               (def old (caps g))
                               (put caps g [i e])
                               (or (k e) (do (put caps g old) nil))))))
      :look (let [[_ ahead negate sub] node m (compile-node sub icase)]
              (if ahead
                (fn [s i caps k]
                  (def hit (m s i caps (fn [_] true)))
                  (when (if negate (not hit) hit) (k i)))
                (fn [s i caps k]
                  (var hit false)
                  (var start i)
                  (while (and (not hit) (>= start 0))
                    (when (m s start caps (fn [e] (= e i))) (set hit true))
                    (-- start))
                  (when (if negate (not hit) hit) (k i)))))
      :bol (fn [s i caps k] (when (= i 0) (k i)))
      :eol (fn [s i caps k]
             (def n (length s))
             (when (or (= i n) (and (= i (dec n)) (= (s i) 10))) (k i)))
      :wordb (let [negate (node 1)]
               (fn [s i caps k]
                 (def before (and (> i 0) (word-byte? (s (dec i)))))
                 (def after (and (< i (length s)) (word-byte? (s i))))
                 (def at (not= before after))
                 (when (if negate (not at) at) (k i))))
      :repeat
      (let [[_ sub lo hi lazy] node
            p (single-pred sub icase)]
        (if p
          # One byte at a time: count the run, then back off without recursion.
          (fn [s i caps k]
            (def n (length s))
            (var j i)
            (while (and (< j n) (< (- j i) hi) (p (s j))) (++ j))
            (if lazy
              (do (var r nil) (var e (+ i lo))
                (while (and (nil? r) (<= e j)) (set r (k e)) (++ e))
                r)
              (do (var r nil) (var e j)
                (while (and (nil? r) (>= e (+ i lo))) (set r (k e)) (-- e))
                r)))
          (let [m (compile-node sub icase)]
            (defn rep [s i caps k count]
              (defn more []
                (when (< count hi)
                  (m s i caps (fn [e] (when (not= e i) (rep s e caps k (inc count)))))))
              (if (< count lo)
                (m s i caps (fn [e] (rep s e caps k (inc count))))
                (if lazy (or (k i) (more)) (or (more) (k i)))))
            (fn [s i caps k] (rep s i caps k 0)))))
      (error (string "regex: unknown node " (node 0))))))

(defn compile
  "PATTERN compiled: a regex value, case-insensitive with ICASE. Raises on a
  pattern it cannot read."
  [pattern &named icase]
  (def [ast groups] (parse (string pattern)))
  @{:source pattern :matcher (compile-node ast icase) :groups groups})

(defn find
  "The first match of RE in TEXT at or after START: [start end captures], or nil.
  CAPTURES maps a group number to its [start end]."
  [re text &opt start]
  (def s (string text))
  (def m (re :matcher))
  (var at (or start 0))
  (var hit nil)
  (while (and (nil? hit) (<= at (length s)))
    (def caps @{})
    (def e (m s at caps (fn [e] e)))
    (if e (set hit [at e caps]) (++ at)))
  hit)

(defn find-all
  "Every non-overlapping match of RE in TEXT, as [start end] pairs."
  [re text]
  (def s (string text))
  (def out @[])
  (var at 0)
  (while (<= at (length s))
    (def h (find re s at))
    (if (nil? h) (break)
      (do (array/push out [(h 0) (h 1)])
        (set at (if (= (h 1) (h 0)) (inc (h 1)) (h 1))))))
  out)

(defn groups
  "The texts of the capture groups of RE's first match in TEXT, in order, or
  nil when it does not match."
  [re text]
  (when-let [[s e caps] (find re text)]
    (seq [g :range [1 (inc (re :groups))]]
      (when-let [[a b] (caps g)] (string/slice text a b)))))

(defn match?
  "Whether RE matches anywhere in TEXT."
  [re text]
  (truthy? (find re text)))
