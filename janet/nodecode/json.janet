# json.janet -- JSON and JSONC in pure Janet.
#
# SPDX-License-Identifier: MIT
#
# Decoding: objects -> tables with string keys, arrays -> arrays,
# null -> nil (or :null in an array, where a hole would shift positions),
# true/false -> booleans.  Encoding accepts tables, structs, arrays, tuples,
# strings, buffers, keywords (as strings), symbols, numbers, booleans, nil
# and :null (both as null).  Keys are written in sorted order so a document
# encodes the same bytes every time.  What is written is always UTF-8: a
# string's broken bytes (a tool's Latin-1 output, a character cut in half)
# go as U+FFFD, since a reader refuses the whole document for one of them.

(import ./util)

(defn- utf8-push [buf cp]
  (cond
    (< cp 0x80) (buffer/push-byte buf cp)
    (< cp 0x800) (buffer/push-byte buf (bor 0xC0 (brshift cp 6)) (bor 0x80 (band cp 0x3F)))
    (< cp 0x10000) (buffer/push-byte buf (bor 0xE0 (brshift cp 12))
                                     (bor 0x80 (band (brshift cp 6) 0x3F))
                                     (bor 0x80 (band cp 0x3F)))
    (buffer/push-byte buf (bor 0xF0 (brshift cp 18))
                      (bor 0x80 (band (brshift cp 12) 0x3F))
                      (bor 0x80 (band (brshift cp 6) 0x3F))
                      (bor 0x80 (band cp 0x3F)))))

(defn- hexval [c]
  (cond (and (>= c 48) (<= c 57)) (- c 48)
        (and (>= c 97) (<= c 102)) (- c 87)
        (and (>= c 65) (<= c 70)) (- c 55)
        (error "bad hex digit")))

(def- string-stop (peg/compile '(set "\"\\")))
(def- needs-escape (peg/compile ~(set ,(string/from-bytes ;(range 0x20) 34 92))))

(defn decode
  "Parse one JSON value from TEXT. Errors name the byte where parsing failed.
  KEEP-NULL keeps an object's null members as :null; KEEP-ORDER keeps each
  object's key order as :json/order on its prototype, which encode follows."
  [text &opt keep-null keep-order]
  (def s (string text))
  (def n (length s))
  (var i 0)
  (defn fail [msg]
    (error (string/format "malformed JSON at byte %d: %s" i msg)))
  (defn ws []
    (while (and (< i n) (let [c (get s i)] (or (= c 32) (= c 10) (= c 13) (= c 9))))
      (++ i)))
  (var value nil)
  (defn read-string []
    (++ i)
    (def buf @"")
    (var done false)
    (while (not done)
      (when (>= i n) (fail "unterminated string"))
      # The next quote or backslash, whichever comes first.
      (def k (or (peg/find string-stop s i) (fail "unterminated string")))
      (if (= 92 (get s k))
        (do
          (buffer/push-string buf (string/slice s i k))
          (set i (inc k))
          (when (>= i n) (fail "unterminated escape"))
          (def c (get s i))
          (++ i)
          (case c
            (chr "n") (buffer/push-byte buf 10)
            (chr "t") (buffer/push-byte buf 9)
            (chr "r") (buffer/push-byte buf 13)
            (chr "b") (buffer/push-byte buf 8)
            (chr "f") (buffer/push-byte buf 12)
            (chr "/") (buffer/push-byte buf 47)
            (chr "\\") (buffer/push-byte buf 92)
            (chr "\"") (buffer/push-byte buf 34)
            (chr "u")
            (do
              (when (> (+ i 4) n) (fail "short \\u escape"))
              (var cp (reduce (fn [a c] (+ (* a 16) (hexval c))) 0 (string/slice s i (+ i 4))))
              (+= i 4)
              (when (and (>= cp 0xD800) (<= cp 0xDBFF)
                         (<= (+ i 6) n) (= (get s i) 92) (= (get s (inc i)) (chr "u")))
                (def lo (reduce (fn [a c] (+ (* a 16) (hexval c))) 0 (string/slice s (+ i 2) (+ i 6))))
                (when (and (>= lo 0xDC00) (<= lo 0xDFFF))
                  (set cp (+ 0x10000 (blshift (- cp 0xD800) 10) (- lo 0xDC00)))
                  (+= i 6)))
              (utf8-push buf cp))
            (fail (string "bad escape \\" (string/from-bytes c)))))
        (do
          (buffer/push-string buf (string/slice s i k))
          (set i (inc k))
          (set done true))))
    (string buf))
  (defn read-number []
    (def start i)
    (while (and (< i n) (let [c (get s i)]
                          (or (and (>= c 48) (<= c 57)) (= c 45) (= c 43) (= c 46) (= c 101) (= c 69))))
      (++ i))
    (def v (scan-number (string/slice s start i)))
    (when (nil? v) (set i start) (fail "bad number"))
    v)
  (defn read-value []
    (ws)
    (when (>= i n) (fail "unexpected end"))
    (def c (get s i))
    (cond
      (= c 123) # {
      (do
        (++ i)
        (def t @{})
        (def order (when keep-order @[]))
        (when order (table/setproto t @{:json/order order}))
        (ws)
        (if (= (get s i) 125) (++ i)
          (do
            (var more true)
            (while more
              (ws)
              (unless (= (get s i) 34) (fail "expected a string key"))
              (def k (read-string))
              (when (and order (nil? (get t k))) (array/push order k))
              (ws)
              (unless (= (get s i) 58) (fail "expected :"))
              (++ i)
              (def v (read-value))
              (put t k (if (and keep-null (nil? v)) :null v))
              (ws)
              (case (get s i)
                44 (++ i)
                125 (do (++ i) (set more false))
                (fail "expected , or }")))))
        t)
      (= c 91) # [
      (do
        (++ i)
        (def a @[])
        (ws)
        (if (= (get s i) 93) (++ i)
          (do
            (var more true)
            (while more
              (def v (read-value))
              (array/push a (if (nil? v) :null v))
              (ws)
              (case (get s i)
                44 (++ i)
                93 (do (++ i) (set more false))
                (fail "expected , or ]")))))
        a)
      (= c 34) (read-string)
      (= c 116) (if (= "true" (string/slice s i (min n (+ i 4)))) (do (+= i 4) true) (fail "bad literal"))
      (= c 102) (if (= "false" (string/slice s i (min n (+ i 5)))) (do (+= i 5) false) (fail "bad literal"))
      (= c 110) (if (= "null" (string/slice s i (min n (+ i 4)))) (do (+= i 4) nil) (fail "bad literal"))
      (or (= c 45) (and (>= c 48) (<= c 57))) (read-number)
      (fail (string/format "%q begins no value" (string/from-bytes c)))))
  (set value (read-value))
  (ws)
  (when (< i n) (fail "trailing characters"))
  value)

(defn decode-safe
  "Like decode, but returns [ok value-or-message]."
  [text]
  (try [true (decode text)] ([e] [false (string e)])))

# ---------------------------------------------------------------- encoding

(def- ascii (string/from-bytes ;(range 0x80)))
(def- plain "The ASCII a string holds as it is." (string/from-bytes ;(filter |(not (index-of $ [34 92])) (range 0x20 0x80))))

(defn- escape-into [buf s]
  # Scans in C first: most strings need nothing, and only one past ASCII is
  # read for broken bytes.
  (def as-is (string/check-set plain s))
  (def s (if (or as-is (string/check-set ascii s)) s (util/valid-utf8 s)))
  (buffer/push-byte buf 34)
  (var start 0)
  (def n (length s))
  # Jump from one character that needs escaping to the next.
  (var i (unless as-is (peg/find needs-escape s 0)))
  (while i
    (def c (get s i))
    (buffer/push-string buf (string/slice s start i))
    (set start (inc i))
    (case c
      34 (buffer/push-string buf "\\\"")
      92 (buffer/push-string buf "\\\\")
      10 (buffer/push-string buf "\\n")
      13 (buffer/push-string buf "\\r")
      9 (buffer/push-string buf "\\t")
      (buffer/push-string buf (string/format "\\u%04x" c)))
    (set i (peg/find needs-escape s start)))
  (buffer/push-string buf (if (zero? start) s (string/slice s start n)))
  (buffer/push-byte buf 34))

(defn- key-string [k]
  (cond (string? k) k
        (or (buffer? k) (keyword? k) (symbol? k)) (string k)
        (string/format "%j" k)))

(defn encode-into [buf x &opt indent depth]
  (defn nl [d]
    (when indent
      (buffer/push-byte buf 10)
      (for _ 0 (* d indent) (buffer/push-byte buf 32))))
  (defn enc [x depth]
    (cond
      (string? x) (escape-into buf x)
      (or (nil? x) (= x :null)) (buffer/push-string buf "null")
      (= x true) (buffer/push-string buf "true")
      (= x false) (buffer/push-string buf "false")
      (number? x)
      (cond
        (not= x x) (buffer/push-string buf "null")
        (or (= x math/inf) (= x math/-inf)) (buffer/push-string buf "null")
        (and (= x (math/floor x)) (< (math/abs x) 1e15)) (buffer/push-string buf (string/format "%d" x))
        (buffer/push-string buf (string/format "%.17g" x)))
      (or (buffer? x) (symbol? x) (keyword? x)) (escape-into buf (string x))
      (indexed? x)
      (if (empty? x) (buffer/push-string buf "[]")
        (do
          (buffer/push-byte buf 91)
          (var first true)
          (each v x
            (unless first (buffer/push-byte buf 44))
            (set first false)
            (nl (inc depth))
            (enc v (inc depth)))
          (nl depth)
          (buffer/push-byte buf 93)))
      (dictionary? x)
      (do
        # [key value] tuples sort by key in C; keys are distinct.
        (def pairs @[])
        (eachp [k v] x (unless (nil? v) (array/push pairs [(key-string k) v])))
        (if (empty? pairs) (buffer/push-string buf "{}")
          (do
            # A table decoded with its key order is written in that order.
            (def order (when (table? x) (get x :json/order)))
            (if order
              (let [rank (tabseq [[i k] :pairs order] k i)]
                (sort-by |(get rank ($ 0) math/inf) pairs))
              (sort pairs))
            (buffer/push-byte buf 123)
            (var first true)
            (each [k v] pairs
              (unless first (buffer/push-byte buf 44))
              (set first false)
              (nl (inc depth))
              (escape-into buf k)
              (buffer/push-byte buf 58)
              (when indent (buffer/push-byte buf 32))
              (enc v (inc depth)))
            (nl depth)
            (buffer/push-byte buf 125))))
      (escape-into buf (string/format "%q" x))))
  (enc x (or depth 0))
  buf)

(defn encode
  "X as JSON text. With INDENT, pretty-printed by that many spaces."
  [x &opt indent]
  (string (encode-into @"" x indent)))

# -------------------------------------------------------------------- JSONC

(defn strip-jsonc
  "JSONC to JSON: comments become spaces (so byte offsets hold) and a comma
  before } or ] is dropped."
  [text]
  (def s (string text))
  (def n (length s))
  (def out (buffer/new n))
  (var i 0)
  (while (< i n)
    (def c (get s i))
    (cond
      (= c 34)
      (do
        (buffer/push-byte out c)
        (++ i)
        (var done false)
        (while (and (not done) (< i n))
          (def d (get s i))
          (buffer/push-byte out d)
          (++ i)
          (cond (= d 92) (when (< i n) (buffer/push-byte out (get s i)) (++ i))
                (= d 34) (set done true))))
      (and (= c 47) (= (get s (inc i)) 47))
      (while (and (< i n) (not= (get s i) 10)) (buffer/push-byte out 32) (++ i))
      (and (= c 47) (= (get s (inc i)) 42))
      (do
        (+= i 2) (buffer/push-string out "  ")
        (while (and (< i n) (not (and (= (get s i) 42) (= (get s (inc i)) 47))))
          (buffer/push-byte out (if (= (get s i) 10) 10 32)) (++ i))
        (+= i 2) (buffer/push-string out "  "))
      (= c 44)
      (do
        # The next significant character decides, comments stepped over:
        # a comment between a trailing comma and its closer lets it go.
        (var j (inc i))
        (var stepping true)
        (while (and stepping (< j n))
          (def d (get s j))
          (cond
            (index-of d [32 9 10 13 12]) (++ j)
            (and (= d 47) (= (get s (inc j)) 47))
            (while (and (< j n) (not= (get s j) 10)) (++ j))
            (and (= d 47) (= (get s (inc j)) 42))
            (let [k (string/find "*/" s (+ j 2))] (set j (if k (+ k 2) n)))
            (set stepping false)))
        (if (and (< j n) (or (= (get s j) 125) (= (get s j) 93)))
          (buffer/push-byte out 32)
          (buffer/push-byte out 44))
        (++ i))
      (do (buffer/push-byte out c) (++ i))))
  (string out))

(defn decode-jsonc [text] (decode (strip-jsonc text)))

# ------------------------------------------------------------- JSONC edits
# Setting one member of an operator-owned document, every other byte
# unchanged (upstream lib/json.lisp's set-jsonc-path).  Decode, change and
# re-encode would drop every comment and re-sort the keys, so this is span
# arithmetic and a splice: what a string or a comment is stays the business
# of the three scanners below, and nothing else re-decides it.

(def- jsonc-indent-step "One nesting step for synthesized JSONC." "  ")

(defn- jsonc-refuse [& parts] (error (string "malformed JSONC document: " ;parts)))

(defn- jsonc-space? [c] (or (= c 32) (= c 9) (= c 10) (= c 13) (= c 12)))

(defn- jsonc-string-end
  "I names a string's opening quote: the index just past its closer."
  [s i limit]
  (var j (inc i))
  (var out nil)
  (while (and (nil? out) (< j limit))
    (def c (get s j))
    (cond (= c 92) (+= j 2)
          (= c 34) (set out (inc j))
          (++ j)))
  (or out (jsonc-refuse "unterminated string at " i)))

(defn- jsonc-comment-end
  "The index just past the comment opening at I, or nil when I opens none.
  A // comment ends before its newline."
  [s i limit]
  (when (and (< (inc i) limit) (= 47 (get s i)))
    (case (get s (inc i))
      47 (or (when-let [k (string/find "\n" s (+ i 2))] (when (< k limit) k)) limit)
      42 (let [k (string/find "*/" s (+ i 2))]
           (if (and k (<= (+ k 2) limit)) (+ k 2)
             (jsonc-refuse "unterminated block comment at " i)))
      nil)))

(defn- jsonc-trivia-end
  "The first index in [I,LIMIT) holding a significant character; LIMIT when none."
  [s i limit]
  (var j i)
  (var out nil)
  (while (and (nil? out) (< j limit))
    (if-let [e (jsonc-comment-end s j limit)]
      (set j e)
      (if (jsonc-space? (get s j)) (++ j) (set out j))))
  (or out limit))

(defn- jsonc-value-end
  "The index just past the complete value whose first significant character is at I."
  [s i limit]
  (def c (get s i))
  (cond
    (= c 34) (jsonc-string-end s i limit)
    (or (= c 123) (= c 91))
    (do
      (var depth 0)
      (var j i)
      (var out nil)
      (while (and (nil? out) (< j limit))
        (def inner (get s j))
        (set j (or (jsonc-comment-end s j limit)
                   (and (= inner 34) (jsonc-string-end s j limit))
                   (inc j)))
        (cond (or (= inner 123) (= inner 91)) (++ depth)
              (or (= inner 125) (= inner 93)) (when (zero? (-- depth)) (set out j))))
      (or out (jsonc-refuse "unbalanced container opened at " i)))
    (do
      (var j i)
      (while (and (< j limit)
                  (not (index-of (get s j) [44 125 93]))
                  (not (jsonc-space? (get s j)))
                  (not (jsonc-comment-end s j limit)))
        (++ j))
      j)))

(defn- jsonc-members
  "[key-start key-end value-start value-end] for each direct member of the
  object whose { is at OPEN and whose } is at CLOSE, in document order."
  [s open close]
  (def out @[])
  (var i (jsonc-trivia-end s (inc open) close))
  (var more true)
  (while (and more (< i close) (= 34 (get s i)))
    (def key-start i)
    (def key-end (jsonc-string-end s i close))
    (def colon (jsonc-trivia-end s key-end close))
    (unless (and (< colon close) (= 58 (get s colon)))
      (jsonc-refuse "member at " key-start " carries no colon"))
    (def value-start (jsonc-trivia-end s (inc colon) close))
    (def value-end (jsonc-value-end s value-start close))
    (array/push out [key-start key-end value-start value-end])
    (set i (jsonc-trivia-end s value-end close))
    (if (and (< i close) (= 44 (get s i)))
      (set i (jsonc-trivia-end s (inc i) close))
      (set more false)))
  out)

(defn- jsonc-member-bounds
  "[value-start value-end key-start] for KEY's direct member of the object at [OPEN,CLOSE], or nil."
  [s key open close]
  (when-let [m (find |(= key (string/slice s (inc ($ 0)) (dec ($ 1)))) (jsonc-members s open close))]
    [(m 2) (m 3) (m 0)]))

(defn- jsonc-line-indent
  "The whitespace opening the line I sits on."
  [s i]
  (var start i)
  (while (and (> start 0) (not= 10 (get s (dec start)))) (-- start))
  (var text start)
  (while (and (< text i) (index-of (get s text) [32 9])) (++ text))
  (string/slice s start text))

(defn- has-newline? [s start end]
  (def k (string/find "\n" s start))
  (and k (< k end)))

(defn- jsonc-member-indent
  "The indent a new direct member of the object at [OPEN,CLOSE] carries: the
  last member's line indent, or the object's line indent plus a step; nil
  when the object keeps its members on one line."
  [s open close]
  (def ms (jsonc-members s open close))
  (if-let [last-key (get (last ms) 0)]
    (when (has-newline? s open last-key) (jsonc-line-indent s last-key))
    (when (or (has-newline? s open close) (has-newline? s 0 open))
      (string (jsonc-line-indent s open) jsonc-indent-step))))

# The value model: what a writer may put is a Janet value read once into a
# tree, so the renderer and the comparison never re-decide what it means:
# [:object [[key tree] ...]], [:array [tree ...]], or a scalar (a string, a
# number, true, false or :null).

(defn- jsonc-writable [x]
  (cond
    (or (string? x) (number? x) (boolean? x) (= x :null)) x
    (or (buffer? x) (symbol? x) (keyword? x)) (string x)
    (nil? x) (jsonc-refuse "nil is ambiguous: write :null, false, or @[] for an empty array")
    (dictionary? x)
    (let [order (when (table? x) (get x :json/order))
          ks (filter |(not (nil? (get x $))) (keys x))
          rank (when order (tabseq [[i k] :pairs order] k i))
          ks (if rank (sort-by |(get rank $ math/inf) (sort ks)) (sort (map |(if (string? $) $ (string $)) ks)))]
      [:object (seq [k :in ks] [(string k) (jsonc-writable (get x k))])])
    (indexed? x) [:array (map jsonc-writable x)]
    (jsonc-refuse (string/format "%q is not a JSON value" x))))

(defn- tree-kind [t] (if (and (tuple? t) (index-of (get t 0) [:object :array])) (t 0) :scalar))

(defn- tree-equal? [t decoded]
  (case (tree-kind t)
    :object (and (table? decoded)
                 (= (length decoded) (length (t 1)))
                 (all (fn [[k inner]] (and (has-key? decoded k) (tree-equal? inner (get decoded k)))) (t 1)))
    :array (and (array? decoded) (= (length decoded) (length (t 1)))
                (all |(tree-equal? $0 $1) (t 1) decoded))
    (cond (string? t) (= t decoded)
          (number? t) (and (number? decoded) (= t decoded))
          (= t :null) (or (= decoded :null) (nil? decoded))
          (= t decoded))))

(var- render-member nil)

(defn- render-value [t indent]
  (case (tree-kind t)
    :object (let [ms (t 1)]
              (cond
                (empty? ms) "{}"
                indent (let [inner (string indent jsonc-indent-step)]
                         (string "{" (string/join (seq [[k v] :in ms] (string "\n" inner (render-member k v inner))) ",")
                                 "\n" indent "}"))
                (string "{ " (string/join (seq [[k v] :in ms] (render-member k v nil)) ", ") " }")))
    :array (string "[" (string/join (map |(render-value $ nil) (t 1)) ", ") "]")
    (encode t)))

(set render-member (fn [k t indent] (string (encode k) ": " (render-value t indent))))

(defn- dotted [path] (string/join path "."))

(defn- tree-leaves [t path]
  (if (= :object (tree-kind t))
    (mapcat (fn [[k inner]] (tree-leaves inner [;path k])) (t 1))
    [(dotted path)]))

(defn- nest [path t]
  (reduce (fn [inner k] [:object [[k inner]]]) t (reverse path)))

(defn- member-line-start
  "Where a removal of the member at I starts: the newline opening its line
  when only whitespace shares that line, else I itself."
  [s i]
  (var b (dec i))
  (while (and (>= b 0) (index-of (get s b) [32 9])) (-- b))
  (if (and (>= b 0) (= 10 (get s b))) b i))

(defn- merge-edits
  "[edits added replaced] making the object at [OPEN,CLOSE] say every [key
  tree] of MEMBERS: a member already saying its tree is left alone, an object
  merges into an object, anything else is replaced whole, and the absent ones
  are inserted together in the object's own style. Never removes a member."
  [s open close members path]
  (def edits @[])
  (def added @[])
  (def replaced @[])
  (def missing @[])
  (each m members
    (def [k t] m)
    (def leaf [;path k])
    (def bounds (jsonc-member-bounds s k open close))
    (cond
      (nil? bounds) (array/push missing m)
      (let [[vs ve] bounds]
        (try (tree-equal? t (decode (strip-jsonc (string/slice s vs ve)) true)) ([_] false)))
      nil
      (and (= :object (tree-kind t)) (= 123 (get s (bounds 0))))
      (let [[e a r] (merge-edits s (bounds 0) (dec (bounds 1)) (t 1) leaf)]
        (array/concat edits e) (array/concat added a) (array/concat replaced r))
      (let [[vs ve] bounds]
        (array/push edits [vs ve (render-value t (and (= :object (tree-kind t))
                                                      (jsonc-member-indent s open close)
                                                      (jsonc-line-indent s vs)))])
        (array/push replaced (dotted leaf)))))
  (unless (empty? missing)
    (def indent (jsonc-member-indent s open close))
    (def rendered (seq [[k t] :in missing] (render-member k t indent)))
    (def last-end (get (last (jsonc-members s open close)) 3))
    (if last-end
      (array/push edits [last-end last-end
                         (string/join (seq [r :in rendered] (string (if indent (string ",\n" indent) ", ") r)))])
      (do
        # No members: everything between the braces is trivia; replace from
        # past the last comment in it, so a comment there survives.
        (var tail (inc open))
        (var i (inc open))
        (while (< i close)
          (if-let [e (jsonc-comment-end s i close)]
            (do (set tail e) (set i e))
            (++ i)))
        (array/push edits [tail close
                           (if indent
                             (string (string/join (seq [r :in rendered] (string "\n" indent r)) ",")
                                     "\n" (jsonc-line-indent s open))
                             (string " " (string/join rendered ", ") " "))])))
    (each [k t] missing (array/concat added (tree-leaves t [;path k]))))
  [edits added replaced])

(defn- path-edits
  "[edits added replaced removed] writing TREE at PATH inside the object at [OPEN,CLOSE]."
  [s open close path t prefix]
  (def k (path 0))
  (def rest (slice path 1))
  (def here [;prefix k])
  (def bounds (jsonc-member-bounds s k open close))
  (cond
    (and bounds (not (empty? rest)))
    (do (unless (= 123 (get s (bounds 0))) (jsonc-refuse (dotted here) " is not an object"))
      (path-edits s (bounds 0) (dec (bounds 1)) rest t here))
    (= t :remove)
    (if (nil? bounds) [@[] @[] @[] @[]]
      (let [[vs ve key-start] bounds
            ms (jsonc-members s open close)
            pos (find-index |(= key-start ($ 0)) ms)
            nxt (get ms (inc pos))
            prev (when (pos? pos) (ms (dec pos)))
            start (member-line-start s key-start)
            end (cond nxt (member-line-start s (nxt 0))
                      (and (not= start key-start) (has-newline? s ve close)) (string/find "\n" s ve)
                      ve)
            comma (when (and (nil? nxt) prev)
                    (let [at (jsonc-trivia-end s (prev 3) close)]
                      (when (and (< at close) (= 44 (get s at))) at)))]
        [(array ;(if comma [[comma (inc comma) ""]] []) [start end ""]) @[] @[] @[(dotted here)]]))
    (let [[e a r] (merge-edits s open close [[k (nest rest t)]] prefix)]
      [e a r @[]])))

(defn set-jsonc-path
  "SOURCE, JSONC text, with VALUE written at PATH (a list of member keys from
  the root, or one key) and every other byte unchanged: [text added replaced
  removed], the dotted paths of the members the write added, replaced and
  removed. All three empty means SOURCE already said it, and TEXT is SOURCE.
  An object value merges into the object at PATH member by member (never
  removing one); anything else replaces the member whole. :remove takes the
  member out, separator and all, and creates nothing on the way. Objects
  missing along PATH are made in the document's own indent and comma style;
  an empty or comment-only SOURCE becomes a minimal document. A document it
  does not understand -- a root that is not an object, a member along PATH
  that is not an object, an unterminated string or comment -- is refused."
  [source path value]
  (def s (string source))
  (def t (if (= value :remove) :remove (jsonc-writable value)))
  (def path (cond (bytes? path) [(string path)]
                  (and (indexed? path) (not (empty? path))) (map string path)
                  (jsonc-refuse (string/format "a path is a list of member keys, not %q" path))))
  (def n (length s))
  (def root (jsonc-trivia-end s 0 n))
  (cond
    (and (= root n) (= t :remove)) [s @[] @[] @[]]
    (= root n)
    [(string "{\n" jsonc-indent-step (render-member (path 0) (nest (slice path 1) t) jsonc-indent-step) "\n}\n")
     (tree-leaves t path) @[] @[]]
    (not= 123 (get s root)) (jsonc-refuse "root is " (string/from-bytes (get s root)) ", not an object")
    (let [[edits added replaced removed] (path-edits s root (dec (jsonc-value-end s root n)) path t @[])]
      (if (empty? edits) [s added replaced removed]
        (let [out @""]
          (var cursor 0)
          (each [start end text] (sort-by first edits)
            (unless (<= cursor start end n) (jsonc-refuse "overlapping edit at " start))
            (buffer/push out (string/slice s cursor start) text)
            (set cursor end))
          (buffer/push out (string/slice s cursor))
          [(string out) added replaced removed])))))
