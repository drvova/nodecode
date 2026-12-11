# json.janet -- JSON and JSONC in pure Janet.
#
# SPDX-License-Identifier: MIT
#
# Decoding: objects -> tables with string keys, arrays -> arrays,
# null -> nil (or :null in an array, where a hole would shift positions),
# true/false -> booleans.  Encoding accepts tables, structs, arrays, tuples,
# strings, buffers, keywords (as strings), symbols, numbers, booleans, nil
# and :null (both as null).  Keys are written in sorted order so a document
# encodes the same bytes every time.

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
(def- needs-escape (peg/compile '(+ (range "\x00\x1f") (set "\"\\"))))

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

(defn- escape-into [buf s]
  (buffer/push-byte buf 34)
  (var start 0)
  (def n (length s))
  # Jump from one character that needs escaping to the next.
  (var i (peg/find needs-escape s 0))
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
  (buffer/push-string buf (string/slice s start n))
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
        (var j (inc i))
        (while (and (< j n) (index-of (get s j) [32 9 10 13])) (++ j))
        (if (and (< j n) (or (= (get s j) 125) (= (get s j) 93)))
          (buffer/push-byte out 32)
          (buffer/push-byte out 44))
        (++ i))
      (do (buffer/push-byte out c) (++ i))))
  (string out))

(defn decode-jsonc [text] (decode (strip-jsonc text)))
