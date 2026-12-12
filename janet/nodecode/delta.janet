# delta.janet -- a body as a delta against the body before it: the
# encoding the request log keeps bodies in and the body wire sends them in.
#
# SPDX-License-Identifier: MIT
#
# Upstream: store/bodies.lisp's ENCODE-DELTA and APPLY-DELTA.  A delta is
# copies and inserts over the base followed by the target's own bytes
# already written: the shared prefix and suffix are one copy each, and the
# middle is matched a window at a time against every window of the base,
# so an edit early in a history costs the edit and not the rest.  The format
# is upstream's byte for byte; the windows are found another way: upstream
# keys each by a rolling hash of all sixteen bytes, here by its first six
# as one number (exact in a double), rolled a byte at a time, with the rest
# compared when a key matches -- a few operations a byte in the
# interpreter, no string made per window, and runs compared by Janet's core
# a slice at a time.  Which matches are found first may differ; any delta
# applies the same.

(def- delta-window 16)
(def- chunk 256)
(def- key-bytes 6)

(defn- varint [sink n]
  (var n n)
  (forever
    (buffer/push-byte sink (if (> n 127) (bor 128 (band n 127)) n))
    (set n (brushift n 7))
    (unless (pos? n) (break))))

(defn common-prefix [a b]
  (def most (min (length a) (length b)))
  (var at 0)
  (def chunk 4096)
  (while (and (<= (+ at chunk) most) (= (string/slice a at (+ at chunk)) (string/slice b at (+ at chunk)))) (+= at chunk))
  (while (and (< at most) (= (a at) (b at))) (++ at))
  at)

(defn- common-suffix
  "The bytes A and B end alike in, at most MOST."
  [a b most]
  (def la (length a))
  (def lb (length b))
  (var n 0)
  (while (and (<= (+ n chunk) most)
              (= (string/slice a (- la n chunk) (- la n)) (string/slice b (- lb n chunk) (- lb n))))
    (+= n chunk))
  (while (and (< n most) (= (a (- la n 1)) (b (- lb n 1)))) (++ n))
  n)

(defn- run-length
  "How far X from XI and Y from YI run alike, at most MOST bytes."
  [x xi y yi most]
  (var n 0)
  (while (and (<= (+ n chunk) most)
              (= (string/slice x (+ xi n) (+ xi n chunk)) (string/slice y (+ yi n) (+ yi n chunk))))
    (+= n chunk))
  (while (and (< n most) (= (x (+ xi n)) (y (+ yi n)))) (++ n))
  n)

(defn- key-at
  "The key of the window of BYTES at AT: its first `key-bytes` bytes as one
  number, exact in a double."
  [bytes at]
  (+ (* (+ (* (+ (* (+ (* (+ (* (bytes at) 256) (bytes (+ at 1))) 256) (bytes (+ at 2))) 256)
                 (bytes (+ at 3))) 256) (bytes (+ at 4))) 256) (bytes (+ at 5))))

(def- key-top "What the oldest byte of a key weighs." (math/pow 256 5))

(defn encode
  "TARGET as a delta against BASE: ops, each opening with a varint N. An even
  N inserts the N/2 bytes after it; an odd N copies (N-1)/2 bytes from the
  offset in the varint after it, in the source that is BASE followed by
  TARGET as far as it is written."
  [base target]
  # A string is taken as it is: `string` would copy it, a body's length of
  # garbage every round.
  (def base (if (string? base) base (string base)))
  (def target (if (string? target) target (string target)))
  (def blen (length base))
  (def tlen (length target))
  (def window delta-window)
  (def prefix (common-prefix base target))
  (def suffix (common-suffix base target (- (min blen tlen) prefix)))
  (def end (- tlen suffix))
  (def index @{})
  (def sink (buffer/new (+ 64 (div tlen 8))))
  (defn insert [from to]
    (when (< from to) (varint sink (* 2 (- to from))) (buffer/push sink (string/slice target from to))))
  (defn copy [from n] (when (pos? n) (varint sink (inc (* 2 n))) (varint sink from)))
  (defn same-window? [from at]
    # The key matched the first bytes; the rest of the window, byte by byte.
    (var k key-bytes)
    (if (< from blen)
      (while (and (< k window) (= (base (+ from k)) (target (+ at k)))) (++ k))
      (let [f (- from blen)] (while (and (< k window) (= (target (+ f k)) (target (+ at k)))) (++ k))))
    (= k window))
  # All of BASE, not only past the shared prefix: a round's new bytes often
  # repeat old ones (a file read again).  Nothing to match, though, when
  # the bytes between prefix and suffix are fewer than a window.
  (var at 0)
  (when (<= (+ prefix window) end)
    (while (<= at (- blen window)) (put index (key-at base at) at) (+= at window)))
  (copy 0 prefix)
  (var at prefix)
  (var literal prefix)
  (var indexed prefix)
  (var key (when (<= (+ at window) end) (key-at target at)))
  (while (<= (+ at window) end)
    (var from (index key))
    (def from-base (and from (< from blen)))
    # A window of TARGET's own must end where the copy starts.
    (when (and from (not from-base) (> (+ (- from blen) window) at)) (set from nil))
    (when (and from (not (same-window? from at))) (set from nil))
    (if from
      (do
        (var n window)
        (when from-base
          (while (and (> at literal) (> from 0) (= (base (dec from)) (target (dec at))))
            (-- at) (-- from) (++ n)))
        (+= n (if from-base
                (run-length base (+ from n) target (+ at n) (min (- blen from n) (- end at n)))
                (run-length target (+ (- from blen) n) target (+ at n) (min (- at (- from blen) n) (- end at n)))))
        (insert literal at)
        (copy from n)
        (+= at n)
        (set literal at)
        (when (<= (+ at window) end) (set key (key-at target at))))
      (do
        (when (<= (+ at window 1) end)
          (set key (+ (* (- key (* (target at) key-top)) 256) (target (+ at key-bytes)))))
        (++ at)))
    (while (<= (+ indexed window) at)
      (put index (key-at target indexed) (+ blen indexed))
      (+= indexed window)))
  (insert literal end)
  (copy (- blen suffix) suffix)
  sink)

(defn apply
  "The body DELTA (encode-delta's) makes of BASE."
  [delta base]
  (def out @"")
  (def blen (length base))
  (var i 0)
  (defn read-varint []
    (var n 0) (var shift 0)
    (forever
      (def b (delta i)) (++ i)
      (set n (+ n (blshift (band b 127) shift)))
      (+= shift 7)
      (when (< b 128) (break)))
    n)
  (while (< i (length delta))
    (def n (read-varint))
    (def len (brushift n 1))
    (if (even? n)
      (do (buffer/push out (string/slice delta i (+ i len))) (+= i len))
      (let [from (read-varint)]
        (if (< from blen)
          (buffer/push out (string/slice base from (+ from len)))
          # A copy of the target's own bytes, which may overlap what it writes.
          (let [start (- from blen)]
            (if (<= (+ start len) (length out))
              (buffer/push out (string/slice out start (+ start len)))
              (for k 0 len (buffer/push-byte out (out (+ start k))))))))))
  out)

