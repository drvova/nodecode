# delta.janet -- a body as a delta against the body before it: the
# encoding the request log keeps bodies in and the body wire sends them in.
#
# SPDX-License-Identifier: MIT
#
# Upstream: store/bodies.lisp's ENCODE-DELTA and APPLY-DELTA.  A delta is
# copies and inserts over the base followed by the target's own bytes
# already written: the shared prefix and suffix are one copy each, and the
# middle is matched a window at a time (a rolling hash over the base,
# verified before use), so an edit early in a history costs the edit and not
# the rest.  The format is upstream's byte for byte; the rolling hash is
# another (Janet's numbers are doubles, so it works modulo a prime that keeps
# every product exact), which changes only which matches are found first.

(def- delta-window 16)
(def- hash-factor 1000003)
(def- hash-modulus 2147483647)

(defn- window-hash [bytes start]
  (var h 0)
  (for i start (+ start delta-window)
    (set h (mod (+ (* h hash-factor) (bytes i)) hash-modulus)))
  h)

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

(defn encode
  "TARGET as a delta against BASE: ops, each opening with a varint N. An even
  N inserts the N/2 bytes after it; an odd N copies (N-1)/2 bytes from the
  offset in the varint after it, in the source that is BASE followed by
  TARGET as far as it is written."
  [base target]
  (def blen (length base))
  (def tlen (length target))
  (def window delta-window)
  (def top (do (var t 1) (repeat (dec window) (set t (mod (* t hash-factor) hash-modulus))) t))
  (def prefix (common-prefix base target))
  (def suffix (do (var n 0) (def most (- (min blen tlen) prefix))
                (while (and (< n most) (= (base (- blen n 1)) (target (- tlen n 1)))) (++ n)) n))
  (def end (- tlen suffix))
  (def index @{})
  (def sink @"")
  (defn insert [from to]
    (when (< from to) (varint sink (* 2 (- to from))) (buffer/push sink (string/slice target from to))))
  (defn copy [from n] (when (pos? n) (varint sink (inc (* 2 n))) (varint sink from)))
  (defn source-byte [at] (if (< at blen) (base at) (target (- at blen))))
  (var at 0)
  (while (<= at (- blen window)) (put index (window-hash base at) at) (+= at window))
  (copy 0 prefix)
  (var at prefix)
  (var literal prefix)
  (var indexed prefix)
  (var h (if (<= (+ prefix window) end) (window-hash target prefix) 0))
  (while (<= (+ at window) end)
    (var from (index h))
    (def from-base (and from (< from blen)))
    (def limit (if from-base blen (+ blen at)))
    (if (and from (<= (+ from window) limit)
             (do (var ok true) (for k 0 window (unless (= (source-byte (+ from k)) (target (+ at k))) (set ok false) (break))) ok))
      (do
        (var n window)
        (when from-base
          (while (and (> at literal) (> from 0) (= (base (dec from)) (target (dec at))))
            (-- at) (-- from) (++ n)))
        (while (and (< (+ at n) end) (< (+ from n) limit) (= (source-byte (+ from n)) (target (+ at n)))) (++ n))
        (insert literal at)
        (copy from n)
        (+= at n)
        (set literal at)
        (when (<= (+ at window) end) (set h (window-hash target at))))
      (do
        (++ at)
        (when (<= (+ at window) end)
          (set h (mod (+ (* (mod (- h (* (target (dec at)) top)) hash-modulus) hash-factor)
                         (target (+ at window -1)))
                      hash-modulus)))))
    (while (<= (+ indexed window) at)
      (put index (window-hash target indexed) (+ blen indexed))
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

