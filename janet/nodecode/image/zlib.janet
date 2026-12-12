# zlib.janet -- zlib streams (RFC 1950) over DEFLATE (RFC 1951), in Janet.
#
# SPDX-License-Identifier: MIT
#
# Upstream inflates a PNG's image data through chipz and deflates the PNG it
# writes through salza2.  This is both: `inflate` reads every block type
# (stored, fixed and dynamic Huffman) and checks the Adler-32; `deflate`
# writes what salza2 writes, LZ77 over a 32 KiB window with hash chains,
# coded with the fixed Huffman codes.  `crc32` is PNG's chunk checksum.
#
# Janet's bitwise operators work on 32-bit integers, so the bit buffers
# here never hold more than 31 bits.

(defn- reverse-bits [code len]
  (var r 0)
  (var c code)
  (for _ 0 len
    (set r (bor (blshift r 1) (band c 1)))
    (set c (brshift c 1)))
  r)

# ------------------------------------------------------------------ checksums

(def- crc-table
  (let [t (array/new 256)]
    (for n 0 256
      (var c n)
      (for _ 0 8
        (def half (band (brshift c 1) 0x7FFFFFFF))
        (set c (if (odd? c) (bxor -306674912 half) half)))
      (put t n c))
    t))

(defn crc32
  "The CRC-32 of BYTES (a buffer or string) from START below END, continuing
  from CRC (an unsigned 32-bit value, 0 to start). Answers it unsigned."
  [bytes &opt start end crc]
  (default start 0)
  (default end (length bytes))
  # C stays a signed 32-bit value; a right shift masks off the sign.
  (var c (bnot (if crc (if (> crc 0x7FFFFFFF) (- crc 0x100000000) crc) 0)))
  (var i start)
  (while (< i end)
    (set c (bxor (get crc-table (band (bxor c (get bytes i)) 255)) (band (brshift c 8) 0xFFFFFF)))
    (++ i))
  (set c (bnot c))
  (if (< c 0) (+ c 0x100000000) c))

(defn adler32
  "The Adler-32 of BYTES, unsigned."
  [bytes]
  (var a 1)
  (var b 0)
  (var i 0)
  (def n (length bytes))
  (while (< i n)
    # 5552 bytes keep the sums exact before the modulo, as zlib does.
    (def stop (min n (+ i 5552)))
    (while (< i stop)
      (set a (+ a (get bytes i)))
      (set b (+ b a))
      (++ i))
    (set a (% a 65521))
    (set b (% b 65521)))
  (+ (* b 65536) a))

# ------------------------------------------------------------------ inflate

(def- length-base @[3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258])
(def- length-extra @[0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0])
(def- dist-base @[1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577])
(def- dist-extra @[0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13])
(def- order @[16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15])

(defn- build-table
  "A decoding table for code LENGTHS (an array, 0 for an unused symbol): an
  array of 2^max entries indexed by the next max bits (least significant
  first), each symbol*16 + its length, or -1 where no code lies.
  => [table max]."
  [lengths]
  (var mx 0)
  (each l lengths (when (> l mx) (set mx l)))
  (when (zero? mx) (break [(array/new-filled 1 -1) 0]))
  (def counts (array/new-filled 16 0))
  (each l lengths (when (pos? l) (put counts l (+ 1 (counts l)))))
  (def next (array/new-filled 16 0))
  (var code 0)
  (for bits 1 16
    (set code (blshift (+ code (counts (- bits 1))) 1))
    (put next bits code))
  (def size (blshift 1 mx))
  (def table (array/new-filled size -1))
  (for sym 0 (length lengths)
    (def l (lengths sym))
    (when (pos? l)
      (def c (next l))
      (put next l (+ c 1))
      (when (>= c (blshift 1 l)) (error "an over-subscribed Huffman code"))
      (def r (reverse-bits c l))
      (def entry (+ (* sym 16) l))
      (var i r)
      (def step (blshift 1 l))
      (while (< i size)
        (put table i entry)
        (+= i step))))
  [table mx])

(def- fixed-tables
  (let [ll (array/new-filled 288 8) d (array/new-filled 30 5)]
    (for i 144 256 (put ll i 9))
    (for i 256 280 (put ll i 7))
    [(build-table ll) (build-table d)]))

(defn inflate-raw
  "The bytes the raw DEFLATE stream in SRC from START inflates to, as a buffer.
  => [out position-past-the-stream]. LIMIT, when given, refuses output past it."
  [src &opt start limit]
  (def out @"")
  (var pos (or start 0))
  (def n (length src))
  (var bb 0)    # bit buffer, least significant bit next
  (var bc 0)    # bits in it
  (defn need [k]
    (while (< bc k)
      (when (>= pos n) (error "the stream ends early"))
      (set bb (bor bb (blshift (get src pos) bc)))
      (++ pos)
      (+= bc 8)))
  (defn bits [k]
    (need k)
    (def v (band bb (- (blshift 1 k) 1)))
    (set bb (brushift bb k))
    (-= bc k)
    v)
  (defn decode [table mx]
    # Fill up to MX bits when the stream has them; a short tail is fine
    # when the code it holds is shorter.
    (while (and (< bc mx) (< pos n))
      (set bb (bor bb (blshift (get src pos) bc)))
      (++ pos)
      (+= bc 8))
    (def e (get table (band bb (- (blshift 1 mx) 1))))
    (when (or (nil? e) (< e 0)) (error "an invalid Huffman code"))
    (def l (band e 15))
    (when (> l bc) (error "the stream ends early"))
    (set bb (brushift bb l))
    (-= bc l)
    (brshift e 4))
  (var final false)
  (while (not final)
    (set final (= 1 (bits 1)))
    (def btype (bits 2))
    (case btype
      0 (do
          (set bb 0) (set bc 0)
          (when (> (+ pos 4) n) (error "a stored block cut short"))
          (def len (+ (get src pos) (* 256 (get src (+ pos 1)))))
          (def nlen (+ (get src (+ pos 2)) (* 256 (get src (+ pos 3)))))
          (unless (= len (- 65535 nlen)) (error "a stored block's length check fails"))
          (+= pos 4)
          (when (> (+ pos len) n) (error "a stored block cut short"))
          (buffer/blit out src (length out) pos (+ pos len))
          (+= pos len))
      3 (error "a block of type 3, which DEFLATE has not")
      (do
        (var lt nil) (var lm 0) (var dt nil) (var dm 0)
        (if (= btype 1)
          (let [[[a b] [c d]] fixed-tables] (set lt a) (set lm b) (set dt c) (set dm d))
          (do
            (def hlit (+ 257 (bits 5)))
            (def hdist (+ 1 (bits 5)))
            (def hclen (+ 4 (bits 4)))
            (def cl (array/new-filled 19 0))
            (for i 0 hclen (put cl (order i) (bits 3)))
            (def [ct cm] (build-table cl))
            (def lens (array/new-filled (+ hlit hdist) 0))
            (var i 0)
            (while (< i (+ hlit hdist))
              (def sym (decode ct cm))
              (cond
                (< sym 16) (do (put lens i sym) (++ i))
                (= sym 16) (do (when (zero? i) (error "a repeat with nothing before it"))
                             (def prev (lens (- i 1)))
                             (repeat (+ 3 (bits 2)) (put lens i prev) (++ i)))
                (= sym 17) (repeat (+ 3 (bits 3)) (put lens i 0) (++ i))
                (repeat (+ 11 (bits 7)) (put lens i 0) (++ i))))
            (when (> (length lens) (+ hlit hdist)) (error "code lengths run past their count"))
            (def [a b] (build-table (slice lens 0 hlit)))
            (def [c d] (build-table (slice lens hlit)))
            (set lt a) (set lm b) (set dt c) (set dm d)))
        (var done false)
        (def lmask (- (blshift 1 lm) 1))
        (while (not done)
          # The literal/length decode, inline: the hot path.
          (while (and (< bc lm) (< pos n))
            (set bb (bor bb (blshift (get src pos) bc)))
            (++ pos)
            (+= bc 8))
          (def e (get lt (band bb lmask)))
          (when (or (nil? e) (< e 0)) (error "an invalid Huffman code"))
          (def l (band e 15))
          (when (> l bc) (error "the stream ends early"))
          (set bb (brushift bb l))
          (-= bc l)
          (def sym (brshift e 4))
          (cond
            (< sym 256) (buffer/push-byte out sym)
            (= sym 256) (set done true)
            (do
              (def li (- sym 257))
              (when (>= li 29) (error "an invalid length code"))
              (def len (+ (length-base li) (bits (length-extra li))))
              (def ds (decode dt dm))
              (when (>= ds 30) (error "an invalid distance code"))
              (def dist (+ (dist-base ds) (bits (dist-extra ds))))
              (var from (- (length out) dist))
              (when (< from 0) (error "a distance past the start of the output"))
              (if (>= dist len)
                (buffer/blit out out (length out) from (+ from len))
                (repeat len
                  (buffer/push-byte out (get out from))
                  (++ from)))))
          (when (and limit (> (length out) limit)) (error "it inflates past what it may"))))))
  # Unused whole bytes of the bit buffer belong after the stream.
  [out (- pos (brshift bc 3))])

(defn inflate
  "The bytes the zlib stream BYTES inflates to, as a buffer; raises on a
  stream it cannot read or whose Adler-32 does not match. LIMIT, when given,
  refuses output past that many bytes."
  [bytes &opt limit]
  (when (< (length bytes) 2) (error "too short for a zlib stream"))
  (def cmf (get bytes 0))
  (def flg (get bytes 1))
  (unless (= 8 (band cmf 15)) (error "not a deflate stream"))
  (unless (zero? (% (+ (* cmf 256) flg) 31)) (error "a zlib header whose check fails"))
  (when (pos? (band flg 32)) (error "a zlib stream that needs a preset dictionary"))
  (def [out pos] (inflate-raw bytes 2 limit))
  (when (<= (+ pos 4) (length bytes))
    (def want (+ (* (get bytes pos) 16777216) (* (get bytes (+ pos 1)) 65536)
                 (* (get bytes (+ pos 2)) 256) (get bytes (+ pos 3))))
    (unless (= want (adler32 out)) (error "the Adler-32 does not match")))
  out)

# ------------------------------------------------------------------ deflate

# The fixed codes, reversed for LSB-first output: code and length by symbol.
(def- fixed-ll-code (array/new 288))
(def- fixed-ll-len (array/new 288))
(let [ranges [[0 143 0x30 8] [144 255 0x190 9] [256 279 0 7] [280 287 0xC0 8]]]
  (each [lo hi base len] ranges
    (for s lo (+ hi 1)
      (put fixed-ll-code s (reverse-bits (+ base (- s lo)) len))
      (put fixed-ll-len s len))))
(def- fixed-d-code (seq [d :range [0 30]] (reverse-bits d 5)))

# Symbol and extra bits for each match length 3..258 and distance 1..32768.
(def- len-sym (array/new-filled 259 0))
(def- len-xbits (array/new-filled 259 0))
(def- len-xval (array/new-filled 259 0))
(for li 0 28
  (def lo (length-base li))
  (for l lo (min 259 (+ lo (blshift 1 (length-extra li))))
    (put len-sym l (+ 257 li))
    (put len-xbits l (length-extra li))
    (put len-xval l (- l lo))))
(put len-sym 258 285) (put len-xbits 258 0) (put len-xval 258 0)

(defn- dist-code [d]
  (var lo 0) (var hi 29)
  (while (< lo hi)
    (def mid (brshift (+ lo hi 1) 1))
    (if (<= (dist-base mid) d) (set lo mid) (set hi (- mid 1))))
  lo)

(def- dist-sym-small (seq [d :range [0 257]] (if (zero? d) 0 (dist-code d))))
(def- dist-sym-large (seq [k :range [0 256]] (dist-code (+ 1 (* k 128)))))

(defn deflate-raw
  "SRC compressed to a raw DEFLATE stream of fixed-Huffman blocks, as a buffer."
  [src]
  (def n (length src))
  (def out (buffer/new (+ 64 (brshift n 1))))
  (var acc 0)
  (var cnt 0)
  (def hbits 15)
  (def hsize (blshift 1 hbits))
  (def hmask (- hsize 1))
  (def wsize 32768)
  (def wmask (- wsize 1))
  (def head (array/new-filled hsize -1))
  (def prev (array/new-filled wsize -1))
  (def max-chain 8)
  (def good-len 32)
  # One block of the whole input: BFINAL 1, BTYPE 01.
  (set acc 3) (set cnt 3)
  (var i 0)
  (defn insert [p]
    (def h (band (bxor (blshift (get src p) 10) (blshift (get src (+ p 1)) 5) (get src (+ p 2))) hmask))
    (put prev (band p wmask) (get head h))
    (put head h p))
  (while (< i n)
    (var best-len 0)
    (var best-dist 0)
    (when (< (+ i 2) n)
      (def h (band (bxor (blshift (get src i) 10) (blshift (get src (+ i 1)) 5) (get src (+ i 2))) hmask))
      (var cand (get head h))
      (var chain max-chain)
      (def maxlen (min 258 (- n i)))
      (def limit (- i wsize))
      (while (and (>= cand 0) (> cand limit) (pos? chain))
        # Check the byte past the best so far first: most candidates fail there.
        (when (= (get src (+ cand best-len)) (get src (+ i best-len)))
          (var l 0)
          (while (and (< l maxlen) (= (get src (+ cand l)) (get src (+ i l)))) (++ l))
          (when (> l best-len)
            (set best-len l)
            (set best-dist (- i cand))
            (when (>= l maxlen) (set chain 0))
            (when (>= l good-len) (set chain (min chain 4)))))
        (set cand (get prev (band cand wmask)))
        (-- chain))
      (put prev (band i wmask) (get head h))
      (put head h i))
    (if (>= best-len 3)
      (do
        (def ls (len-sym best-len))
        (set acc (bor acc (blshift (fixed-ll-code ls) cnt)))
        (+= cnt (fixed-ll-len ls))
        (def xb (len-xbits best-len))
        (when (pos? xb)
          (set acc (bor acc (blshift (len-xval best-len) cnt)))
          (+= cnt xb))
        (while (>= cnt 8) (buffer/push-byte out (band acc 255)) (set acc (brushift acc 8)) (-= cnt 8))
        (def ds (if (<= best-dist 256) (dist-sym-small best-dist) (dist-sym-large (brshift (- best-dist 1) 7))))
        (set acc (bor acc (blshift (fixed-d-code ds) cnt)))
        (+= cnt 5)
        (def dx (dist-extra ds))
        (when (pos? dx)
          (while (>= cnt 8) (buffer/push-byte out (band acc 255)) (set acc (brushift acc 8)) (-= cnt 8))
          (set acc (bor acc (blshift (- best-dist (dist-base ds)) cnt)))
          (+= cnt dx))
        # The matched bytes join the hash chains, so later matches find them.
        (def stop (min (+ i best-len) (- n 2)))
        (var j (+ i 1))
        (while (< j stop) (insert j) (++ j))
        (+= i best-len))
      (do
        (def b (get src i))
        (set acc (bor acc (blshift (fixed-ll-code b) cnt)))
        (+= cnt (fixed-ll-len b))
        (++ i)))
    (while (>= cnt 8) (buffer/push-byte out (band acc 255)) (set acc (brushift acc 8)) (-= cnt 8)))
  # End of block, then the last bits padded out to a byte.
  (set acc (bor acc (blshift (fixed-ll-code 256) cnt)))
  (+= cnt 7)
  (while (> cnt 0) (buffer/push-byte out (band acc 255)) (set acc (brushift acc 8)) (-= cnt 8))
  out)

(defn deflate
  "SRC as a zlib stream: header, fixed-Huffman DEFLATE, Adler-32."
  [src]
  (def out @"\x78\x01")
  (buffer/push out (deflate-raw src))
  (def a (adler32 src))
  (buffer/push-byte out (% (div a 16777216) 256) (% (div a 65536) 256) (% (div a 256) 256) (% a 256))
  out)

# ------------------------------------------------------- deflate, packed

# What the build packs its cargo with (a shipped cell's files, a packed
# module): unpacked once, so it is worth a harder match and codes fitted to
# the bytes -- LZ77 with longer chains and a lazy step, coded in blocks of
# dynamic Huffman codes.  `deflate`, above, stays what salza2 writes.

(defn- huffman-lengths
  "Huffman code lengths for FREQS (0 for an unused symbol), none longer than
  LIMIT."
  [freqs limit]
  (var fs (array/slice freqs))
  (var result nil)
  (while (nil? result)
    (def lens (array/new-filled (length fs) 0))
    (def used (seq [i :range [0 (length fs)] :when (pos? (fs i))] i))
    (cond
      (empty? used) (set result lens)
      (= 1 (length used)) (do (put lens (used 0) 1) (set result lens))
      (do
        # Nodes: [weight symbols]; merge the two lightest until one is left.
        (var nodes (seq [s :in used] [(fs s) @[s]]))
        (while (> (length nodes) 1)
          (sort-by |($ 0) nodes)
          (def [wa sa] (nodes 0))
          (def [wb sb] (nodes 1))
          (each s sa (put lens s (inc (lens s))))
          (each s sb (put lens s (inc (lens s))))
          (set nodes (array/concat @[[(+ wa wb) (array/concat (array/slice sa) sb)]] (array/slice nodes 2))))
        (if (<= (max ;lens) limit)
          (set result lens)
          (set fs (map |(if (pos? $) (max 1 (brshift $ 1)) 0) fs))))))
  result)

(defn- canonical-codes
  "LSB-first codes for code LENGTHS, as DEFLATE assigns them."
  [lengths]
  (def counts (array/new-filled 16 0))
  (each l lengths (when (pos? l) (put counts l (+ 1 (counts l)))))
  (def next (array/new-filled 16 0))
  (var code 0)
  (for bits 1 16
    (set code (blshift (+ code (counts (- bits 1))) 1))
    (put next bits code))
  (seq [l :in lengths]
    (if (pos? l)
      (let [c (next l)] (put next l (+ c 1)) (reverse-bits c l))
      0)))

(defn- run-lengths
  "LENS as code-length symbols: [symbol extra-value] pairs, runs folded
  into 16, 17 and 18."
  [lens]
  (def out @[])
  (var i 0)
  (def n (length lens))
  (while (< i n)
    (def l (lens i))
    (var run 1)
    (while (and (< (+ i run) n) (= l (lens (+ i run)))) (++ run))
    (if (zero? l)
      (do
        (var left run)
        (while (>= left 11) (def k (min left 138)) (array/push out [18 (- k 11)]) (-= left k))
        (when (>= left 3) (array/push out [17 (- left 3)]) (set left 0))
        (repeat left (array/push out [0 0])))
      (do
        (array/push out [l 0])
        (var left (dec run))
        (while (>= left 3) (def k (min left 6)) (array/push out [16 (- k 3)]) (-= left k))
        (repeat left (array/push out [l 0]))))
    (+= i run))
  out)

(defn deflate-packed
  "SRC as a zlib stream (`inflate` reads it back): LZ77 matched harder than
  `deflate`'s, in dynamic-Huffman blocks."
  [src]
  (def n (length src))
  (def out (buffer/new (+ 64 (brshift n 1))))
  (buffer/push out "\x78\xda")
  (var acc 0)
  (var cnt 0)
  (defn put-bits [v k]
    (set acc (bor acc (blshift v cnt)))
    (+= cnt k)
    (while (>= cnt 8) (buffer/push-byte out (band acc 255)) (set acc (brushift acc 8)) (-= cnt 8)))
  # LZ77 tokens: (lit-or-len, dist), dist 0 for a literal.
  (def hbits 15)
  (def hmask (- (blshift 1 hbits) 1))
  (def wsize 32768)
  (def wmask (- wsize 1))
  (def head (array/new-filled (blshift 1 hbits) -1))
  (def prev (array/new-filled wsize -1))
  (def max-chain 48)
  (defn hash-at [p] (band (bxor (blshift (get src p) 10) (blshift (get src (+ p 1)) 5) (get src (+ p 2))) hmask))
  (defn insert [p]
    (when (< (+ p 2) n)
      (def h (hash-at p))
      (put prev (band p wmask) (get head h))
      (put head h p)))
  (var best-len 0)
  (var best-dist 0)
  (defn find [i]
    (set best-len 0) (set best-dist 0)
    (when (< (+ i 2) n)
      (var cand (get head (hash-at i)))
      (var chain max-chain)
      (def maxlen (min 258 (- n i)))
      (def limit (- i wsize))
      (while (and (>= cand 0) (> cand limit) (pos? chain))
        (when (= (get src (+ cand best-len)) (get src (+ i best-len)))
          (var l 0)
          (while (and (< l maxlen) (= (get src (+ cand l)) (get src (+ i l)))) (++ l))
          (when (> l best-len)
            (set best-len l)
            (set best-dist (- i cand))
            (when (>= l maxlen) (set chain 0))))
        (set cand (get prev (band cand wmask)))
        (-- chain))))
  (def block-tokens 49152)
  (var i 0)
  (var final false)
  (while (not final)
    (def lits @[])
    (def dists @[])
    (while (and (< i n) (< (length lits) block-tokens))
      (find i)
      (def l best-len)
      (def d best-dist)
      (if (and (>= l 3) (< l 32) (< (+ i 1) n)
               (do (find (+ i 1)) (> best-len l)))
        (do (array/push lits (get src i)) (array/push dists 0) (insert i) (++ i))
        (if (>= l 3)
          (do (array/push lits l) (array/push dists d)
            (for j i (+ i l) (insert j))
            (+= i l))
          (do (array/push lits (get src i)) (array/push dists 0) (insert i) (++ i)))))
    (set final (>= i n))
    # The block's codes, fitted to its symbols.
    (def lf (array/new-filled 286 0))
    (def df (array/new-filled 30 0))
    (put lf 256 1)
    (for t 0 (length lits)
      (if (zero? (dists t))
        (put lf (lits t) (inc (lf (lits t))))
        (let [ls (len-sym (lits t)) d (dists t)
              ds (if (<= d 256) (dist-sym-small d) (dist-sym-large (brshift (- d 1) 7)))]
          (put lf ls (inc (lf ls)))
          (put df ds (inc (df ds))))))
    (when (zero? (sum df)) (put df 0 1))
    (def ll (huffman-lengths lf 15))
    (def dl (huffman-lengths df 15))
    (def lc (canonical-codes ll))
    (def dc (canonical-codes dl))
    (var hlit 286) (while (and (> hlit 257) (zero? (ll (dec hlit)))) (-- hlit))
    (var hdist 30) (while (and (> hdist 1) (zero? (dl (dec hdist)))) (-- hdist))
    (def runs (run-lengths [;(slice ll 0 hlit) ;(slice dl 0 hdist)]))
    (def cf (array/new-filled 19 0))
    (each [s] runs (put cf s (inc (cf s))))
    (def cl (huffman-lengths cf 7))
    (def cc (canonical-codes cl))
    (var hclen 19) (while (and (> hclen 4) (zero? (cl (order (dec hclen))))) (-- hclen))
    (put-bits (if final 1 0) 1)
    (put-bits 2 2)
    (put-bits (- hlit 257) 5)
    (put-bits (- hdist 1) 5)
    (put-bits (- hclen 4) 4)
    (for k 0 hclen (put-bits (cl (order k)) 3))
    (each [s x] runs
      (put-bits (cc s) (cl s))
      (case s 16 (put-bits x 2) 17 (put-bits x 3) 18 (put-bits x 7)))
    (for t 0 (length lits)
      (def v (lits t))
      (def d (dists t))
      (if (zero? d)
        (put-bits (lc v) (ll v))
        (do
          (def ls (len-sym v))
          (put-bits (lc ls) (ll ls))
          (def xb (len-xbits v))
          (when (pos? xb) (put-bits (len-xval v) xb))
          (def ds (if (<= d 256) (dist-sym-small d) (dist-sym-large (brshift (- d 1) 7))))
          (put-bits (dc ds) (dl ds))
          (def dx (dist-extra ds))
          (when (pos? dx) (put-bits (- d (dist-base ds)) dx)))))
    (put-bits (lc 256) (ll 256)))
  (when (pos? cnt) (buffer/push-byte out (band acc 255)))
  (def a (adler32 src))
  (buffer/push-byte out (% (div a 16777216) 256) (% (div a 65536) 256) (% (div a 256) 256) (% a 256))
  out)
