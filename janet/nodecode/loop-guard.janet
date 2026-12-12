# loop-guard.janet -- a model repeating itself is a failed attempt, not an
# answer.
#
# SPDX-License-Identifier: MIT
#
# Some models fall into a degenerate loop mid-generation: Gemini, DeepSeek
# and Grok re-emit one paragraph with cosmetic drift until the output budget
# is gone, and a model can stutter one exact passage back to back. The idle
# watchdog never fires -- the stream is lively -- so without a guard the
# round streams the loop to the output limit and records it as the answer.
#
# The guard reads what one attempt streams (provider/complete wraps the
# attempt's deltas) and on a loop fails the attempt with a provider-contract
# failure: the retry ladder re-runs it on the stream budget, the loop is
# sealed as a voided attempt and never reaches history, and a spent budget
# hands the round to the failover chain.
#
# Three shapes, each a port of oh-my-pi's thinking-loop guard
# (packages/ai/src/utils/thinking-loop.ts at 18.14.2,
# https://github.com/can1357/oh-my-pi, MIT, Copyright (c)
# 2025 Mario Zechner, 2025-2026 Can Bölük, 2026 Stencil Labs, Inc.), by
# way of upstream's src/engine/loop-guard.lisp, thresholds unchanged:
#   1. an exact cycle at the end of the stream -- one unit repeated back to
#      back -- on every guarded model;
#   2. near-duplicate paragraphs, word-trigram Jaccard over the recent ones;
#   3. a stall: paragraphs that reshuffle recent wording and name nothing
#      new (no new path, identifier or code span).
# 2 and 3 judge prose only, and run at the semantic level alone.
#
# The level is the model's family's: off for Claude, semantic for Gemini,
# DeepSeek and Grok, exact for every other model. The family is the one
# the models.dev catalog files the model under, else the one its id spells.
# providers.<id>.loop_guard ("off", "exact", "semantic", or false)
# outranks the family.
#
# Lengths count characters (UTF-8 code points), as upstream's do. Letters
# beyond ASCII are told apart from symbols by code-point range, an
# approximation of the Unicode letter class upstream's alpha-char-p reads.

(import ./catalog)
(import ./registry)

# --------------------------------------------- thresholds: oh-my-pi's, unchanged

(def tail-window "Characters of the stream's tail the exact-cycle check scans." 4096)
(def max-unit "The longest exact cycle considered, in characters." 1024)
(def check-stride "New characters between exact scans." 128)
(def short-unit "A cycle this short needs four repeats; a longer one, three." 60)
(def short-repeated-chars "What a short one-line cycle must cover." 180)
(def long-repeated-chars "What a long cycle, or one spanning a line break, must cover." 1024)
(def segment-cap "A paragraph with no blank line is cut here." 700)
(def segment-floor "Normalized characters below which a paragraph is not judged." 60)
(def segment-window "Recent paragraphs a new one is compared against." 16)
(def segment-similarity "Jaccard at or above which paragraphs are near-duplicates, as [num den]." [4 5])
(def segment-warmup "Paragraphs judged before either paragraph check may fire." 8)
(def segment-cluster "Near-duplicates (the new one among them) that make a loop." 4)
(def novelty-window "Recent paragraphs whose pooled words are the novelty baseline." 8)
(def novelty-floor "Novelty at or below which a paragraph recycles recent wording, as [num den]." [1 5])
(def stall-run "Recycling paragraphs in a row, none naming anything new, that make a loop." 8)

# ---------------------------------------------------------------- characters

(defn- codepoints
  "S's UTF-8 code points, an array; a stray byte stands for itself."
  [s]
  (def out @[])
  (def n (length s))
  (var i 0)
  (while (< i n)
    (def b (s i))
    (def [len init] (cond (< b 0x80) [1 b] (= 0xC0 (band b 0xE0)) [2 (band b 0x1F)]
                          (= 0xE0 (band b 0xF0)) [3 (band b 0x0F)] (= 0xF0 (band b 0xF8)) [4 (band b 0x07)]
                          [1 b]))
    (if (or (= len 1) (> (+ i len) n))
      (do (array/push out b) (++ i))
      (do
        (var cp init)
        (for k 1 len (set cp (bor (blshift cp 6) (band (s (+ i k)) 0x3F))))
        (array/push out cp)
        (+= i len))))
  out)

(defn- char-count [s] (count |(not= 0x80 (band $ 0xC0)) s))

(defn- byte-offset
  "The byte index of S's Nth character, or S's length."
  [s n]
  (var seen 0)
  (var i 0)
  (while (and (< i (length s)) (< seen n))
    (++ i)
    (while (and (< i (length s)) (= 0x80 (band (s i) 0xC0))) (++ i))
    (++ seen))
  i)

(defn- pictographic? [c]
  (or (<= 0x1F000 c 0x1FAFF) (<= 0x1FC00 c 0x1FFFD) (<= 0x2600 c 0x27BF)
      (<= 0x2194 c 0x2199) (<= 0x23E9 c 0x23F3) (<= 0x23F8 c 0x23FA)
      (<= 0x25FB c 0x25FE) (<= 0x2B05 c 0x2B07)
      (truthy? (index-of c [0xA9 0xAE 0x203C 0x2049 0x2122 0x2139 0x21A9 0x21AA 0x231A 0x231B
                            0x2328 0x23CF 0x24C2 0x25AA 0x25AB 0x25B6 0x25C0 0x2934 0x2935
                            0x2B1B 0x2B1C 0x2B50 0x2B55 0x3030 0x303D 0x3297 0x3299]))))

(defn- letter? [c]
  (or (<= 65 c 90) (<= 97 c 122)
      (and (>= c 0xC0) (not= c 0xD7) (not= c 0xF7)
           (not (<= 0x2000 c 0x2BFF)) (not (<= 0x3000 c 0x303F))
           (not (<= 0xFE00 c 0xFE0F)) (not (<= 0xFF00 c 0xFF20))
           (not (pictographic? c)))))

(defn- digit? [c] (<= 48 c 57))
(defn- blank? [c] (truthy? (index-of c [32 9 10 13 12 0xA0])))

# ------------------------------------------------------------- exact cycles

(defn exact-suffix-cycle
  "The exact cycle TEXT (a string or an array of code points) ends in, as
  [unit-length count], or nil. A unit holding a letter or an emoji counts
  at the short or long floor; one holding neither only past a kilobyte; one
  of digits and whitespace alone never."
  [text]
  # A Z-array over TEXT reversed (indexed from the end) holds every suffix
  # period in one linear pass: Z[i] is how far TEXT's end agrees with itself
  # shifted by I, so a unit of length I repeats 1 + Z[i]/I times.
  (def t (if (bytes? text) (codepoints text) text))
  (def n (length t))
  (when (>= n short-repeated-chars)
    (def last-i (dec n))
    (def mu (min max-unit (math/floor (/ n 3))))
    (def z (array/new-filled (inc mu) 0))
    (var left 0)
    (var right 0)
    (for i 1 (inc mu)
      (var zi (if (<= i right) (min (inc (- right i)) (z (- i left))) 0))
      (while (and (< (+ i zi) n) (= (t (- last-i zi)) (t (- last-i i zi))))
        (++ zi))
      (put z i zi)
      (when (> (+ i zi -1) right)
        (set left i)
        (set right (+ i zi -1))))
    (var found nil)
    (var len 2)
    (while (and (nil? found) (<= len mu))
      (def repeats (inc (math/floor (/ (z len) len))))
      (when (>= repeats (if (<= len short-unit) 4 3))
        (def unit (array/slice t (- n len)))
        (cond
          (some |(or (letter? $) (pictographic? $)) unit)
          (when (>= (* len repeats)
                    (if (and (<= len short-unit) (not (index-of 10 unit)))
                      short-repeated-chars long-repeated-chars))
            (set found [len repeats]))
          (all |(or (digit? $) (blank? $)) unit) nil
          (>= (* len repeats) long-repeated-chars) (set found [len repeats])))
      (++ len))
    found))

(defn- exact-cycle-detail [t]
  (when-let [[len n] (exact-suffix-cycle t)]
    (string "repeated one " len "-character passage " n " times back to back")))

# ------------------------------------------------ what a paragraph is, read

(defn- strip-indent [line]
  (var i 0)
  (while (and (< i (length line)) (index-of (line i) [32 9])) (++ i))
  (string/slice line i))

(defn- rtrim-st [line]
  (var j (length line))
  (while (and (> j 0) (index-of (line (dec j)) [32 9])) (-- j))
  (string/slice line 0 j))

(defn- list-item? [s]
  # (?:[-*+]|\d+[.)])[ \t] at the start of S
  (cond
    (and (>= (length s) 2) (index-of (s 0) [45 42 43]) (index-of (s 1) [32 9])) true
    (let [k (do (var k 0) (while (and (< k (length s)) (digit? (s k))) (++ k)) k)]
      (and (> k 0) (< (inc k) (length s)) (index-of (s k) [46 41]) (index-of (s (inc k)) [32 9])))))

(defn- code-line?
  "A whole line shaped like code: a fence, an indented line that is not a
  list item, or one ending in a block, statement or markup delimiter."
  [line]
  (def body (strip-indent line))
  (def tail (rtrim-st line))
  (or (string/has-prefix? "```" body)
      (and (or (string/has-prefix? "  " line) (string/has-prefix? "\t" line))
           (not (list-item? body)))
      (and (> (length tail) 0) (truthy? (index-of (last tail) (string/bytes "{}[](;,>"))))))

(defn- heading-line? [line]
  (def body (strip-indent line))
  (var k 0)
  (while (and (< k (length body)) (= 35 (body k))) (++ k))
  (and (<= 1 k 6) (< k (length body)) (truthy? (index-of (body k) [32 9]))))

(defn- title-line? [line]
  (def body (rtrim-st (strip-indent line)))
  (and (>= (length body) 5) (string/has-prefix? "**" body) (string/has-suffix? "**" body)))

(defn- strip-lines
  "RAW with every code, heading and title line emptied."
  [raw]
  (string/join (map |(if (or (code-line? $) (heading-line? $) (title-line? $)) "" $)
                    (string/split "\n" raw)) "\n"))

(defn- paragraph-break
  "Where the first blank line in S is, as [start end], or nil."
  [s]
  (var found nil)
  (var i 0)
  (def n (length s))
  (while (and (nil? found) (< i n))
    (when (= 10 (s i))
      (var j (inc i))
      (var lastnl nil)
      (while (and (< j n) (index-of (s j) [32 9 10 13 12 11]))
        (when (= 10 (s j)) (set lastnl j))
        (++ j))
      (when lastnl (set found [i (inc lastnl)])))
    (++ i))
  found)

(defn- word-byte? [b] (or (digit? b) (<= 65 b 90) (<= 97 b 122) (= b 95) (>= b 0x80)))
(defn- lower? [b] (<= 97 b 122))
(defn- upper? [b] (<= 65 b 90))

(defn- anchors-in
  "The concrete references S names: a code span, a file name or dotted
  member, a path of three parts or more, a snake, camel or Pascal
  identifier, scanned left to right as one alternation."
  [s]
  (def n (length s))
  (defn at-boundary? [i] (or (= i 0) (not (word-byte? (s (dec i))))))
  (defn run-end [i pred] (var j i) (while (and (< j n) (pred (s j))) (++ j)) j)
  (defn code-span [i]
    (when (= 96 (s i))
      (def j (run-end (inc i) |(not= 96 $)))
      (when (and (> j (inc i)) (< j n)) (inc j))))
  (defn dotted [i]
    (when (at-boundary? i)
      (def j (run-end i word-byte?))
      (when (and (>= (- j i) 2) (< (inc j) n) (= 46 (s j))
                 (let [c (s (inc j))] (or (lower? c) (upper? c))))
        (def k (run-end (+ j 2) word-byte?))
        (when (<= (- k (+ j 2)) 4) k))))
  (defn path [i]
    (def seg? |(or (word-byte? $) (= 45 $)))
    (def j (run-end i seg?))
    (when (> j i)
      (var end j)
      (var segs 0)
      (while (and (< end n) (= 47 (s end)) (> (run-end (inc end) seg?) (inc end)))
        (set end (run-end (inc end) seg?))
        (++ segs))
      (when (>= segs 2) end)))
  (defn word-run [i] (when (and (at-boundary? i) (< i n) (word-byte? (s i))) (run-end i word-byte?)))
  (defn snake [i]
    (when-let [j (word-run i)]
      (when (some |(= 95 (s $)) (range (inc i) (dec j))) j)))
  (defn camel [i]
    (when-let [j (word-run i)]
      (def k (run-end i lower?))
      (when (and (> k i) (< k j) (upper? (s k))) j)))
  (defn pascal [i]
    (when-let [j (word-run i)]
      (when (upper? (s i))
        (def k (run-end (inc i) lower?))
        (when (and (> k (inc i)) (< k j) (upper? (s k))) j))))
  (def out @[])
  (var i 0)
  (while (< i n)
    (def end (or (code-span i) (dotted i) (path i) (snake i) (camel i) (pascal i)))
    (if end
      (do (array/push out (string/slice s i end)) (set i (max end (inc i))))
      (++ i)))
  out)

(defn normalize-segment
  "SEGMENT as lowercase words of letters and digits, one space apart, the
  words that are only digits dropped."
  [segment]
  (def mapped (string/join (map |(if (or (lower? $) (digit? $)) (string/from-bytes $) " ")
                                (string/bytes (string/ascii-lower segment))) ""))
  (string/join (filter |(some lower? $) (string/split " " mapped)) " "))

(defn- word-set [words] (tabseq [w :in words] w true))

(defn- trigram-set [normalized]
  (def words (if (empty? normalized) @[] (string/split " " normalized)))
  (if (< (length words) 3)
    (word-set (if (empty? words) [] [normalized]))
    (word-set (seq [i :range [0 (- (length words) 2)]]
                (string (words i) " " (words (+ i 1)) " " (words (+ i 2)))))))

(defn- jaccard-at-least?
  "Whether the Jaccard similarity of sets A and B is at least [NUM DEN]."
  [a b [num den]]
  (def na (length a))
  (def nb (length b))
  (if (or (zero? na) (zero? nb)) false
    (let [[small big] (if (< na nb) [a b] [b a])
          shared (count |(big $) (keys small))]
      (>= (* den shared) (* num (- (+ na nb) shared))))))

# ------------------------------------------------ the detector: one per stream

(defn make-detector
  "What one stream of text has said so far, as the loop checks need it."
  [semantic]
  @{:semantic semantic :tail @[] :unscanned 0
    :pending "" :trigrams @[] :words @[] :anchors @[] :judged 0 :stall 0})

(defn- remember [list item limit]
  (array/push list item)
  (when (> (length list) limit) (array/remove list 0)))

(defn- judge-segment
  "Fold RAW, one paragraph, into D's recent ones: the loop it completes, in
  words, or nil."
  [d raw]
  (def segment (strip-lines raw))
  (def normalized (normalize-segment segment))
  (when (>= (length normalized) segment-floor)
    (def trigrams (trigram-set normalized))
    # near-duplicates: the same paragraph with cosmetic drift
    (def cluster (inc (count |(jaccard-at-least? trigrams $ segment-similarity) (d :trigrams))))
    # a stall: recent wording reshuffled, nothing new named
    (def words (word-set (string/split " " normalized)))
    (def unseen (count (fn [w] (not (some |($ w) (d :words)))) (keys words)))
    (def recycling (if (empty? (d :words)) false
                     (<= (* (novelty-floor 1) unseen) (* (novelty-floor 0) (length words)))))
    (def anchors (word-set (map |(string/ascii-lower (string/replace-all "`" "" $)) (anchors-in segment))))
    (def new-anchor (some (fn [a] (not (some |($ a) (d :anchors)))) (keys anchors)))
    (put d :stall (if (and recycling (not new-anchor)) (inc (d :stall)) 0))
    (remember (d :trigrams) trigrams segment-window)
    (remember (d :words) words novelty-window)
    (remember (d :anchors) anchors novelty-window)
    (put d :judged (inc (d :judged)))
    (when (>= (d :judged) segment-warmup)
      (cond
        (>= cluster segment-cluster)
        (string "wrote " cluster " near-identical paragraphs within its last " segment-window)
        (>= (d :stall) stall-run)
        (string "wrote " (d :stall) " paragraphs in a row that only reshuffle its recent wording")))))

(defn- judge-paragraphs
  "Judge TEXT, one paragraph, in pieces of at most segment-cap characters."
  [d text]
  (var hit nil)
  (var rest text)
  (while (and (nil? hit) (not (empty? rest)))
    (def cut (byte-offset rest segment-cap))
    (set hit (judge-segment d (string/slice rest 0 cut)))
    (set rest (string/slice rest cut)))
  hit)

(defn detector-push
  "Feed DELTA, the next streamed text, to D: the loop it completes, in
  words, or nil."
  [d delta]
  (unless (empty? delta)
    (def cps (codepoints delta))
    (def tail (d :tail))
    (array/concat tail cps)
    (when (> (length tail) tail-window)
      (array/remove tail 0 (- (length tail) tail-window)))
    (var hit nil)
    # at a bounded cadence: a scan per token-sized delta would be quadratic
    (put d :unscanned (+ (d :unscanned) (length cps)))
    (when (or (>= (d :unscanned) check-stride) (>= (length cps) check-stride))
      (put d :unscanned 0)
      (set hit (exact-cycle-detail tail)))
    (when (and (nil? hit) (d :semantic))
      (put d :pending (string (d :pending) delta))
      (var going true)
      (while (and going (nil? hit))
        (def pending (d :pending))
        (def paragraph
          (if-let [[start end] (paragraph-break pending)]
            (do (put d :pending (string/slice pending end)) (string/slice pending 0 start))
            (when (> (char-count pending) segment-cap)
              (def cut (byte-offset pending segment-cap))
              (put d :pending (string/slice pending cut))
              (string/slice pending 0 cut))))
        (if paragraph
          (set hit (judge-paragraphs d paragraph))
          (set going false))))
    hit))

(defn detector-flush
  "Judge what D still holds at the end of its stream: the exact check once
  more, and the last paragraph. The loop, in words, or nil."
  [d]
  (or (exact-cycle-detail (d :tail))
      (when (and (d :semantic) (not (empty? (d :pending))))
        (def rest (d :pending))
        (put d :pending "")
        (judge-paragraphs d rest))))

# ------------------------------------------------ the level a model is guarded at

(defn- family-level [name]
  (def name (string/ascii-lower (or name "")))
  (cond (string/find "claude" name) :off
        (some |(string/find $ name) ["gemini" "deepseek" "grok"]) :semantic))

(defn configured-level
  "The level a providers.<id> SPEC sets in its loop_guard: \"off\" (or
  \"none\", \"false\", or JSON false), \"exact\", \"semantic\" -- or nil."
  [spec]
  (def setting (when (dictionary? spec) (get spec "loop_guard")))
  (cond
    (string? setting)
    (case (string/ascii-lower (string/trim setting))
      "off" :off "none" :off "false" :off "exact" :exact "semantic" :semantic nil)
    (= false setting) :off))

(registry/defl loop-guard-level
  "How much of the loop guard watches MODEL's attempts: :off, :exact or
  :semantic. LEVEL (providers.<id>.loop_guard) outranks the family the
  catalog files MODEL under for PROVIDER, which outranks the id's own."
  [model &opt level provider]
  (or level
      (family-level (catalog/family model provider))
      (family-level model)
      :exact))

# --------------------------------------------------- the guard: one per attempt

(defn make-guard
  "A fresh guard, its reasoning and answer detectors at SEMANTIC."
  [semantic]
  # Reasoning is watched until the answer's text starts; text is watched
  # until a tool call opens (what follows is arguments).
  @{:reasoning (make-detector semantic) :text (make-detector semantic)
    :reasoning-p true :answering false :text-p true})

(defn attempt-guard
  "The loop guard for an attempt on target T, or nil when its model is not
  guarded."
  [t]
  (def level (loop-guard-level (t "model") (configured-level (t "spec")) (t "provider")))
  (unless (= level :off) (make-guard (= level :semantic))))

(defn loop-error
  "The provider-contract failure a loop fails its attempt with."
  [detail]
  {:provider-error (string "the model looped: " detail) :retryable true :scope :contract :loop true})

(defn- said [whose hit] (when hit (string "its " whose " " hit)))

(defn observe
  "Feed G a provider delta {\"kind\" ...}; raise the loop error when what the
  attempt streamed has started to loop. Kind :finish ends the attempt."
  [g delta]
  (def kind (if (= delta :finish) :finish (delta "kind")))
  (def detail
    (case kind
      "thinking"
      (unless (g :answering)
        (put g :reasoning-p true)
        (said "reasoning" (detector-push (g :reasoning) (or (delta "text") ""))))
      "text"
      (let [text (or (delta "text") "")]
        # The answer's first text ends the reasoning: what it held is judged
        # whole, as the reasoning-end part upstream's lanes emit does.
        (or (when (and (not (empty? text)) (g :reasoning-p) (not (g :answering)))
              (put g :reasoning-p false)
              (put g :answering true)
              (said "reasoning" (detector-flush (g :reasoning))))
            (do (unless (empty? text) (put g :reasoning-p false) (put g :answering true))
              (when (g :text-p) (said "answer" (detector-push (g :text) text))))))
      "tool_call" (do (put g :text-p false) nil)
      "tool_input" (do (put g :text-p false) nil)
      :finish
      (or (when (g :reasoning-p) (said "reasoning" (detector-flush (g :reasoning))))
          (when (g :text-p) (said "answer" (detector-flush (g :text)))))
      nil))
  (when (string? detail) (error (loop-error detail))))
