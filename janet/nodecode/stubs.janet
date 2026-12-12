# stubs.janet -- the texts that stand where the window let history go: the
# eviction stub for a run of evicted turns, a live turn's own, and a
# thinned tool result.
#
# SPDX-License-Identifier: MIT
#
# Upstream: engine/context.lisp's history-eviction-stub and its parts, and
# its thinned rounds.  The stub stands in for evicted turns -- one for each
# run of them -- and never summarizes: it is a projection of facts already
# in the log, byte-stable on every replay.  It names the seqs the evicted
# turns spanned, the definitions they recorded, the blocks each eviction
# cut, and one line per evicted snippet with its note -- a snippet's leading
# # comment -- so what the model concluded outlives the observation it
# concluded it from.  A slot (slot.janet): context.janet's replay resolves
# it the first time a session it folds has let something go.

(import ./activity)
(import ./context)

(defn stub-clip "TEXT cut to WIDTH characters with an ellipsis, or whole." [text width]
  (if (> (length text) width) (string (string/slice text 0 (dec width)) "…") text))

(defn recall-example
  "The recall a stub spells for the seqs strictly between AFTER and BEFORE."
  [after before]
  (string "(recall-log :match \"text\"" (if (pos? after) (string " :after " after) "") " :before " before ")"))

(defn- standing-clause
  "`LBL: ...' naming what ENTRIES -- [POSITION NAME DISPLAY] triples, oldest
  first -- left standing: the newest entry of each name wins, newest first,
  a tombstone (DISPLAY nil) as the newest entry drops the name, capped with
  +N more; nil when nothing stands."
  [lbl entries]
  (def seen @{})
  (def picked @[])
  (each [_ name display] (reverse entries)
    (unless (seen name)
      (put seen name true)
      (when display (array/push picked display))))
  (unless (empty? picked)
    (def shown (slice picked 0 (min 24 (length picked))))
    (string lbl ": " (string/join shown " · ")
            (if (> (length picked) (length shown)) (string " +" (- (length picked) (length shown)) " more") ""))))

(defn- notes-block
  "The block a stub carries for NOTES -- [POSITION LINE] entries, oldest
  first -- or nil: the newest context/eviction-stub-note-limit lines, the older ones
  disclosed with the recall that reaches them."
  [notes]
  (unless (empty? notes)
    (def shown (slice notes (max 0 (- (length notes) context/eviction-stub-note-limit))))
    (def earlier (- (length notes) (length shown)))
    (string "[the evicted snippets noted and judged, oldest first; (recall-entry seq) reads one whole"
            (if (pos? earlier) (string "; +" earlier " earlier: (recall-log :before " ((first shown) 0) ")") "")
            "]"
            (string/join (map |(string "\n " ($ 1)) shown)))))

(defn- blocks-block
  "The block list a stub carries for BLOCKS -- [START END TURNS EVICTIONS]
  per eviction, oldest first -- or nil when they are one block."
  [blocks]
  (when (> (length blocks) 1)
    (def blocks (if (<= (length blocks) context/eviction-stub-block-limit) blocks
                  (let [folded (slice blocks 0 (- (length blocks) context/eviction-stub-block-limit -1))]
                    [[((first folded) 0) ((last folded) 1) (sum (map |($ 2) folded)) (sum (map |($ 3) folded))]
                     ;(slice blocks (length folded))])))
    (def newest (last blocks))
    (string "[evicted in " (length blocks) " blocks, oldest first; a block's seqs aim a recall: "
            (recall-example (dec (newest 0)) (inc (newest 1))) "]"
            (string/join (seq [[a b n k] :in blocks]
                           (string "\n seq " a "–" b " · " n " turns" (if (> k 1) (string " · " k " evictions") "")))))))

(defn snippet-line
  "One stub line for the eval whose result is at POSITION and whose form is FORM."
  [position form]
  (def note (activity/snippet-note form))
  (stub-clip (string "seq " position (if note (string " · " note) "")) context/eviction-stub-line-width))

(defn evicted-runs
  "The runs of evicted turns among ORDER, the visible turns in their order,
  each @{:turns :start :end :defs :notes :blocks}: what one stub stands for.
  SPANS is turn -> [first last] seq, DEFS and NOTES each turn's [POSITION
  LINE] entries, BY-FACT turn -> the eviction fact that took it."
  [order evicted spans defs notes]
  (def runs @[])
  (var run nil)
  (each t order
    (if (evicted t)
      (do (unless run (set run @{:turns @[] :defs @[] :notes @[] :facts @[]}) (array/push runs run))
        (array/push (run :turns) t)
        (array/concat (run :defs) (get defs t @[]))
        (array/concat (run :notes) (get notes t @[]))
        (array/push (run :facts) (evicted t)))
      (set run nil)))
  (each r runs
    (put r :start (min ;(map |(get-in spans [$ 0] 0) (r :turns))))
    (put r :end (max ;(map |(get-in spans [$ 1] 0) (r :turns))))
    # A block per eviction fact: the turns it took, their span.
    (def blocks @[])
    (eachp [i t] (r :turns)
      (def fact ((r :facts) i))
      (if (and (not (empty? blocks)) (= fact (get (last blocks) 4)))
        (let [b (last blocks)] (put b 1 (get-in spans [t 1] 0)) (put b 2 (inc (b 2))))
        (array/push blocks @[(get-in spans [t 0] 0) (get-in spans [t 1] 0) 1 1 fact])))
    (put r :blocks (map |[($ 0) ($ 1) ($ 2) ($ 3)] blocks)))
  runs)

(defn history-stub-text
  "The stub text standing in for RUN, a run of evicted turns (evicted-runs);
  FIRST when nothing visible comes before it."
  [run first]
  (string "[history evicted: seq " (run :start) "–" (run :end) " · " (length (run :turns)) " turns"
          (if-let [d (standing-clause "defined" (run :defs))] (string " · " d) "")
          " · recall: " (recall-example (if first 0 (dec (run :start))) (inc (run :end))) "]"
          (if-let [b (blocks-block (run :blocks))] (string "\n" b) "")
          (if-let [n (notes-block (run :notes))] (string "\n" n) "")))

(defn- comma-number [n]
  (def s (string n))
  (def out @"")
  (eachp [i c] s
    (when (and (pos? i) (zero? (% (- (length s) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(defn thinned-result-text
  "What a thinned round keeps of TEXT, the tool result fact at POSITION: its
  head -- cut at a line end inside thinned-result-chars when one falls past
  the middle of it -- and the recall that reads the whole."
  [text position]
  (def limit context/thinned-result-chars)
  (def newline (last (string/find-all "\n" (string/slice text 0 (min limit (length text))))))
  (def end (if (and newline (> newline (div limit 2))) newline limit))
  (string (string/slice text 0 end) (if (= end newline) "" "…")
          "\n[thinned from " (comma-number (length text)) " characters; (recall-entry " position ") reads it whole]"))

(defn turn-stub-text [relief]
  (def start (relief "evicted-start-sequence"))
  (def end (relief "watermark"))
  (def rounds (relief "evicted-round-count"))
  (string "[turn history evicted: " rounds " round" (if (= 1 rounds) "" "s") " · seq " start "–" end
          " · recall: " (recall-example (dec start) (inc end)) "]"
          (if-let [n (notes-block (or (relief :notes) []))] (string "\n" n) "")))

