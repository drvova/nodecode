# hints.janet -- a key-hint bar: key caps and what they do, as many as fit.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  A hint is a pair
# [KEY WORD]: the cap (" esc ") and the word after it (" close").  A hint
# line written as text ("esc close  ↑↓ navigate") splits into units at its
# two-space runs.  Hints are shed from the end, whole, when the row is too
# narrow (an esc key, the way out, kept); a flash (a line said for a while: "Saved") stands flush right.
#
#   (units hint cap?)          HINT's runs: [KEY WORDS] for a run led by a
#                              word CAP? accepts, the run's text otherwise
#   (fit units room sep)       unit segment lists two columns apart (SEP the
#                              segment between), as many as ROOM holds
#   (paint c row from to keys &named flash cap-ink word-ink flash-ink on-key)
#                              caps and words onto a canvas row

(import ./text)
(import ./canvas)

(defn units
  "HINT's two-space runs as units: [KEY WORDS] for a run whose first word
  CAP? accepts, the run itself otherwise."
  [hint cap?]
  (seq [run :in (filter |(pos? (length $)) (map string/trim (string/split "  " (string/trim (or hint "")))))]
    (def sp (string/find " " run))
    (if (and sp (cap? (string/slice run 0 sp)))
      [(string/slice run 0 sp) (string/slice run (inc sp))]
      run)))

(defn fit
  "UNITS (each a list of segments) two columns apart, SEP the segment between
  them, as many from the first as ROOM columns hold; the first always."
  [units room sep]
  (def out @[])
  (var used 0)
  (var stop false)
  (each unit units
    (unless stop
      (def w (+ (text/segs-width unit) (if (empty? out) 0 2)))
      (if (and (not (empty? out)) (> (+ used w) room))
        (set stop true)
        (do (unless (empty? out) (array/push out sep))
          (array/concat out unit)
          (+= used w)))))
  out)

(defn paint
  "KEYS, [KEY WORD] pairs, on ROW of canvas C from column FROM: each a cap \" KEY \"
  in CAP-INK and \" WORD\" in WORD-INK, two columns apart, as many whole as
  fit before TO -- shed from the end, but an esc key, the way out, kept
  wherever it stands -- and FLASH [text ink] flush against TO.  ON-KEY (fn
  [key start end]) hears where each cap and word was drawn."
  [c row from to keys &named flash cap-ink word-ink flash-ink on-key]
  (def flash-text (and flash (flash 0)))
  (def room (- to from (if flash-text (+ 2 (text/display-width flash-text)) 0)))
  (defn width [[key word]] (+ (text/display-width key) 3 (text/display-width word)))
  (def out (find-index |(= "esc" ($ 0)) keys))
  # The way out's room is held first; the rest take what is left, in order.
  (var used (if out (width (keys out)) 0))
  (def kept @{})
  (when (and out (<= used room)) (put kept out true))
  (unless (kept out) (set used 0))
  (var stop false)
  (eachp [i k] keys
    (unless (or stop (= i out))
      (def w (+ (width k) (if (pos? used) 2 0)))
      (if (> (+ used w) room)
        (set stop true)
        (do (put kept i true) (+= used w)))))
  (var at from)
  (var first true)
  (eachp [i [key word]] keys
    (when (kept i)
      (unless first (+= at 2))
      (set first false)
      (def start at)
      (set at (canvas/write c at row (string " " key " ") cap-ink))
      (set at (canvas/write c at row (string " " word) word-ink))
      (when on-key (on-key key start at))))
  (when (and flash-text (<= from (- to (text/display-width flash-text))))
    (canvas/write c (- to (text/display-width flash-text)) row flash-text (or flash-ink (get flash 1))))
  c)
