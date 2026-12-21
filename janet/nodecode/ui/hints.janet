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
#   (fit units room sep &named rank)
#                              unit segment lists two columns apart (SEP the
#                              segment between), as many as ROOM holds,
#                              those RANK puts first holding their room first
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

(defn- kept
  "Which items, WIDTHS columns each and two columns apart, ROOM holds: a
  table of their indices.  Lower RANKS hold their room first (ties in
  order); the first that does not fit sheds itself and every one after it,
  unless none is kept yet -- then it is passed over, or with ALWAYS kept."
  [widths ranks room always]
  (def out @{})
  (var used 0)
  (var stop false)
  (each i (sort (range (length widths)) |(if (= (ranks $0) (ranks $1)) (< $0 $1) (< (ranks $0) (ranks $1))))
    (unless stop
      (def w (+ (widths i) (if (empty? out) 0 2)))
      (cond (<= (+ used w) room) (do (put out i true) (+= used w))
            (and always (empty? out)) (do (put out i true) (+= used w))
            (not (empty? out)) (set stop true))))
  out)

(defn fit
  "UNITS (each a list of segments) two columns apart, SEP the segment between
  them, as many as ROOM columns hold, in their order; the first always.
  RANK (fn [unit] -> number) says which hold their room first, lower
  first (an esc key, the way out, before the rest); without it, from the
  first."
  [units room sep &named rank]
  (def keep (kept (map text/segs-width units) (map (or rank (fn [_] 0)) units) room true))
  (def out @[])
  (eachp [i unit] units
    (when (keep i)
      (unless (empty? out) (array/push out sep))
      (array/concat out unit)))
  out)

(defn paint
  "KEYS, [KEY WORD] pairs, on ROW of canvas C from column FROM: each a cap \" KEY \"
  in CAP-INK and \" WORD\" in WORD-INK, two columns apart, as many whole as
  fit before TO -- shed from the end, but an esc key, the way out, kept
  wherever it stands -- and FLASH [text ink] flush against TO, alone and
  cut with an … when it is wider than the row.  ON-KEY (fn
  [key start end]) hears where each cap and word was drawn."
  [c row from to keys &named flash cap-ink word-ink flash-ink on-key]
  # A flash wider than the row takes it alone, cut: never neither it nor the keys.
  (def flash-text (when-let [t (and flash (flash 0))] (text/clip t (- to from))))
  (def room (- to from (if flash-text (+ 2 (text/display-width flash-text)) 0)))
  (defn width [[key word]] (+ (text/display-width key) 3 (text/display-width word)))
  # The way out's room is held first; the rest take what is left, in order.
  (def shown (kept (map width keys) (map |(if (string/has-prefix? "esc" ($ 0)) 0 1) keys) room false))
  (var at from)
  (var first true)
  (eachp [i [key word]] keys
    (when (shown i)
      (unless first (+= at 2))
      (set first false)
      (def start at)
      (set at (canvas/write c at row (string " " key " ") cap-ink))
      (set at (canvas/write c at row (string " " word) word-ink))
      (when on-key (on-key key start at))))
  (when flash-text
    (canvas/write c (- to (text/display-width flash-text)) row flash-text (or flash-ink (get flash 1))))
  c)
