# gc-report.janet -- /gc: what collecting garbage cost this shell, and the
# spans of its loop a collection stalled.
#
# SPDX-License-Identifier: MIT
#
# Port of upstream's /gc (src/tui/commands/headless.lisp headless-gc,
# src/tui/slash.lisp render-collection-report, the UI span attribution).
# The loop's work is timed as spans -- each message's update, each paint
# -- labelled by what it was.  Janet offers no collection hook and no
# collector clock, so a collection is seen the one way its runtime allows:
# a sentinel held only by a weak table, gone once the collector ran.  A span
# that loses its sentinel had a collection inside it, and its wall time is
# what that collection stalled; the counters between spans are the
# collections seen.  Narrowed, said here: no collector run time, nursery or
# live heap (Janet's runtime reports none), no forced-collection pause, no
# idle collections or image releases; the process's resident size is read
# from /proc where there is one.

(def- sentinel (table/weak-keys 1))

(defn- arm [] (table/clear sentinel) (put sentinel @[] true))
(defn- collected? [] (nil? (next sentinel)))

(defn- fresh-stats []
  @{:spans 0 :span-worst 0 :span-worst-label nil :span-worst-cpu 0 :span-time 0
    :gc-spans 0 :gc-worst 0 :gc-worst-label nil :gc-time 0 :by-label @{} :collections 0
    :since nil})

# Made as the program is built, so the window opens at its first span.
(var stats "The attribution window's counters." (fresh-stats))

(defn reset "Start a fresh attribution window." []
  (set stats (put (fresh-stats) :since (os/clock :monotonic)))
  (arm))

(defn note-span
  "Count one span of WHAT that took WALL and CPU seconds, GC whether a
  collection ran inside it."
  [what wall cpu gc]
  (unless (stats :since) (put stats :since (- (os/clock :monotonic) wall)))
  (put stats :spans (inc (stats :spans)))
  (put stats :span-time (+ (stats :span-time) wall))
  (when (> wall (stats :span-worst))
    (put stats :span-worst wall) (put stats :span-worst-label what) (put stats :span-worst-cpu cpu))
  (def row (or (get-in stats [:by-label what]) (let [r @[0 0 0]] (put-in stats [:by-label what] r) r)))
  (put row 0 (inc (row 0)))
  (put row 1 (+ (row 1) wall))
  (when gc
    (put stats :gc-spans (inc (stats :gc-spans)))
    (put stats :collections (inc (stats :collections)))
    (put row 2 (+ (row 2) wall))
    (put stats :gc-time (+ (stats :gc-time) wall))
    (when (> wall (stats :gc-worst)) (put stats :gc-worst wall) (put stats :gc-worst-label what))))

(defn timed
  "F, a loop function, timed as a span labelled by (LABEL-OF ;args)."
  [label-of f]
  (fn [& args]
    (when (collected?) (put stats :collections (inc (stats :collections))))
    (arm)
    (def w0 (os/clock :monotonic))
    (def c0 (os/clock :cputime))
    (def out (f ;args))
    (note-span (try (label-of ;args) ([_] :unlabeled)) (- (os/clock :monotonic) w0) (- (os/clock :cputime) c0)
               (collected?))
    (when (collected?) (arm))
    out))

(defn resident-bytes
  "This process's resident size in bytes, from /proc, else nil."
  []
  (when-let [text (try (slurp "/proc/self/statm") ([_] nil))
             fields (string/split " " (string/trim text))]
    (when-let [pages (scan-number (get fields 1 ""))] (* pages 4096))))

(defn- ms [s] (string/format "%.1fms" (* 1000 s)))
(defn- label-text [l] (string/ascii-lower (string (or l "unlabeled"))))

(defn report
  "The /gc readout: the spans, the collections inside them by label, the
  collections seen, the resident size."
  []
  (def out @"")
  (defn say [& xs] (buffer/push out (string ;xs)))
  (say "ui spans: " (stats :spans))
  (when (pos? (stats :spans))
    (say " · worst " (ms (stats :span-worst)) " (" (label-text (stats :span-worst-label)) ")"
                 " cpu " (ms (stats :span-worst-cpu)) " · total " (ms (stats :span-time))))
  (say "\ncollections inside spans: " (stats :gc-spans))
  (when (pos? (stats :gc-spans))
    (say " · worst " (ms (stats :gc-worst)) " (" (label-text (stats :gc-worst-label)) ")"
                 " · total " (ms (stats :gc-time))))
  (each [l [n wall gc]] (take 4 (sort-by |(- ((get $ 1) 1)) (pairs (stats :by-label))))
    (say "\n  " (label-text l) ": " n " span" (if (= 1 n) "" "s") " · " (ms wall)
                 (if (pos? gc) (string " · gc " (ms gc)) "")))
  (say "\ncollections seen: " (stats :collections)
               " · interval " (string/format "%.1fMB" (/ (gcinterval) 1048576))
               " · window " (string/format "%.0fs" (if-let [t (stats :since)] (- (os/clock :monotonic) t) 0)))
  (def rss (resident-bytes))
  (say "\nresident " (if rss (string/format "%.1fMB" (/ rss 1048576)) "n/a"))
  (string out))

(defn gc-text
  "/gc with ARGS: the counters (`show', or none), a fresh window (`reset'),
  else what it offers."
  [args]
  (case (string/ascii-lower (string/trim (or args "")))
    "" (report)
    "show" (report)
    "reset" (do (reset) "Collection counters reset: counting the stalls again from now")
    "/gc offers no such choice; /gc alone shows what it does"))

(arm)
