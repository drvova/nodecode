# prompt-highlight.janet -- the colour a prompt's tokens take: a leading
# slash command, @path arguments and --flags.
#
# SPDX-License-Identifier: MIT
#
# After prime-agent's pa-tui prompt_highlight.rs (itself after the TS
# prompt-highlight.ts): the /name a line opens with paints in the command
# tone when the slash catalog (tui/slash.janet) answers to it, an @path
# (bare, backslash-escaped, or @"quoted") in :success and a --flag in
# :link.  The composer's draft rows, the transcript's user block and the
# queued-prompt rows under the live bar carry them.
#
# Offsets are bytes on codepoint boundaries, as everywhere in the TUI: the
# bytes the scan stops at -- blanks, @, -, |, quotes and the sentence
# punctuation a token leaves to the prose -- are all ASCII, so a token never
# starts or ends inside a multibyte character.  Each token needs the start
# of the text or a blank before it, so a@b.com, x--y and a/b stay prose.
# The bare `--` separator prime lights after a command taking arguments is
# not carried: the catalog does not say which commands take them.

(import ./slash)

(def command-tone "The tone of a recognised leading /command." :syntax-command)
(def path-tone "The tone of an @path token." :success)
(def flag-tone "The tone of a --flag token." :link)

(defn- blank? [c] (or (= c 32) (= c 9) (= c 10) (= c 13)))
(defn- flag-byte? [c] (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122)))
(defn- trailing-punctuation? [c] (truthy? (index-of c (string/bytes ".,;:!?)"))))

(defn- path-end
  "The end of the @path token whose @ is at START in TEXT, or nil: an
  @\"quoted\" run through its closing quote, else the bytes up to a blank,
  ESC or | (a backslash carries the next one), trailing sentence
  punctuation left to the prose."
  [text start]
  (def len (length text))
  (def at (inc start))
  (cond
    (>= at len) nil
    (= (text at) 34)
    (when-let [close (string/find "\"" text (inc at))]
      (unless (string/find "\n" (string/slice text at close)) (inc close)))
    (do
      (var i at)
      (while (and (< i len) (not (blank? (text i))) (not= 27 (text i)) (not= 124 (text i)))
        (if (and (= 92 (text i)) (< (inc i) len) (not (blank? (text (inc i))))) (+= i 2) (++ i)))
      (while (and (> i at) (trailing-punctuation? (text (dec i)))) (-- i))
      (when (> i at) i))))

(defn- flag-end
  "The end of the --flag whose dashes are at START in TEXT, or nil: a letter
  or digit after them, then letters, digits and dashes."
  [text start]
  (def len (length text))
  (def at (+ start 2))
  (when (and (< at len) (= 45 (text (inc start))) (flag-byte? (text at)))
    (var i (inc at))
    (while (and (< i len) (or (flag-byte? (text i)) (= 45 (text i)))) (++ i))
    i))

(defn leading-command
  "[START END] of the /name TEXT opens with (blanks before it allowed) when
  the slash catalog answers to the name, else nil."
  [text]
  (def len (length text))
  (var s 0)
  (while (and (< s len) (or (= 32 (text s)) (= 9 (text s)))) (++ s))
  (when (and (< s len) (= 47 (text s)))
    (var e (inc s))
    (while (and (< e len) (not (blank? (text e)))) (++ e))
    (when (and (> e (inc s)) (slash/known-name? (string/slice text (inc s) e)))
      [s e])))

(defn prompt-spans
  "TEXT's highlight spans as [START END TONE], in order: the leading /command
  when COMMAND (the default) and the catalog knows it, then each @path and
  --flag token after it.  Pass COMMAND false for a line that does not open
  the prompt."
  [text &named command]
  (def text (string (or text "")))
  (def len (length text))
  (def out @[])
  (var i 0)
  (when (not= false command)
    (when-let [[s e] (leading-command text)]
      (array/push out [s e command-tone])
      (set i e)))
  (while (< i len)
    (def c (text i))
    (def boundary (or (zero? i) (blank? (text (dec i)))))
    (def end (when boundary
               (case c
                 64 (path-end text i)
                 45 (flag-end text i))))
    (if end
      (do (array/push out [i end (if (= c 64) path-tone flag-tone)]) (set i end))
      (++ i)))
  out)

(defn clip-spans
  "SPANS ([START END TONE] over a whole line) cut to its row [FROM TO) and
  shifted to start at FROM, so a token a wrap cuts colours on both rows."
  [spans from to]
  (seq [[s e tone] :in spans
        :let [a (max s from) b (min e to)]
        :when (< a b)]
    [(- a from) (- b from) tone]))

(defn merge-spans
  "BASE spans with each of EXTRA that overlaps none of them, in order."
  [base extra]
  (sorted-by first
             [;base ;(filter (fn [[s e]] (not (find (fn [[bs be]] (and (< s be) (< bs e))) base))) extra)]))
