# home-sandbox.janet -- a home that has run sandboxed: its mark, the launch
# it refuses, and `nodecode sandbox review | release`.
#
# SPDX-License-Identifier: MIT
#
# Upstream (gateway/sandbox.lisp) runs the organism of `nodecode --sandbox`
# in an OS jail (srt: bubblewrap, seccomp, a domain-allowlisting proxy) and
# keeps the shell outside it. What the jail writes must not run outside it
# later: the home's layer and cells (both under <home>/cells/ here) are the
# jail's to write, so a home that has run sandboxed carries a mark,
# <home>/sandbox/jailed.json, written outside the jail at its first
# sandboxed launch -- when, and each cells/ folder with its git HEAD. A
# launch that would load the folder outside the jail then refuses until
# `nodecode sandbox review` has been read and `release --yes` lifts the mark.
#
# This is not the isolated-eval worker of sandbox.janet: that one runs a
# form in a capability-dropped process; this one guards a whole home.

(import ./util)
(import ./sys)
(import ./json)
(import ./paths)
(import ./registry)

(def mark-name
  "The mark's name under <home>/sandbox/."
  "jailed.json")

(defn sandboxed-process?
  "Whether this process runs inside a --sandbox jail: NODECODE_SANDBOXED set
  and not blank (the launcher's wrap sets it to 1)."
  []
  (not (util/blank? (os/getenv "NODECODE_SANDBOXED"))))

(defn mark-path
  "HOME's mark: present once the home has run sandboxed."
  [&opt home]
  (util/path-join (or home (paths/home)) "sandbox" mark-name))

(defn- git [dir & args]
  (def r (try (util/run ["git" "-C" dir ;args]) ([_] {:code 1 :out ""})))
  (util/trim (or (r :out) "")))

(defn cell-heads
  "[name head] for every folder under HOME's cells/, sorted by name: its git
  HEAD, or nil for a folder with no repository."
  [&opt home]
  (def cells (util/path-join (or home (paths/home)) "cells"))
  (seq [name :in (util/list-dir cells)
        :let [dir (util/path-join cells name)]
        :when (util/dir? dir)]
    [name (when (util/exists? (util/path-join dir ".git"))
            (let [out (git dir "rev-parse" "HEAD")]
              (when (= 40 (length out)) out)))]))

(defn mark!
  "Write HOME's mark unless it has one: when, and what its cells/ held --
  each folder and its HEAD -- so a review can name what the jail added
  since. The first mark stands until a release. Returns the mark's path."
  [&opt home]
  (def home (or home (paths/home)))
  (def path (mark-path home))
  (unless (util/exists? path)
    (def cells @{})
    (each [name head] (cell-heads home) (put cells name (or head :null)))
    (def dir (util/dirname path))
    (unless (util/dir? dir) (util/mkdirp dir) (unless util/windows? (os/chmod dir 8r700)))
    (def tmp (string path ".tmp-" (os/getpid) "-" (util/token 4)))
    (def f (file/open tmp :wb))
    (unless util/windows? (os/chmod tmp 8r600))
    (file/write f (json/encode {"since" (util/iso-time) "cells" cells}))
    (file/close f)
    (util/rename-over tmp path))
  path)

(defn mark-object
  "HOME's mark as read (nulls kept as :null), or nil when it has none."
  [&opt home]
  (def path (mark-path home))
  (when (util/exists? path)
    (try (json/decode (slurp path) true) ([_] nil))))

(registry/defl jailed-refusal
  "Why a launch of HOME that LOADS its folder must not run outside the
  jail, or nil: HOME carries the mark and the launch neither ASKED for
  --sandbox nor runs SANDBOXED already."
  [home &named asked sandboxed loads]
  (when (and loads (not asked) (not sandboxed))
    (when-let [mark (mark-object home)]
      (def since (let [s (get mark "since")] (if (string? s) s "an unknown time")))
      (string "this home has run under --sandbox since " since
              ", and what ran in the jail could have written code this launch would run outside it."
              " `nodecode --sandbox' runs it jailed; `nodecode sandbox review' shows what changed,"
              " and `nodecode sandbox release --yes' lifts this once you have read it."))))

(defn- plural [n word] (if (= n 1) word (string word "s")))

(defn- count-text [s]
  (def n (scan-number (or s "")))
  (if (and n (= n (math/floor n))) n nil))

(defn- files-newer
  "Files under DIR (.git pruned) modified after REFERENCE, one per line, as
  `find DIR -path '*/.git' -prune -o -type f -newer REFERENCE -print' names
  them: a walk in this process, links not followed, times to the
  nanosecond (sys/modified)."
  [dir reference]
  (def since (sys/modified reference))
  (def out @[])
  (defn walk [d]
    (each e (sort (os/dir d))
      (def p (util/path-join d e))
      (case (if (= e ".git") :pruned (os/lstat p :mode))
        :directory (unless (and util/windows? (sys/link-target p)) (walk p))
        :file (when (and since (> (or (sys/modified p) 0) since)) (array/push out p)))))
  (when (util/dir? dir) (try (walk dir) ([_] nil)))
  (string/join out "\n"))

(registry/defl review-text
  "What HOME's cells/ gained since its mark: each new folder, and each
  folder's commits past the HEAD the mark recorded, with the files they
  touch, and every file written since the mark."
  [&opt home]
  (def home (or home (paths/home)))
  (def mark (mark-object home))
  (if (nil? mark)
    "this home has not run under --sandbox: nothing to review"
    (do
      (def recorded (let [c (get mark "cells")] (if (dictionary? c) c @{})))
      (def cells (util/path-join home "cells"))
      (def since (let [s (get mark "since")] (if (string? s) s "?")))
      (def lines @[(string "under --sandbox since " since ". Written in the jail since then:")])
      (var changed 0)
      (each [name head] (cell-heads home)
        (def dir (util/path-join cells name))
        (def present (not (nil? (get recorded name))))
        (def before (let [b (get recorded name)] (when (string? b) b)))
        (cond
          (not present)
          (do (++ changed)
            (def n (when head (count-text (git dir "rev-list" "--count" "HEAD"))))
            (array/push lines (string "- cells/" name ": a new folder"
                                      (if n (string ", " n " " (plural n "commit")) "")))
            (when head (array/push lines (git dir "log" "--oneline" "-n" "20"))))
          (and head before (not= head before))
          (do (++ changed)
            (def n (count-text (git dir "rev-list" "--count" (string before "..HEAD"))))
            (array/push lines (string "- cells/" name ": " (or n "?") " "
                                      (plural (or n 2) "commit") " since the mark"))
            (array/push lines (git dir "log" "--oneline" "-n" "20" (string before "..HEAD")))
            (array/push lines (git dir "diff" "--stat" before "HEAD"))))
        # A file written since the mark loads whether or not a commit
        # carries it: a plain folder, or an edit the jail left uncommitted.
        (when present
          (def newer (files-newer dir (mark-path home)))
          (unless (empty? newer)
            (++ changed)
            (array/push lines (string "- cells/" name ": files written since the mark:"))
            (array/push lines newer))))
      (when (zero? changed) (array/push lines "- nothing: cells/ is as the mark found it"))
      (string/join (filter |(not (empty? $)) lines) "\n"))))

(defn answer
  "The `sandbox` command line as [TEXT EXIT-CODE STREAM]: `review` prints
  what the jail wrote since the mark; `release --yes` lifts the mark (and
  drops the hub cache the jail could also write), never from inside the
  jail."
  [words &opt home]
  (def home (or home (paths/home)))
  (def words (tuple ;words))
  (cond
    (= words ["review"]) [(review-text home) 0 :output]
    (= (first words) "release")
    (cond
      (sandboxed-process?)
      ["the mark is lifted from outside the jail, never from inside it" 1 :error]
      (nil? (mark-object home))
      ["this home has not run under --sandbox: nothing to release" 0 :output]
      (not= (slice words 1) ["--yes"])
      ["release lets this home launch outside the jail again, running what the jail wrote: read `nodecode sandbox review' first, then `nodecode sandbox release --yes'" 2 :error]
      (do (os/rm (mark-path home))
        (try (util/rm-rf (util/path-join home "hub")) ([_] nil))
        ["released: this home launches outside the jail again (the hub cache is dropped and fetched afresh)" 0 :output]))
    ["nodecode sandbox review | release [--yes]" 2 :error]))
