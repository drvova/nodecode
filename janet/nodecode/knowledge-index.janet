# knowledge-index.janet -- the index a session reads: every documented
# definition it may follow, ranked by use and laid out within a budget.
#
# SPDX-License-Identifier: MIT
#
# Upstream: organism/knowledge.lisp's KNOWLEDGE-SURFACE and its parts.  The
# index is a harness section pinned on a conversation at its first request
# and taken again only when the prefix breaks anyway -- an eviction -- never
# at a keep (context.janet's turn-prompt): it lists every documented
# definition a session reads, ranked by the ledger and laid out within
# index.hot_budget, and counts the rest.  A slot (slot.janet).

(import ./util)
(import ./layer)
(import ./knowledge)

(defn project-root
  "The nearest directory at or above DIR that holds a .git -- a repository
  or a worktree -- without its trailing slash, or nil."
  [dir]
  (var d (when dir (string/trimr (util/resolve-path dir) "/")))
  (var found nil)
  (var steps 0)
  (while (and d (not found) (< steps 256))
    (if (util/exists? (util/path-join (if (empty? d) "/" d) ".git"))
      (set found (if (empty? d) "/" d))
      (let [parent (util/dirname (if (empty? d) "/" d))]
        (set d (if (or (= parent d) (empty? d)) nil (string/trimr parent "/")))))
    (++ steps))
  found)

(defn visible-entries
  "The documented definitions a session in CWD reads: every one whose
  project, if it names one, is CWD's repository."
  [cwd]
  (def root (when cwd (project-root cwd)))
  (filter |(or (nil? ($ :project)) (= (string/trimr ($ :project) "/") root)) (knowledge/entries)))

(defn folder-label
  "CELL, a definition folder's name, as the index names it: a cell of the
  organism's own without its <identity>- prefix (`memory'), any other
  folder by its name."
  [cell]
  (def own (string (util/basename (layer/dir)) "-"))
  (def cell (string (or cell "")))
  (if (and (string/has-prefix? own cell) (> (length cell) (length own)))
    (string/slice cell (length own))
    cell))

(defn entry-label
  "ENTRY's folder label as the index heads it, and the world another
  harness kept it in while nothing in STATS vouched for it: `memory from
  hermes'."
  [e stats]
  (def stat (stats (e :name)))
  (string (folder-label (e :cell))
          (if (and (e :origin) (not (and stat (stat 2)))) (string " from " (e :origin)) "")))

(defn- flat-line [s]
  (string/join (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (string/replace-all "\r" " " (string/replace-all "\n" " " (or s "")))))) " "))

(defn entry-gist
  "ENTRY's description as one index line carries it: its first sentence on
  one line, clipped to LIMIT (80)."
  [e &opt limit]
  (def flat (flat-line (e :summary)))
  # a period closing a word ends the sentence; " . " is no sentence's end
  (def end (when-let [m (peg/match ~(any (+ (* (! " ") 1 "." (> 0 (+ " " -1)) (/ (position) ,identity) (constant :end)) 1)) flat)]
             (when-let [i (index-of :end m)] (m (dec i)))))
  (def first-sentence (string/triml (if end (string/slice flat 0 end) flat) " "))
  (def limit (or limit 80))
  (if (> (length first-sentence) limit) (string (string/slice first-sentence 0 limit) "...") first-sentence))

(defn described-line "ENTRY as the index describes it: `name — gist'." [e]
  (string (e :name) " — " (entry-gist e)))

(defn knowledge-tiers
  "[DESCRIBED NAMED]: ENTRIES, best first, as an index of BUDGET characters
  holds them -- the first described, the next named on the `also:' line;
  the rest do not fit. Every one described when all fit; else the first
  described within half of BUDGET and the next named while the whole fits,
  and when that names every one with room to spare, names become described
  lines again, best first, while the whole still fits."
  [entries budget]
  (def n (length entries))
  (def lines (map |(inc (length (described-line $))) entries))
  (def names (map |(inc (length ($ :name))) entries))
  (defn size [upto through]
    (+ (sum (slice lines 0 upto))
       (if (< upto through) (+ 6 (sum (slice names upto through))) 0)))
  (defn grow [start fits]
    (var k start)
    (while (and (< k n) (fits (inc k))) (++ k))
    k)
  (def all-fit (<= (size n n) budget))
  (var described (if all-fit n (grow 0 |(<= (size $ $) (/ budget 2)))))
  (def listed (if all-fit n (grow described |(<= (size described $) budget))))
  (when (and (not all-fit) (= listed n))
    (set described (grow described |(<= (size $ n) budget))))
  [(slice entries 0 described) (slice entries described listed)])

(defn knowledge-surface
  "The index a session in CWD reads: a first line saying how to read one and
  how many more (index \"text\") finds, then the hot definitions as
  knowledge-tiers lays them out within index.hot_budget, described under
  their folder's label in rank order, the rest named on the `also:' line;
  \"\" when there is nothing to read."
  [cwd]
  (def {:stale-days stale :hot-budget hot-budget} (knowledge/index-settings))
  (def stats (knowledge/knowledge-stats stale))
  (def [hot cold] (knowledge/hot-knowledge (visible-entries cwd) stats stale))
  (if (and (empty? hot) (empty? cold)) ""
    (do
      # A label's header is paid out of the budget before the tiers are laid.
      (def labels (distinct (map |(entry-label $ stats) hot)))
      (def budget (- hot-budget (sum (map |(+ 3 (length $)) labels))))
      (def [described named] (knowledge-tiers hot (max 0 budget)))
      (def unlisted (- (+ (length hot) (length cold)) (length described) (length named)))
      (def out @[(string "(help 'name) reads one before you follow it, as a $name in a request asks"
                         (if (pos? unlisted) (string "; (index \"text\") finds " unlisted " more") "")
                         "; (help :layer) says how to keep one.")])
      (each lbl (distinct (map |(entry-label $ stats) described))
        (array/push out (string "[" lbl "]"))
        (each e described
          (when (= lbl (entry-label e stats)) (array/push out (described-line e)))))
      (unless (empty? named)
        (array/push out (string "also: " (string/join (map |($ :name) named) " "))))
      (string/join out "\n"))))
