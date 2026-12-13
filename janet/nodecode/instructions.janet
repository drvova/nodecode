# instructions.janet -- the instructions files a session reads: AGENTS.md,
# CLAUDE.md or .cursorrules in its folder and each one above it, and the
# home's own AGENTS.md, within one shared budget.
#
# SPDX-License-Identifier: MIT
#
# A slot (slot.janet): context.janet resolves it the first time a turn
# takes its prompt.

(import ./util)
(import ./paths)
(import ./organism)

(defn- size-text
  "BYTES as a reader sizes a disk by eye: B, then KB, MB, GB or TB to one decimal."
  [bytes]
  (if (< bytes 1024) (string bytes " B")
    (do (var size (/ bytes 1024))
      (var unit "KB")
      (each u ["MB" "GB" "TB"] (when (>= size 1024) (set size (/ size 1024)) (set unit u)))
      (string/format "%.1f %s" size unit))))

(defn- home-abbreviated
  "PATH with the operator's home written `~'."
  [path]
  (def home (string/trimr (paths/account-home) "/\\"))
  (cond (util/same-path? path home) "~"
        (util/path-within? path home) (string "~" (string/slice path (length home)))
        path))

# Upstream: engine/context.lisp's instructions files.  Every folder from the
# session's directory up to / may hold one, the first name whose text is
# readable and not blank winning within a folder, and all of them ride as
# the one `instructions' harness section: the farthest first and the
# session's own folder last, so the nearest rules have the last word.  The
# files are read at every turn's prompt, never stored.  Nothing is trimmed
# to fit: the files share one budget of UTF-8 bytes, filled nearest first,
# and a file that does not fit is left out whole with one notice per path.

(def instructions-file-names
  "The files a project leaves for its agents, in the order the first whose
  text is readable and not blank wins within one directory."
  ["AGENTS.md" "CLAUDE.md" ".cursorrules"])

(def instructions-byte-limit
  "The bytes of UTF-8 the instructions files share, as each takes on disk."
  65536)

(def- instructions-refused
  "A project's rules files already said to be over budget: one notice per
  path per process."
  @{})

(defn rules-refusal
  "What the operator is told of PATH, a rules file whose text is TEXT: nil
  when its bytes fit in instructions-byte-limit beside the HELD bytes of
  nearer instructions files already read, past it that no session reads it,
  and what to do."
  [path text &opt held]
  (def held (or held 0))
  (def bytes (length text))
  (def shown (home-abbreviated path))
  (cond
    (> bytes instructions-byte-limit)
    (string shown " is not read: " (size-text bytes) " — trim to " (size-text instructions-byte-limit))
    (> (+ held bytes) instructions-byte-limit)
    (string shown " is not read: " (size-text bytes) ", and the instructions files nearer the session already take "
            (size-text held) " of " (size-text instructions-byte-limit))))

(defn- rules-section
  "TEXT, what the rules file PATH holds, as the section NAME, [NAME TEXT]:
  none for a missing, blank or over-budget file."
  [name path text]
  (when (and text (<= (length text) instructions-byte-limit) (not (util/blank? text)))
    [name (string "From " path ":\n\n" (string/trimr text "\r\n"))]))

(defn instruction-files
  "The instructions files a session in CWD reads, nearest first, each [PATH
  TEXT]: in CWD and each parent up to /, at most 64 folders, the first of
  instructions-file-names a folder holds as a file whose text is readable
  and not blank. The home's own AGENTS.md is never among them: it rides as
  `operator-rules' wherever the session is."
  [cwd]
  (def home-rules (paths/home "AGENTS.md"))
  (def found @[])
  (var dir (when cwd (util/resolve-path cwd)))
  (var steps 0)
  (while (and dir (< steps 64))
    (label folder
      (each name instructions-file-names
        (def p (util/path-join dir name))
        (when (util/file? p)
          (when (= p home-rules) (return folder))
          (def text (util/slurp-or p))
          (when (and text (not (util/blank? text)))
            (array/push found [p text])
            (return folder)))))
    (def parent (util/dirname dir))
    (set dir (if (= parent dir) nil parent))
    (++ steps))
  found)

(defn instructions-section
  "FILES, the instructions files nearest first (instruction-files), as the
  `instructions' section [NAME TEXT], the farthest file first and each under
  its own `From <path>:' line, or nil when none is read. A file that does
  not fit the shared budget is left out whole and said once per path."
  [files]
  (var held 0)
  (def kept @[])
  (each [p text] files
    (def said (rules-refusal p text held))
    (cond
      (nil? said) (do (+= held (length text)) (array/insert kept 0 (rules-section "instructions" p text)))
      (not (instructions-refused p))
      (do (put instructions-refused p true)
        (try (organism/notice said :level :warning) ([_] nil)))))
  (unless (empty? kept)
    ["instructions" (string/join (map |($ 1) kept) "\n\n")]))

(defn operator-rules-section
  "The home's AGENTS.md as the `operator-rules' section, [NAME TEXT], or
  nil when there is none to read. An over-budget file stands as the keyed
  notice `rules' until it fits or goes, said again only when its words change."
  []
  (def p (paths/home "AGENTS.md"))
  (def text (util/slurp-or p))
  (def said (rules-refusal p (or text "")))
  (unless (= said (get-in organism/state [:notices "rules" :text]))
    (try (organism/notice said :level :warning :key "rules") ([_] nil)))
  (rules-section "operator-rules" p text))

