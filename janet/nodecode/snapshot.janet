# snapshot.janet -- shadow-git workspace snapshots: capture, anchor, restore.
#
# SPDX-License-Identifier: MIT
#
# Upstream `session/snapshot.lisp`.  Whole-tree workspace capture into a bare
# shadow repository at <home>/snapshots/<key>/, KEY the digest of the
# workspace's canonical path, driven through the git CLI.  The store belongs
# to the home, never to a repository a cloned workspace ships.
#
# Contract (as upstream):
#   - one store per workspace, one index per session (index-<session-id>); a
#     new session's index starts as a copy of the newest one, so its first
#     walk rehashes what changed, not the whole tree
#   - every captured tree is anchored on the chained ref
#     refs/nodecode/checkpoints; gc.auto stays 0, so nothing is pruned
#   - restore is strictly per path and hash-guarded: a path whose on-disk
#     content departs from the session's last recorded write is a
#     foreign-write conflict, reported and left alone
#   - a walk stages at most 200,000 paths and 2 GiB: past either it is
#     skipped whole, never begun; the home folder, a system folder or a
#     nodecode home is never a workspace at all
#   - a capture never fails a turn: every failure degrades to a durable
#     session.workspace_captured fact with no tree and an unavailable-reason
#
# On Windows a per-workspace change journal (workspace-journal.janet, as
# upstream's `workspace-journal.lisp`) lets an unmoved workspace skip the
# walk; off Windows it answers nothing and every capture walks.

(import ./util)
(import ./git)
(import ./json)
(import ./registry)
(import ./paths)
(import ./config)
(import ./organism)
(import ./store)
(import ./workspace-journal :as journal)

(def anchor-ref "refs/nodecode/checkpoints")
(def empty-tree
  "The empty tree, hardwired inside git itself (always resolvable, never stored)."
  "4b825dc642cb6eb9a060e54bf8d69288fbee4904")
(def walk-max-paths "The most paths one walk may stage." 200000)
(def walk-max-bytes "The most bytes one walk may stage." (* 2 1024 1024 1024))
(def packed-staging-paths
  "A staging of more paths than this writes its blobs into one pack." 256)
(def max-output-bytes (* 16 1024 1024))
(def refusal-seconds "How long a capture failure is remembered per index." 600)

(def- store-config
  "[core]\n\tbare = false\n\tuntrackedCache = true\n\tsymlinks = true\n[gc]\n\tauto = 0\n[index]\n\tversion = 4\n")
(def- store-attributes "* -text -eol -ident -filter -working-tree-encoding")

(def system-directories
  "Scratch space, system trees and the folders of every account: never one workspace."
  ["/tmp/" "/var/tmp/" "/dev/shm/" "/private/tmp/" "/private/var/tmp/"
   "/var/" "/usr/" "/etc/" "/opt/" "/srv/" "/mnt/" "/media/" "/boot/" "/run/"
   "/proc/" "/sys/" "/dev/" "/home/" "/Users/" "/Volumes/" "/private/"])

# ---------------------------------------------------------------- policy

(var- captures-override nil)

(defn enabled?
  "The capture kill switch: config workspace.captures (default true), unless
  `set-enabled!` overrode it for this process. With captures off nothing may
  touch a workspace's git state: no capture, no restore, no diff."
  []
  (if (nil? captures-override)
    (not (false? (config/get-in ["workspace" "captures"] true)))
    captures-override))

(defn set-enabled!
  "Override the kill switch for this process: true, false, or nil to follow
  the config again."
  [v]
  (set captures-override v))

# ------------------------------------------------------------- git layer

(defn tree-sha? [v]
  (and (string? v) (= 40 (length v))
       (all |(or (and (>= $ 48) (<= $ 57)) (and (>= $ 97) (<= $ 102))) v)))

(defn- fail [kind detail &opt extra]
  (error (merge @{:snapshot kind :detail detail} (or extra {}))))

(defn- snapshot-error? [e] (and (dictionary? e) (e :snapshot)))

# A cancelled turn's cancel goes on through: a git call it lands in is not
# a git failure (a slow spawn, as under wine, is where it lands).
(defn- pass-cancel [e] (when (= e registry/cancel-signal) (error e)))

(defn- git-env [store with-work-tree]
  (def env @{"GIT_DIR" (store :git-dir)
             "GIT_INDEX_FILE" (store :index-path)
             "GIT_AUTHOR_NAME" "nodecode" "GIT_AUTHOR_EMAIL" "nodecode@localhost"
             "GIT_COMMITTER_NAME" "nodecode" "GIT_COMMITTER_EMAIL" "nodecode@localhost"
             "GIT_CONFIG_NOSYSTEM" "1"
             "GIT_CONFIG_GLOBAL" (if util/windows? "NUL" "/dev/null")
             "GIT_TERMINAL_PROMPT" "0"
             "LC_ALL" "C"
             "PATH" (os/getenv "PATH") "HOME" (os/getenv "HOME")
             "SYSTEMROOT" (os/getenv "SYSTEMROOT")})
  (merge-into env (git/windows-environment))
  (when with-work-tree (put env "GIT_WORK_TREE" (store :workspace)))
  env)

(defn run-git
  "Run one git plumbing call on STORE; CONFIG, KEY=VALUE strings, rides it as
  -c options. Returns stdout; any exit but 0 raises a snapshot error."
  [store args &named no-work-tree config input]
  (def argv @["git" "-c" "core.fsmonitor="])
  (each c (or config []) (array/push argv "-c" c))
  (array/concat argv args)
  (def r (try (util/run argv :env (git-env store (not no-work-tree))
                        :cwd (if no-work-tree (store :git-dir) (store :workspace)) :input input)
           ([e] (pass-cancel e) (fail :git-unavailable (string "git spawn failed: " e)))))
  (unless (zero? (r :code))
    (fail :git-failed (string "git " (string/join args " ") " exited " (r :code) ": " (r :err))))
  (when (> (length (r :out)) max-output-bytes)
    (fail :output-too-large (string "git output " (length (r :out)) " bytes")))
  (r :out))

(defn- git-line [store args] (util/trim (run-git store args)))

(var- git-available :unknown)
(defn- git-available? []
  (when (= git-available :unknown) (set git-available (not (nil? (util/which "git")))))
  git-available)

(defn split-nul
  "TEXT's NUL-separated fields, trailing empty ones dropped."
  [text]
  (def fields (string/split "\0" text))
  (while (and (not (empty? fields)) (= "" (last fields))) (array/pop fields))
  fields)

# ------------------------------------------------------------ the store

(defn- canonical-dir
  "PATH as a canonical directory path ending in /, or nil."
  [path]
  (when-let [real (try (os/realpath path) ([_] nil))]
    (if (string/has-suffix? "/" real) real (string real "/"))))

(defn- store-file [store name] (util/path-join (store :git-dir) name))

(defn- home-folder?
  "Whether FOLDER is a nodecode home (its event store in it) or the folder
  the named profiles' homes sit in."
  [folder]
  (or (util/file? (util/path-join folder "history.jsonl"))
      (= folder (canonical-dir (paths/profiles-dir)))))

(defn- system-directory? [root]
  (defn same [p] (and p (= root (canonical-dir p))))
  (or (index-of root system-directories)
      (same (util/temp-dir))
      (same (util/dirname (paths/account-home)))
      (some same (map os/getenv ["SystemRoot" "ProgramFiles" "ProgramFiles(x86)" "ProgramData"]))))

(defn storage-path
  "The home's snapshot storage relative to STORE's workspace, or nil outside it."
  [store]
  (def storage (canonical-dir (util/dirname (store :git-dir))))
  (def root (store :workspace))
  (when (and storage (util/path-within? storage root))
    (def rel (string/trimr (string/slice storage (length root)) "/\\"))
    (if (empty? rel) "." rel)))

(defn- staging-pathspec [store]
  (when-let [storage (storage-path store)]
    ["--" "." (string ":(top,exclude,literal)" storage)]))

(defn- index-file? [path]
  (def f (try (file/open path :rb) ([_] nil)))
  (when f (defer (file/close f) (= "DIRC" (string (or (file/read f 4) ""))))))

(defn- session-indexes [git-dir]
  (seq [name :in (util/list-dir git-dir)
        :when (and (string/has-prefix? "index-" name) (not (string/has-suffix? ".lock" name))
                   (index-file? (util/path-join git-dir name)))]
    (util/path-join git-dir name)))

(defn- write-attributes
  "Keep info/attributes at the raw-bytes rule. True when it had to be written."
  [store]
  (def p (store-file store "info/attributes"))
  (unless (= store-attributes (util/trim (or (util/slurp-or p) "")))
    (util/mkdirp (util/dirname p))
    (spit p (string store-attributes "\n"))
    true))

(defn- write-exclude
  "An undo must never roll back the log that recorded it: the organism's own
  state and the live event store when it sits in the workspace stay out."
  [store]
  (def p (store-file store "info/exclude"))
  (def text (buffer "*.sqlite\n*.sqlite-wal\n*.sqlite-shm\n*.sqlite-journal\n/.nodecode/\n"))
  (when-let [st (organism/state :store)
             db (st :path)]
    (def root (store :workspace))
    (when (string/has-prefix? root db)
      (each suffix ["" ".lock" ".owner"]
        (buffer/push text "/" (string/slice db (length root)) suffix "\n"))))
  (unless (= (string text) (util/slurp-or p))
    (util/mkdirp (util/dirname p))
    (spit p text)))

(defn- seed-index
  "Start STORE's session index, when it has none yet, as a copy of the newest
  index another session of the workspace left."
  [store]
  (def index (store :index-path))
  (unless (util/exists? index)
    (def others (sort-by |(- (or (os/stat $ :modified) 0)) (session-indexes (store :git-dir))))
    (when-let [source (first others)]
      (def seed (util/path-join (store :git-dir) (string "seed-" (string/slice (util/basename index) 6))))
      (try (do (spit seed (slurp source)) (os/rename seed index))
        ([_] (try (os/rm seed) ([_] nil)))))))

(var- init-lock nil)   # made at first use: a lock cannot ride the built image

(defn- open-store [root git-dir sid]
  (def store @{:workspace root :git-dir git-dir
               :index-path (util/path-join git-dir (string "index-" sid))})
  # A lock older than git's walltime bound was left by a process that died mid-walk.
  (def lock (string (store :index-path) ".lock"))
  (when-let [m (os/stat lock :modified)]
    (when (> (- (os/time) m) 60) (try (os/rm lock) ([_] nil))))
  (unless init-lock (set init-lock (ev/lock)))
  (ev/acquire-lock init-lock)
  (defer (ev/release-lock init-lock)
    (unless (util/file? (store-file store "config"))
      (util/mkdirp git-dir)
      (run-git store ["init" "--bare" "--quiet"] :no-work-tree true)
      (def f (file/open (store-file store "config") :ab))
      (file/write f store-config)
      (file/close f)))
  (when (write-attributes store)
    (each p (session-indexes git-dir) (try (os/rm p) ([_] nil))))
  (seed-index store)
  (write-exclude store)
  (when-let [storage (storage-path store)]
    (run-git store ["--literal-pathspecs" "rm" "-r" "-f" "--cached" "--quiet" "--ignore-unmatch" "--" storage]))
  store)

(defn git-dir-for
  "The shadow store's git directory for the canonical workspace ROOT."
  [root]
  (paths/home "snapshots" (string/slice (util/sha256-hex root) 0 32)))

(defn ensure-store
  "Open (initializing when absent) the shadow store for WORKSPACE and session
  SID. Returns [store nil] or [nil reason]: :git-missing, :store-init-failed,
  :workspace-too-large. Never raises."
  [workspace sid]
  (try
    (let [root (canonical-dir workspace)]
      (cond
        (not (git-available?)) [nil :git-missing]
        (or (nil? root) (not (util/dir? root))) [nil :store-init-failed]
        (or (= root (canonical-dir (paths/account-home)))
            (= root "/")
            (and util/windows? (<= (length root) 3))
            (system-directory? root)
            (home-folder? root))
        [nil :workspace-too-large]
        [(open-store root (git-dir-for root) sid) nil]))
    ([e] (pass-cancel e) [nil (if (and (snapshot-error? e) (= :git-unavailable (e :snapshot))) :git-missing :store-init-failed)])))

# ------------------------------------------------------------ the walk

(defn- census-path [line]
  (def open (string/find "'" line))
  (def close (last (string/find-all "'" line)))
  (when (and open close (< open close)) (string/slice line (inc open) close)))

(defn- walk-census
  "The paths one `add -A` of STORE would change in its index."
  [store]
  (if (not (util/exists? (store :index-path)))
    (split-nul (run-git store ["ls-files" "-z" "--others" "--exclude-standard" ;(or (staging-pathspec store) [])]))
    (filter identity (map census-path (util/lines (run-git store ["add" "-A" "--dry-run" "--ignore-errors" ;(or (staging-pathspec store) [])]))))))

(defn- check-walk-bound
  "How many paths one walk of STORE would stage; raises :walk-too-large past
  either bound."
  [store]
  (var paths 0)
  (var bytes 0)
  (defn too-large [amount]
    (fail :walk-too-large (string (store :workspace) " holds more than " amount " to stage; a walk stages at most "
                                  walk-max-paths " paths and " walk-max-bytes " bytes")))
  (def census (try (walk-census store)
                ([e] (if (and (snapshot-error? e) (= :output-too-large (e :snapshot)))
                       (too-large (string max-output-bytes " bytes of path names"))
                       (error e)))))
  (each p census
    (unless (empty? p)
      (++ paths)
      (+= bytes (or (os/lstat (string (store :workspace) p) :size) 0))
      (when (> paths walk-max-paths) (too-large (string walk-max-paths " paths")))
      (when (> bytes walk-max-bytes) (too-large (string walk-max-bytes " bytes")))))
  paths)

(defn stage
  "Stage STORE's workspace into its session's index: one `add -A`, or none
  when the census found nothing to stage. True when it staged."
  [store]
  (def paths (check-walk-bound store))
  (when (or (pos? paths) (not (util/exists? (store :index-path))))
    (run-git store ["add" "-A" "--ignore-errors" ;(or (staging-pathspec store) [])]
             :config (when (> paths packed-staging-paths) ["core.bigFileThreshold=1" "pack.compression=1"]))
    true))

(def- capture-locks @{})   # index path -> ev lock: one walk of an index at a time
(def- index-trees @{})     # index path -> [digest tree]: the tree write-tree gave that index content

(defn- index-digest [store]
  (when-let [text (util/slurp-or (store :index-path))]
    (when (<= (length text) (* 32 1024 1024)) (util/sha256-hex text))))

(def- quiet-trees @{})     # index path -> [epoch digest tree]: the tree the walk read at that journal epoch

(defn journal-ignored-paths
  "What STORE's workspace journal leaves out beside .git: the home's snapshot
  storage when it sits inside the workspace, as a relative Windows path."
  [store]
  (when-let [storage (storage-path store)]
    (unless (= storage ".")
      [(string/replace-all "/" "\\" (string/trimr storage "/"))])))

(defn capture-tree
  "Stage the whole workspace and return its tree sha. An unchanged workspace
  yields the previous sha. Where the workspace keeps a journal
  (workspace-journal.janet, Windows) a capture that finds it unmoved since
  this index's last walk -- the same epoch, the index as that walk left it --
  answers that walk's tree and starts no git. The epoch is read before the
  walk, so a write landing while git reads the tree moves it for the next
  capture."
  [store]
  (def key (store :index-path))
  (def lock (or (capture-locks key) (let [l (ev/lock)] (put capture-locks key l) l)))
  (ev/acquire-lock lock)
  (defer (ev/release-lock lock)
    (def epoch (journal/epoch (store :workspace) :ignored (fn [] (journal-ignored-paths store))))
    (def quiet (quiet-trees key))
    (if (and epoch quiet (= epoch (quiet 0)) (= (quiet 1) (index-digest store)))
      (quiet 2)
      (do
        (stage store)
        (def digest (index-digest store))
        (def entry (index-trees key))
        (def tree
          (if (and digest entry (= digest (entry 0)))
            (entry 1)
            (let [tree (git-line store ["write-tree"])]
              (unless (tree-sha? tree) (fail :invalid-tree (string "not a tree sha: " tree)))
              (when-let [settled (index-digest store)] (put index-trees key [settled tree]))
              tree)))
        (when-let [settled (and epoch (index-digest store))]
          (put quiet-trees key [epoch settled tree]))
        tree))))

(def- anchor-tips @{})     # git-dir -> [commit tree] last known anchor tip

(defn anchor-tree
  "Chain TREE onto the anchor ref so gc can never reach it. When the tree is
  already the tip, nothing is written. The update-ref is a compare-and-swap
  against the known tip: a lost swap re-resolves and retries once."
  [store tree message]
  (unless (tree-sha? tree) (fail :invalid-tree (string "not a tree sha: " tree)))
  (def gd (store :git-dir))
  (var out nil)
  (for attempt 0 2
    (unless out
      (def tip (or (anchor-tips gd)
                   (let [shas (try (filter |(not (empty? $)) (util/lines (run-git store ["rev-parse" anchor-ref (string anchor-ref "^{tree}")])))
                                ([e] (pass-cancel e) []))
                         tip (if (and (= 2 (length shas)) (all tree-sha? shas)) [(shas 0) (shas 1)] [nil nil])]
                     (put anchor-tips gd tip)
                     tip)))
      (if (= tree (tip 1))
        (set out (tip 0))
        (let [commit (git-line store ["commit-tree" tree ;(if (tip 0) ["-p" (tip 0)] []) "-m" message])]
          (if (try (do (run-git store ["update-ref" anchor-ref commit (or (tip 0) "")]) true)
                ([e] (pass-cancel e) (put anchor-tips gd nil) false))
            (do (put anchor-tips gd [commit tree]) (set out commit)))))))
  (or out (fail :git-failed "anchor update-ref lost the compare-and-swap twice")))

(def- refusals @{})        # index path -> [reason time]

(defn- refusal [store]
  (when-let [[reason at] (refusals (store :index-path))]
    (if (> (- (os/time) at) refusal-seconds)
      (do (put refusals (store :index-path) nil) nil)
      reason)))

(defn capture-anchored
  "Capture and anchor STORE's tree under MESSAGE. Returns [tree nil], or
  [nil reason]: a remembered refusal, or a fresh failure, remembered."
  [store message]
  (if-let [r (refusal store)]
    [nil r]
    (try
      (let [tree (capture-tree store)]
        (anchor-tree store tree message)
        [tree nil])
      ([e]
        (pass-cancel e)
        (if (and (snapshot-error? e) (= :walk-too-large (e :snapshot)))
          (do (put refusals (store :index-path) [:workspace-too-large (os/time)])
            (eprint "WARNING: workspace capture skipped: " (e :detail))
            [nil :workspace-too-large])
          (do (put refusals (store :index-path) [:capture-failed (os/time)])
            [nil :capture-failed]))))))

# ---------------------------------------------------- diff, hash, restore

(defn parse-name-status
  "STATUS PATH pairs (NUL-split) as {:path :status} tables: A is :added
  (present on disk, absent in the tree), D :deleted, M or T :modified."
  [records]
  (def fields (filter |(not= "" $) records))
  (def out @[])
  (var i 0)
  (while (< (inc i) (length fields))
    (def kind (case (get (fields i) 0) (chr "A") :added (chr "D") :deleted (chr "M") :modified (chr "T") :modified))
    (when kind (array/push out @{:path (fields (inc i)) :status kind}))
    (+= i 2))
  out)

(defn staged-changed-paths
  "The already-staged index against TREE."
  [store tree]
  (parse-name-status (split-nul (run-git store ["diff-index" "--cached" "--name-status" "--no-renames" "-z" tree]))))

(defn- shell-word "TEXT single-quoted for sh." [text]
  (string "'" (string/replace-all "'" "'\\''" text) "'"))

(defn staged-tree-diffs-batched
  "Every tree in TREES diffed against STORE's worktree in ONE child process:
  the staging `add -A', then one `diff-index' per tree inside a single sh.
  => a table of tree sha -> the staged-changed-paths answer (or :unavailable
  for a tree whose diff failed), or nil when the batch cannot be built, run
  or framed -- every caller keeps the per-tree calls as its fallback."
  [store trees]
  # Each git call is a process spawn; the files route needs one staging and
  # one diff per distinct tree, so its wall time is a spawn count, not git
  # work, and the batch makes that count one.  A fresh random token frames
  # each diff, so no path can pass for a separator; each diff's exit status
  # rides in after its token.  Only hex-checked shas reach the script.
  (def shas (distinct (filter identity trees)))
  (when (and util/windows? (not (empty? shas)) (all tree-sha? shas) (git-available?))
    # Windows runs no shell for this: the staging, then each diff, each one
    # git process of its own -- what the script below runs, without sh.
    (break
      (try
        (let [paths (check-walk-bound store)
              config (if (> paths packed-staging-paths) ["core.bigFileThreshold=1" "pack.compression=1"] [])]
          (run-git store ["add" "-A" "--ignore-errors" ;(or (staging-pathspec store) [])] :config config)
          (def table @{})
          (each sha shas
            (put table sha
                 (try (parse-name-status
                        (split-nul (run-git store ["diff-index" "--cached" "--name-status" "--no-renames" "-z" sha])))
                   ([e] (pass-cancel e) :unavailable))))
          table)
        ([e] (pass-cancel e) nil))))
  (when (and (not (empty? shas)) (all tree-sha? shas) (git-available?))
    (def marker (string "cpdiff" (util/token 20)))
    (def output
      (try
        (let [paths (check-walk-bound store)
              config (if (> paths packed-staging-paths) ["core.bigFileThreshold=1" "pack.compression=1"] [])
              git (string "git -c core.fsmonitor=" ;(map |(string " -c " (shell-word $)) config))
              add (string git " add -A --ignore-errors" ;(map |(string " " (shell-word $)) (or (staging-pathspec store) [])))
              script (string add " || exit 9"
                             ;(seq [sha :in shas]
                                (string "\ngit -c core.fsmonitor= diff-index --cached --name-status --no-renames -z " sha
                                        "; printf '" marker "\\000%s\\000' \"$?\"")))
              r (util/run (util/shell-argv script) :env (git-env store true) :cwd (store :workspace))]
          (when (and (zero? (r :code)) (<= (length (r :out)) max-output-bytes)) (r :out)))
        ([_] nil)))
    (when output
      (def table @{})
      (var fields @[])
      (var pending (array ;shas))
      (var expect-status false)
      (each field (split-nul output)
        (cond
          expect-status
          (do (put table (first pending) (if (= field "0") (parse-name-status fields) :unavailable))
            (array/remove pending 0)
            (set fields @[])
            (set expect-status false))
          (= field marker) (set expect-status true)
          (array/push fields field)))
      # Every listed tree must have been framed, or the answer is not
      # trustworthy and the caller falls back.
      (when (and (empty? pending) (not expect-status)) table))))

(defn changed-paths
  "The worktree against TREE, freshly staged."
  [store tree]
  (stage store)
  (staged-changed-paths store tree))

(def- diff-tree-header
  "The line `diff-tree --stdin' prints ahead of each pair's paths."
  (peg/compile ~(* (some :h) " " (some :h) "\n")))

(defn windows-changed-paths
  "Every path some call window changed: WINDOWS are [pre post] tree pairs,
  all diffed by ONE `diff-tree --stdin'.  => a table path -> true; raises a
  snapshot error when the diff fails."
  [store windows]
  (def pairs (distinct (seq [[pre post] :in windows
                             :when (and (tree-sha? pre) (tree-sha? post) (not= pre post))]
                         (string pre " " post "\n"))))
  (def out @{})
  (unless (empty? pairs)
    (each field (split-nul (run-git store ["diff-tree" "--stdin" "-r" "--no-renames" "--name-only" "-z"]
                                    :no-work-tree true :input (string ;pairs)))
      # A pair's header rides ahead of its first path; one that changed
      # nothing leaves its header alone ahead of the next.
      (var path field)
      (while (peg/match diff-tree-header path)
        (set path (string/slice path (inc (string/find "\n" path)))))
      (unless (empty? path) (put out path true))))
  out)

(defn- changed-blobs
  "Each file POST holds and PRE does not hold as it is there, as [path mode sha]."
  [store pre post]
  (def fields (split-nul (run-git store ["diff-tree" "-r" "--no-renames" "-z" pre post] :no-work-tree true)))
  (seq [[record path] :in (partition 2 fields)
        :let [[_ mode _ sha kind] (string/split " " record)]
        :unless (= kind "D")]
    [path mode sha]))

(defn trees-with-app-writes
  "TREES, the trees a call's window opened on, each holding what the app
  itself wrote while it was open as POST, the tree it closed on, holds it:
  the files POST changed from the last of TREES whose content is one of
  BLOBS.  So a diff to POST tells what the call wrote and no more."
  [store trees post blobs]
  (def written (filter (fn [[_ _ sha]] (index-of sha blobs)) (changed-blobs store (last trees) post)))
  (if (empty? written) trees
    # An index of its own: the session's stays as its last walk left it.
    (let [scratch (merge store {:index-path (store-file store (string "app-writes-" (util/token 8)))})]
      (defer (try (os/rm (scratch :index-path)) ([_] nil))
        (map (fn [tree]
               (run-git scratch ["read-tree" tree] :no-work-tree true)
               (run-git scratch ["update-index" "-z" "--index-info"] :no-work-tree true
                        :input (string ;(map (fn [[path mode sha]] (string mode " " sha "\t" path "\0")) written)))
               (util/trim (run-git scratch ["write-tree"] :no-work-tree true)))
             trees)))))

(defn- tree-files-beneath
  "Every file TREE records at or beneath one of PATHS, as [path mode sha]."
  [store tree paths]
  (def out @[])
  (each record (split-nul (run-git store ["--literal-pathspecs" "ls-tree" "-r" "-z" tree "--" ;paths]))
    (when-let [tab (string/find "\t" record)]
      (def fields (string/split " " (string/slice record 0 tab)))
      (when (= 3 (length fields))
        (array/push out [(string/slice record (inc tab)) (fields 0) (fields 2)]))))
  out)

(defn hash-path-contents
  "The git blob hash of PATH's content on disk, or nil when it is absent."
  [store path]
  (def abs (string (store :workspace) path))
  (when (util/exists? abs)
    (def sha (try (git-line store ["hash-object" "--" abs]) ([_] nil)))
    (when (and sha (= 40 (length sha))) sha)))

(defn hash-in-tree
  "The blob sha TREE records for PATH, or nil."
  [store tree path]
  (try (get (find |(= path ($ 0)) (tree-files-beneath store tree [path])) 2) ([_] nil)))

(defn- restore-paths
  "Apply CHANGES strictly per path, each guarded by the parallel EXPECTED sha.
  Never a whole-tree checkout. Returns [restored conflicts]."
  [store tree changes expected &opt claimed]
  (def restored @[])
  (def conflicts @[])
  (var tree-read false)
  (eachp [i change] changes
    (def path (change :path))
    (cond
      # No call of the undone stretch wrote PATH: whatever it holds was
      # written outside the session's calls, and is never the restore's --
      # nor a conflict to report: the move never had a claim on it.
      (and claimed (not (claimed path)))
      nil
      (not= (hash-path-contents store path) (expected i))
      (array/push conflicts @{:path path :reason :foreign-write})
      (= :added (change :status))
      (try (do (def abs (string (store :workspace) path))
             (when (util/exists? abs) (os/rm abs))
             (array/push restored change))
        ([_] (array/push conflicts @{:path path :reason :not-up-to-date})))
      (try (do (unless tree-read (run-git store ["read-tree" tree]) (set tree-read true))
             (run-git store ["checkout-index" "-f" "--" path])
             (array/push restored change))
        ([_] (array/push conflicts @{:path path :reason :not-up-to-date})))))
  [restored conflicts])

(defn restore
  "Restore the workspace to TARGET-TREE, after the head move committed.
  Conflict expectations come from HEAD-TREE (the session's last recorded
  write), never from disk. The redo preimage -- the current tree, captured and
  anchored before anything is touched -- comes back so the abandoned state
  stays restorable. WINDOWS, when given, are the [pre post] trees of the
  calls whose writes the move undoes or redoes: only a path one of them
  changed is touched, any other is left alone as a foreign write -- a file
  the user wrote between turns is never the session's to delete. Returns
  {:status :restored|:degraded|:skipped :preimage-tree-sha :changes
  :conflicts :degradation-reason}."
  [target-tree head-tree workspace sid &opt windows]
  (defn outcome [status preimage changes conflicts reason]
    @{:status status :preimage-tree-sha preimage :changes changes :conflicts conflicts
      :degradation-reason reason})
  (if (not (enabled?))
    (outcome :skipped nil @[] @[] :captures-disabled)
    (try
      (let [[store unavailable] (ensure-store workspace sid)]
        (if (nil? store)
          (outcome :degraded nil @[] @[] unavailable)
          (let [preimage (capture-tree store)]
            (anchor-tree store preimage "undo-redo-preimage")
            (if (= preimage target-tree)
              (outcome :restored preimage @[] @[] nil)
              (let [changes (changed-paths store target-tree)
                    expected (map |(when head-tree (hash-in-tree store head-tree ($ :path))) changes)
                    claimed (when windows (windows-changed-paths store windows))
                    [restored conflicts] (restore-paths store target-tree changes expected claimed)]
                (outcome :restored preimage restored
                         (map |(merge $ {:expected-sha (hash-in-tree store target-tree ($ :path))
                                         :actual-sha (hash-path-contents store ($ :path))})
                              conflicts)
                         nil))))))
      ([e] (outcome :degraded nil @[] @[] [:restore-failed (if (dictionary? e) (e :detail) (string e))])))))

# --------------------------------------------------- workspace diff documents

(def diff-patch-max-lines "Lines of one file's patch a diff document keeps." 2000)
(def diff-patch-max-chars "Characters of one file's patch a diff document keeps." (* 128 1024))
(def diff-document-max-chars "Characters of patch a diff document keeps over all its files." (* 512 1024))
(def diff-document-max-files "Files a diff document lists; the rest are counted." 2000)

(defn- patch-sections [text]
  (def starts (filter |(or (zero? $) (= 10 (get text (dec $)))) (string/find-all "diff --git " text)))
  (seq [i :range [0 (length starts)]]
    (string/slice text (starts i) (get starts (inc i) (length text)))))

(defn diff-document
  "The JSON diff document between two trees, or nil when they are equal,
  nothing changed, or the derivation fails: {\"files\" [{path added removed
  binary? patch?}]}."
  [store pre post]
  (try
    (when (and pre post (not= pre post))
      (def stats
        (seq [line :in (split-nul (run-git store ["diff-tree" "-r" "--no-renames" "-z" "--numstat" pre post] :no-work-tree true))
              :let [parts (string/split "\t" line 0 3)]
              :when (= 3 (length parts))]
          @{"path" (parts 2) "added" (or (scan-number (parts 0)) 0) "removed" (or (scan-number (parts 1)) 0)
            :binary (= "-" (parts 0))}))
      (unless (empty? stats)
        (def patches (try (let [s (patch-sections (run-git store ["diff-tree" "-r" "--no-renames" "--unified=4" "-p" pre post] :no-work-tree true))]
                            (when (= (length s) (length stats)) s))
                       ([_] nil)))
        @{"files" (seq [[i f] :pairs stats]
                    (def out @{"path" (f "path") "added" (f "added") "removed" (f "removed")})
                    (if (f :binary) (put out "binary" true)
                      (when patches (put out "patch" (patches i))))
                    out)}))
    ([_] nil)))

(defn- cut-patch
  "PATCH's head: at most MAX-LINES lines and MAX-CHARS characters, ending at
  a line end. Returns [head dropped-lines]."
  [patch max-lines max-chars]
  (var end 0)
  (var lines 0)
  (var going true)
  (while going
    (def nl (string/find "\n" patch end))
    (if (and nl (< lines max-lines) (<= (inc nl) max-chars))
      (do (set end (inc nl)) (++ lines))
      (set going false)))
  (when (and (< lines max-lines) (< end (length patch)) (nil? (string/find "\n" patch end))
             (<= (length patch) max-chars))
    (set end (length patch)))
  (if (= end (length patch)) [patch 0]
    [(string/slice patch 0 end)
     (+ (length (string/find-all "\n" (string/slice patch end)))
        (if (= 10 (last patch)) 0 1))]))

(defn bound-diff-document
  "DOCUMENT within the display bounds: itself when it already is, else a copy."
  [document]
  (var budget diff-document-max-chars)
  (var changed false)
  (def files (document "files"))
  (def kept (seq [f :in (take diff-document-max-files files)]
              (def patch (f "patch"))
              (if (not (string? patch)) f
                (let [[head dropped] (cut-patch patch diff-patch-max-lines (min diff-patch-max-chars budget))]
                  (-= budget (length head))
                  (if (zero? dropped) f
                    (do (set changed true)
                      (def copy (merge f {"patch_cut" (+ dropped (or (f "patch_cut") 0))}))
                      (if (empty? head) (put copy "patch" nil) (put copy "patch" head))
                      copy))))))
  (def rest (drop (length kept) files))
  (if (and (not changed) (empty? rest)) document
    (let [copy (merge document {"files" kept})]
      (unless (empty? rest)
        (put copy "truncated" (+ (length rest) (or (document "truncated") 0)))
        (put copy "truncated_added" (+ (sum (map |(or ($ "added") 0) rest)) (or (document "truncated_added") 0)))
        (put copy "truncated_removed" (+ (sum (map |(or ($ "removed") 0) rest)) (or (document "truncated_removed") 0))))
      copy)))

(defn workspace-diff-document
  "The bounded diff document between two captured trees of STORE, or nil."
  [store pre post]
  (when store
    (when-let [d (diff-document store pre post)] (bound-diff-document d))))

# ------------------------------------------------------------ the repack lane
#
# Loose objects pile up a capture at a time; every 64th anchoring capture
# folds them into packfile delta chains (`repack -a -d', which deletes only
# loose objects that just became packed, never unreachable ones: this lane
# never prunes).  One process of all that share a store repacks at a time,
# under repack.lock; a lock left by a crashed repacker is broken once ten
# minutes old.

(def repack-every "Anchoring captures between two repacks of a store." 64)
(def repack-lock-stale-seconds "Age past which a repack lock is a dead repacker's." 600)
(def temporary-pack-seconds
  "Age past which a temporary pack file is a killed git's: upstream's
  walltime bound on one snapshot git call."
  60)

(defn claim-file
  "Create the file at PATH exclusively, this process's pid in it, as a claim
  another process honours: one there already is broken, once, when it is
  STALE-SECONDS old or older.  True when this process holds the claim."
  [path stale-seconds]
  (defn create []
    (when-let [f (try (os/open path :wce) ([_] nil))]
      (defer (:close f) (:write f (string (os/getpid) "\n")))
      true))
  (or (create)
      (when-let [mtime (os/stat path :modified)]
        (when (>= (- (os/time) mtime) stale-seconds)
          (try (os/rm path) ([_] nil))
          (create)))))

(defn sweep-temporary-packs
  "Delete the files a killed git left in STORE's pack folder -- a pack it was
  writing (tmp_pack_, tmp_idx_, tmp_rev_) or had not yet renamed (.tmp-) --
  once older than `temporary-pack-seconds'.  => how many."
  [store]
  (def dir (store-file store "objects/pack"))
  (var swept 0)
  (each name (try (os/dir dir) ([_] []))
    (def path (util/path-join dir name))
    (def mtime (os/stat path :modified))
    (when (and (or (string/has-prefix? "tmp_" name) (string/has-prefix? ".tmp-" name))
               mtime (> (- (os/time) mtime) temporary-pack-seconds)
               (try (do (os/rm path) true) ([_] false)))
      (++ swept)))
  swept)

(defn repack-store
  "Collapse STORE's loose objects into packfile delta chains, first sweeping
  what a killed git left in the pack folder.  True, or nil on any failure
  (logged, never raised)."
  [store]
  (sweep-temporary-packs store)
  (try (do (run-git store ["repack" "-a" "-d" "-q"]) true)
    ([e] (eprint "WARNING: snapshot repack skipped: " (if (dictionary? e) (e :detail) e)) nil)))

(defn note-anchoring-capture
  "Count one anchoring capture toward STORE's repack cadence: a repack every
  `repack-every', a held repack lock skipping this one."
  [store]
  (def count-path (store-file store "capture-count"))
  (def n (inc (or (scan-number (util/trim (or (util/slurp-or count-path) "0"))) 0)))
  (def repack (and (>= n repack-every)
                   (claim-file (store-file store "repack.lock") repack-lock-stale-seconds)))
  (when (or repack (< n repack-every))
    (try (spit count-path (string (if repack 0 n) "\n")) ([_] nil)))
  (when repack
    (defer (try (os/rm (store-file store "repack.lock")) ([_] nil))
      (repack-store store))))
