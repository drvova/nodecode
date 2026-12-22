# source.janet -- a repository as an import source.
#
# SPDX-License-Identifier: MIT
#
# A repository brings its skills and MCP servers the way a harness home
# does: the walk reads it as a path home and the plan says what lands.  It is
# named the way people paste one -- owner/repo, github:owner/repo, an https
# URL, a GitHub tree URL, file:///path for a repository on this box -- with
# #REF for a branch, a tag or a commit.  The fetch clones it at that commit
# into sources/ in this home, the folder host/owner/repo@COMMIT with its .git
# gone: the folder is the pin, and its skills are linked from there.  A
# repository is somebody else's project, not a harness home, so a source
# plans skills and MCP servers alone.

(import ../util)
(import ../git)
(import ./text)

(def source-kinds "The kinds a repository source carries." ["skills" "mcp"])
(def source-marker "The file a fetched source keeps its URL and commit in." ".source")

(defn kind-list
  "A comma- or blank-separated list of kind names, empties dropped."
  [s]
  (when s (peg/match ~(any (+ (<- (some (if-not (set ", ") 1))) 1)) s)))

(defn parse-source
  "TEXT as a repository, read as git/repository-address reads one: {:url
  :name :ref :path}, NAME the host/owner/repo it is kept under; nil when
  TEXT names none -- a world, or a path that is there.  An address that is
  no repository's is an error, never a path.  An OWNER/REPO keeps what was
  typed and the folder looked in (BASE, default the working folder) as
  :bare and :base, which its clone's failure names."
  [s &opt base]
  (when-let [read (and (string? s) (git/repository-address s base))]
    (def {:text typed :scheme scheme :host host :owner owner :repo repo} read)
    (unless (and repo (or (read :known) (index-of scheme ["file" "https"])))
      (text/fail (if scheme "" "https://") typed " names no repository: "
                 (case scheme
                   "file" "file:///path/to/repo is one on this box"
                   "github" "github:OWNER/REPO"
                   "https://HOST/OWNER/REPO, or a GitHub /tree/REF/FOLDER URL")))
    (merge @{:url (read :url) :name (string host "/" owner "/" repo) :ref (read :ref) :path (read :path)}
           (if (read :bare) {:bare typed :base (or base (os/cwd))} {}))))

(defn narrowed-kinds
  "ONLY, the kinds asked of a repository source, narrowed to the ones a
  repository carries."
  [only]
  (def asked (or (kind-list only) []))
  (if (empty? asked)
    (array ;source-kinds)
    (let [kept (filter |(index-of $ source-kinds) asked)]
      (if (empty? kept)
        (text/fail "a repository brings " (string/join source-kinds " and ") " alone, not " (string/join asked ", "))
        kept))))

(defn sources-directory [settings] (util/path-join (settings :home) "sources"))

(defn- git [directory & args]
  (def r (util/run ["git" "-C" directory ;args] :env (merge (os/environ) {"GIT_TERMINAL_PROMPT" "0"})))
  [(util/trim (or (r :out) "")) (r :code) (util/trim (or (r :err) ""))])

(defn- links-leaving
  "The symbolic links under DIR whose targets leave it."
  [dir]
  (def root (util/real-path dir))
  (def out @[])
  (defn walk [d]
    (each n (try (os/dir d) ([_] []))
      (def p (util/path-join d n))
      (case (if (util/link? p) :link (os/lstat p :mode))
        :link (let [t (util/real-path p)]
                (unless (and t (util/path-within? t root))
                  (array/push out (string/slice p (inc (length dir))))))
        :directory (walk p))))
  (walk dir)
  (sort out))

(defn- clone-failure
  "Why SOURCE's clone failed, in a sentence for its reader, from git's
  stderr ERR: not there or not readable, its host not reached, else git's
  own first complaint.  A bare OWNER/REPO was a folder not there first:
  said so, and where it was looked for."
  [src err]
  (string
    (if-let [typed (src :bare)] (string "no folder at “" typed "” in " (util/home-abbreviated (src :base)) ", and ") "")
    (if-let [why (git/unread-reason (src :url) err)]
      (string (src :url) " could not be read: " why)
      (let [lines (filter |(not (empty? $)) (map string/trim (string/split "\n" err)))]
        (string (src :url) " could not be cloned: "
                (string/replace "fatal: " "" (or (find |(string/has-prefix? "fatal: " $) lines) (last lines) "git gave no reason")))))))

(defn fetch-source
  "SOURCE cloned at the commit its ref names -- its default branch's head
  without one -- into sources/, once: [FOLDER COMMIT], FOLDER
  host/owner/repo@COMMIT12 with no .git. A symbolic link that leaves the
  repository refuses it."
  [src settings]
  (def root (sources-directory settings))
  (def name (src :name))
  (def staging (util/path-join root ".staging" (string/replace-all "/" "-" name)))
  (defn run! [dir & args]
    (def [out code err] (git dir ;args))
    (unless (= 0 code) (text/fail name ": git " (args 0) " failed: " err))
    out)
  (defn commit-of [ref]
    (def [out code] (git staging "rev-parse" "--verify" "--quiet" (string ref "^{commit}")))
    (when (and (= 0 code) (not (empty? out))) out))
  (when (util/exists? staging) (util/rm-rf staging))
  (util/mkdirp (util/dirname staging))
  (defer (when (util/exists? staging) (util/rm-rf staging))
    (let [[_ code err] (git root "clone" "--quiet" "--no-checkout" "--filter=blob:none" "--" (src :url) staging)]
      (unless (= 0 code) (text/fail (clone-failure src err))))
    (def ref (src :ref))
    (def commit (if ref
                  (or (commit-of ref) (commit-of (string "origin/" ref))
                      (text/fail name " has no branch, tag or commit " ref))
                  (or (commit-of "HEAD") (text/fail name " has no commit"))))
    (def folder (util/path-join root (string name "@" (string/slice commit 0 12))))
    (unless (util/exists? folder)
      (run! staging "-c" "core.hooksPath=/dev/null" "checkout" "--quiet" "--detach" commit)
      (util/rm-rf (util/path-join staging ".git"))
      (def leaving (links-leaving staging))
      (unless (empty? leaving)
        (text/fail name " carries symbolic link" (if (= 1 (length leaving)) "" "s") " that leave"
                   (if (= 1 (length leaving)) "s" "") " it: " (string/join leaving ", ")))
      (spit (util/path-join staging source-marker) (string (src :url) "\n" commit "\n"))
      (util/mkdirp (util/dirname folder))
      (os/rename staging folder))
    [folder commit]))

(defn source-home
  "SOURCE fetched, as [NAME ROOT] for the walk: its folder, or the folder of
  it SOURCE names, labelled host/owner/repo@COMMIT[/FOLDER]."
  [src settings]
  (def [folder commit] (fetch-source src settings))
  (def path (src :path))
  (def root (if path (util/path-join folder path) folder))
  (def real (when (util/dir? root) (os/realpath root)))
  (unless (and real (string/has-prefix? (os/realpath folder) real))
    (text/fail (src :name) " has no folder " path))
  [(string (src :name) "@" (string/slice commit 0 12) (if path (string "/" path) "")) (string real "/")])
