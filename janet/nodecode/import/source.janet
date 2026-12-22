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
(import ./text)

(def source-kinds "The kinds a repository source carries." ["skills" "mcp"])
(def- git-hosts
  "The hosts whose repositories are named without https:// too, as an
  address copied from a page or a remote reads."
  ["github.com" "gitlab.com" "bitbucket.org" "codeberg.org"])
(def source-marker "The file a fetched source keeps its URL and commit in." ".source")

(defn- name-segment? [s]
  (and (not (empty? s)) (not (index-of s ["." ".."]))
       (all |(or (text/alnum? $) (index-of $ [46 95 45])) s)))

(defn- segments [s seps]
  (filter |(not (empty? $)) (peg/match ~(any (+ (<- (some (if-not (set ,seps) 1))) 1)) s)))

(defn kind-list
  "A comma- or blank-separated list of kind names, empties dropped."
  [s]
  (when s (segments s ", ")))

(defn parse-source
  "TEXT as a repository: {:url :name :ref :path}, NAME the host/owner/repo it
  is kept under, REF what #REF names, PATH the folder of it named after the
  repository; nil when TEXT names none -- a world, or a path that is there.
  A known git host's address with no https:// (`github.com/owner/repo/')
  is read as the URL it is short for, unless its first part is a folder here.
  An https URL that is no repository's is an error, never a path.  OWNER/REPO
  -- two parts, no more: a third is a folder, `github:' or a URL names a
  repository's folder -- is GitHub's only where it can be no path: neither
  it nor its first folder is there (`projects/agnt' in a folder holding
  projects/ is a folder not there, never a clone), read against BASE
  (default the working folder); such a source keeps what was typed and the
  folder looked in as :bare and :base, which its clone's failure names."
  [s &opt base]
  (def s (if (string? s) (string/trim s " \t") ""))
  (unless (empty? s)
    (def hash (string/find "#" s))
    (var ref (when hash (string/slice s (inc hash))))
    (def s (if hash (string/slice s 0 hash) s))
    (def head (first (segments s "/")))
    (defn here? [p] (util/exists? (util/resolve-path p base)))
    (def s (if (and head (string/has-prefix? head s) (index-of (string/ascii-lower head) git-hosts) (not (here? head)))
             (string "https://" s) s))
    (defn bare [repo] (if (and (> (length repo) 4) (= ".git" (string/ascii-lower (string/slice repo -5)))) (string/slice repo 0 -5) repo))
    (defn named [url host owner repo path]
      (def repo (bare repo))
      (when (and (all name-segment? [host owner repo ;(or path [])])
                 (or (nil? ref) (not (empty? ref))))
        @{:url (or url (string "https://" host "/" owner "/" repo))
          :name (string host "/" owner "/" repo)
          :ref ref
          :path (when (and path (not (empty? path))) (string/join path "/"))}))
    (defn github [parts]
      (when (>= (length parts) 2) (named nil "github.com" (parts 0) (parts 1) (slice parts 2))))
    (cond
      (string/has-prefix? "file://" s)
      (let [parts (segments (string/slice s 7) "/\\")]
        (or (and (>= (length parts) 2) (named s "local" (get parts (- (length parts) 2)) (last parts) nil))
            (text/fail s " names no repository: file:///path/to/repo is one on this box")))
      (string/has-prefix? "https://" s)
      (let [[host owner repo & more] (segments (string/slice s 8) "/")
            tree (when (index-of (first more) ["tree" "blob"]) (slice more 1))]
        (when tree (set ref (or ref (first tree))))
        (or (and host owner repo (or (empty? more) tree) (named nil host owner repo (if tree (slice tree 1) nil)))
            (text/fail s " names no repository: https://HOST/OWNER/REPO, or a GitHub /tree/REF/FOLDER URL")))
      (string/has-prefix? "github:" s)
      (or (github (segments (string/slice s 7) "/")) (text/fail s " names no repository: github:OWNER/REPO"))
      (and (not (index-of (s 0) [46 47 126])) (= 2 (length (segments s "/")))
           (not (here? s))
           (not (util/dir? (util/resolve-path head base))))
      (when-let [src (github (segments s "/"))]
        (merge src @{:bare s :base (or base (os/cwd))})))))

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
  (def e (string/ascii-lower err))
  (def host (get (segments (string/slice (src :url) (length "https://")) "/") 0 ""))
  (string
    (if-let [typed (src :bare)] (string "no folder at “" typed "” in " (util/home-abbreviated (src :base)) ", and ") "")
    (cond
      (some |(string/find $ e) ["could not read username" "repository not found" "not found" "error: 404"
                                 "error: 401" "error: 403" "authentication failed"])
      (string (src :url) " could not be read: no such repository, or it is private")
      (some |(string/find $ e) ["unable to access" "could not resolve host" "failed to connect" "connect tunnel failed"])
      (string (src :url) " could not be read: " host " could not be reached")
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
