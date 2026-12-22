# git.janet -- the few git operations the layer, cells and generations use.
#
# SPDX-License-Identifier: MIT
#
# Every kept change is a commit in the folder's own repository, so history is
# inspectable with ordinary git and a rollback is a checkout of recorded
# heads.  Identity is fixed per repository so commits never depend on the
# operator's global git config.

(import ./util)

(defn windows-environment
  "What git for Windows reads of a Windows account's environment beside
  PATH and SYSTEMROOT -- where HOME comes from when it is unset
  (USERPROFILE, HOMEDRIVE, HOMEPATH), its temporary files (TEMP, TMP), its
  per-user folders (APPDATA, LOCALAPPDATA) and the machine's (ProgramData,
  COMSPEC) -- for an environment built from nothing; {} off Windows."
  []
  (if util/windows?
    (tabseq [k :in ["USERPROFILE" "HOMEDRIVE" "HOMEPATH" "TEMP" "TMP" "APPDATA" "LOCALAPPDATA"
                    "ProgramData" "COMSPEC"]
             :let [v (os/getenv k)] :when v]
      k v)
    {}))

(defn available? [] (not (nil? (util/which "git"))))

(defn git
  "Run git with ARGS in DIR: {:code :out :err}."
  [dir & args]
  (util/run ["git" "-C" dir ;args]
            :env (merge {"GIT_TERMINAL_PROMPT" "0"
                         "GIT_AUTHOR_NAME" "nodecode" "GIT_AUTHOR_EMAIL" "organism@nodecode.local"
                         "GIT_COMMITTER_NAME" "nodecode" "GIT_COMMITTER_EMAIL" "organism@nodecode.local"
                         "PATH" (os/getenv "PATH") "HOME" (os/getenv "HOME")
                         "SYSTEMROOT" (os/getenv "SYSTEMROOT")}
                        (windows-environment))))

(defn- ssh-unasked
  "The GIT_SSH_COMMAND that keeps the ssh git runs from asking on the
  terminal: the operator's own (the variable, or core.sshCommand as DIR
  reads it) with BatchMode on, or plain ssh's; nil for a program that is
  not ssh, which is left as it is set."
  [dir]
  (def said (or (os/getenv "GIT_SSH_COMMAND")
                (let [r (util/run ["git" ;(if dir ["-C" dir] []) "config" "core.sshCommand"])]
                  (when (zero? (r :code)) (util/trim (r :out))))
                (unless (os/getenv "GIT_SSH") "ssh")))
  (when (and said (index-of (util/basename (first (string/split " " said))) ["ssh" "ssh.exe"]))
    (string said " -oBatchMode=yes")))

(defn remote
  "Run git with ARGS, a command that reads a remote (clone, pull), in DIR
  (nil: the working folder), in the operator's own environment, whose keys,
  helpers and proxy it needs: {:code :out :err}.  It never asks for a name,
  a password or a host key on the terminal, which a full-screen shell is
  drawing on, unless ASKS: a command line may.  STARTED as util/run's."
  [dir args &named asks started]
  (def env (os/environ))
  (unless asks
    (put env "GIT_TERMINAL_PROMPT" "0")
    (when-let [ssh (ssh-unasked dir)] (put env "GIT_SSH_COMMAND" ssh)))
  (util/run ["git" ;(if dir ["-C" dir] []) ;args] :env env :started started))

(def- git-hosts
  "The hosts whose repositories are named without https:// too, as an
  address copied from a page or a remote reads."
  ["github.com" "gitlab.com" "bitbucket.org" "codeberg.org"])

(defn- name-segment? [s]
  (and (not (empty? s)) (not (index-of s ["." ".."]))
       (peg/match ~(* (some (+ :w (set "._-"))) -1) s)))

(defn repository-address
  "TEXT, a repository's address as people paste one, read: {:text what was
  typed less its #REF, :scheme (\"https\", \"ssh\", \"file\"..., \"github\" for
  github:OWNER/REPO, nil for none), :url, :known whether its host is a
  known git host, :owner :repo :ref :path}, REF what #REF or a tree URL
  names, PATH the folder of it named after the repository; no :repo when it
  names none.  Nil when TEXT is no address: a path.
  A known host's repository is its https URL however it was pasted: with
  no https:// (unless its first part is a folder here) or http://, with
  www., as an SSH address (git@HOST:OWNER/REPO.git, ssh://git@HOST/...) or
  as a page's, its ?query dropped.  OWNER/REPO -- two parts, no more -- is
  GitHub's only where it can be no path: neither it nor its first folder is
  there (`projects/agnt' in a folder holding projects/ is a folder not
  there), read against BASE (default the working folder); it is :bare."
  [text &opt base]
  (def typed (string/trim (string text) " \t"))
  (def hash (string/find "#" typed))
  (def s (if hash (string/slice typed 0 hash) typed))
  (def ref (when hash (string/slice typed (inc hash))))
  (defn segments [s seps] (peg/match ~(any (+ (<- (some (if-not (set ,seps) 1))) 1)) s))
  (defn here? [p] (util/exists? (util/resolve-path p base)))
  # A known host as its URL names it, less a www.; nil for any other.
  (defn known [host]
    (def bare (if (string/has-prefix? "www." (string/ascii-lower host)) (string/slice host 4) host))
    (when (index-of (string/ascii-lower bare) git-hosts) bare))
  # The OWNER REPO of HOST, or the address as FALLBACK writes it, no :repo,
  # where they are no names.
  (defn address [scheme host fallback [owner repo] &opt ref-of path]
    (def ref (or ref ref-of))
    (def out @{:text s :scheme scheme :host host :known (truthy? (known host)) :url fallback})
    (when (and owner repo (all name-segment? [host owner repo ;(or path [])]) (or (nil? ref) (not (empty? ref))))
      (def repo (if (and (> (length repo) 4) (= ".git" (string/ascii-lower (string/slice repo -5)))) (string/slice repo 0 -5) repo))
      (merge-into out {:owner owner :repo repo :ref ref
                       :url (if (= "file" scheme) fallback (string "https://" host "/" owner "/" repo))
                       :path (when (and path (not (empty? path))) (string/join path "/"))}))
    out)
  # HOST's REST as its https URL reads it: OWNER/REPO, then a tree page's
  # REF and folder (GitLab's stands after a `-').
  (defn on-host [scheme host rest]
    (def rest (first (string/split "?" rest)))
    (def host (or (known host) host))
    (def [owner repo & more] (segments rest "/"))
    (def [page ref-of & folder] (if (= "-" (first more)) (slice more 1) more))
    (def tree (index-of page ["tree" "blob"]))
    (address scheme host (string "https://" host "/" (string/trim rest "/"))
             (if (or tree (nil? page)) [owner repo] []) (when tree ref-of) (when tree folder)))
  (def [scheme authority rest]
    (or (peg/match ~(* (<- (some (+ :w (set "+-.")))) "://" (<- (any (if-not "/" 1))) (<- (any 1))) s)
        (unless (here? s)
          (peg/match ~(* (/ (* (some (if-not (set "@:/") 1)) "@") "ssh") (<- (some (if-not (set ":/") 1))) ":" (<- (any 1))) s))
        [nil nil nil]))
  (def scheme (when scheme (string/ascii-lower scheme)))
  # An SSH address's user is git's, not the repository's.
  (def host (if (= "ssh" scheme) (last (string/split "@" authority)) authority))
  (def head (or (first (string/split "/" s)) ""))
  (cond
    (string/has-prefix? "github:" (string/ascii-lower s))
    (let [[owner repo & folder] (segments (string/slice s 7) "/")]
      (address "github" "github.com" (string "https://github.com/" (or owner "")) [owner repo] nil folder))
    (= "file" scheme)
    (let [parts (segments (string/slice s 7) "/\\")]
      (address scheme "local" s (if (>= (length parts) 2) (slice parts -3) [])))
    (= "https" scheme) (on-host scheme host rest)
    scheme (if (known host) (on-host scheme host rest) (address scheme host s []))
    (known head) (unless (here? head) (on-host nil head (string/slice s (length head))))
    (and (not (empty? s)) (not (index-of (s 0) [46 47 126])) (= 2 (length (segments s "/")))
         (not (here? s))
         (not (util/dir? (util/resolve-path head base))))
    (let [out (on-host nil "github.com" s)] (when (out :repo) (put out :bare true)))))

(defn unread-reason
  "Why the remote URL could not be read, from git's stderr ERR, in words for
  its reader: not there or not theirs to read, its host not reached, or no
  ssh here to read it with; nil when ERR says something else."
  [url err]
  (def e (string/ascii-lower err))
  (def host (or (first (peg/match '{:user (? (* (some (if-not (set "@/") 1)) "@"))
                                       :main (+ (* (some (if-not (set ":/") 1)) "://" :user (<- (some (if-not "/" 1))))
                                                (* :user (<- (some (if-not (set ":/") 1)))))}
                                     url)) url))
  (defn says [& words] (some |(string/find $ e) words))
  (cond
    (says "host key verification failed")
    (string "ssh does not know " host " yet: connect to it once with ssh in a terminal and accept its key")
    # Before the `not found' a shell also says of a missing program.
    (says "cannot run ssh" "ssh: not found" "ssh: command not found")
    "ssh is not installed here: use the repository's https:// address"
    (says "could not read username" "could not read password" "repository not found" "not found" "error: 404"
          "error: 401" "error: 403" "authentication failed" "permission denied (")
    "no such repository, or it is private"
    (says "unable to access" "could not resolve host" "failed to connect" "connect tunnel failed" "connect to host")
    (string host " could not be reached")))

(defn ok! [r what]
  (unless (zero? (r :code))
    (error (string "git " what ": " (util/trim (string (r :err) (r :out))))))
  r)

(defn repo? [dir] (util/dir? (util/path-join dir ".git")))

(defn ensure-repo [dir]
  (util/mkdirp dir)
  (unless (repo? dir)
    (ok! (git dir "init" "-q") "init")
    (ok! (git dir "config" "commit.gpgsign" "false") "config"))
  dir)

(defn head [dir]
  (when (repo? dir)
    (def r (git dir "rev-parse" "HEAD"))
    (when (zero? (r :code)) (util/trim (r :out)))))

(defn commit-all
  "Stage everything in DIR and commit with MESSAGE. Returns the new head, or
  the old one when there was nothing to commit."
  [dir message]
  (ensure-repo dir)
  (ok! (git dir "add" "-A") "add")
  (def status (git dir "status" "--porcelain"))
  (if (util/blank? (status :out))
    (head dir)
    (do
      (ok! (git dir "commit" "-q" "-m" message) "commit")
      (head dir))))

(defn restore-tree
  "Make DIR's files what commit SHA recorded, as one new commit forward."
  [dir sha message]
  (ok! (git dir "rm" "-r" "-q" "--cached" "--ignore-unmatch" ".") "rm")
  (each f (util/walk-files dir) (os/rm (util/path-join dir f)))
  (ok! (git dir "checkout" sha "--" ".") "checkout")
  (commit-all dir message))

(defn log-lines [dir &opt n]
  (def r (git dir "log" "--format=%h %s" "-n" (string (or n 20))))
  (if (zero? (r :code)) (filter |(not (util/blank? $)) (util/lines (r :out))) @[]))
