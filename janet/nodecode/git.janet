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

(defn unread-reason
  "Why the remote URL could not be read, from git's stderr ERR, in words for
  its reader: not there or not theirs to read, or its host not reached; nil
  when ERR says something else."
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
