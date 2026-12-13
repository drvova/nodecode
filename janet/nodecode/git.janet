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
