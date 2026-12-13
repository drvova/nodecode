# file-lock.janet -- flock(1) for scripts, through the port's own lock.
#
# SPDX-License-Identifier: MIT
#
# A team's scripts (cells/team, the channel kit's board promote) took
# flock(1) to serialize their writers.  Git for Windows' MinGit has no flock
# (its busybox lacks it), so the scripts ask this executable instead:
#
#   nodecode lock FILE COMMAND     hold FILE's lock while the shell runs COMMAND
#   nodecode append FILE LINE      append LINE and a newline to FILE, one write
#                                  under FILE.lock
#
# The lock is ncsys's (fcntl on POSIX, LockFileEx on Windows): the system
# frees it when its holder exits, however it exits, as flock's is.  A
# waiter asks again every 20 ms, as long as it takes, as flock(1) waits.

(import ./sys)
(import ./util)

(def retry-seconds "How long a waiter sleeps between asks." 0.02)

(defn acquire
  "FILE's lock, waited for: the lock, held until `sys/unlock` or this
  process ends."
  [file]
  (var lock nil)
  (while (nil? (set lock (sys/try-lock (string file))))
    (ev/sleep retry-seconds))
  lock)

(defn with-lock
  "Call F holding FILE's lock; its answer."
  [file f]
  (def lock (acquire file))
  (defer (sys/unlock lock) (f)))

(defn append-line
  "LINE and a newline appended to FILE in one write, under FILE.lock: two
  writers never interleave and no line lands cut."
  [file line]
  (with-lock (string file ".lock")
             (fn []
               (with [f (file/open file :ab)]
                 (file/write f (string line "\n"))
                 (file/flush f))))
  nil)

(defn lock-main
  "The `lock' verb: run COMMAND through the shell (util/shell-argv: Git for
  Windows' sh.exe there) while holding FILE's lock; its exit code."
  [file command]
  (with-lock file (fn [] (os/execute (util/shell-argv command) :p))))

(defn append-main
  "The `append' verb: LINE appended to FILE under FILE.lock; 0."
  [file line]
  (append-line file line)
  0)
