# console-less.janet -- run ARGV with no console, on this process's
# standard handles: what a shell started from a service or a GUI has, and
# what a CI runner's hidden console otherwise stands in the way of (a shell
# with a console reads its lines there, not from its piped stdin).
# Windows only; exits once ARGV's process has ended.
#
#   janet test/console-less.janet PROGRAM ARG ...
#
# SPDX-License-Identifier: MIT

(import /nodecode/sys)
(import /nodecode/util)

(defn main [_ & argv]
  (sys/console-free)
  (def pid (sys/start-successor argv))
  (while (util/pid-live? pid) (ev/sleep 0.1)))
