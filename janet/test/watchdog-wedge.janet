# watchdog-wedge.janet -- a process that wedges under the force-quit
# watchdog, for test-term.janet: run as `janet test/watchdog-wedge.janet
# MODE DEVICE`, it starts the guard, says `ready', and then spins without
# yielding -- after arming the quit itself (MODE quit) or waiting for the
# parent's two Ctrl+C presses (MODE pair).  Only the watchdog thread can
# end it.  On POSIX the guard reads its stdin and writes the restore bytes
# to DEVICE; on Windows it reads the console, in raw mode as the TUI's,
# whose modes the forced exit must put back.
#
# SPDX-License-Identifier: MIT

(import /nodecode/term/watchdog)
(import /nodecode/term/terminal)
(import /nodecode/util)

(defn main [_ mode device]
  (def g (if util/windows?
           (do (terminal/enter-raw-mode)
             (watchdog/start :attributes (terminal/saved-attributes) :restore "restored"
                             :force-after 0.4 :window 1))
           (watchdog/start :input (os/open "/dev/stdin" :r) :device device :stty false
                           :restore "restored" :force-after 0.4 :window 1)))
  (unless g (eprint "no guard") (os/exit 9))
  (when (= mode "quit") (watchdog/arm-quit g))
  (print "ready")
  (flush)
  (ev/sleep 0)
  (while true))
