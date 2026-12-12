# watchdog-wedge.janet -- a process that wedges under the force-quit
# watchdog, for test-term.janet: run as `janet test/watchdog-wedge.janet
# MODE DEVICE`, it starts the guard reading its stdin, writing the restore
# bytes to DEVICE, says `ready', and then spins without yielding -- after
# arming the quit itself (MODE quit) or waiting for the parent's two Ctrl+C
# bytes (MODE pair).  Only the watchdog thread can end it.
#
# SPDX-License-Identifier: MIT

(import /nodecode/term/watchdog)

(defn main [_ mode device]
  (def g (watchdog/start :input (os/open "/dev/stdin" :r) :device device :stty false
                         :restore "restored" :force-after 0.4 :window 1))
  (unless g (eprint "no guard") (os/exit 9))
  (when (= mode "quit") (watchdog/arm-quit g))
  (print "ready")
  (flush)
  (ev/sleep 0)
  (while true))
