# console-events.janet -- the Windows console's control events, read as
# POSIX reads its signals.
#
# SPDX-License-Identifier: MIT
#
# POSIX tells a terminal program of Ctrl-C by SIGINT and of its terminal
# going away by SIGHUP, which os/sigaction catches.  Windows has no signals
# Janet can catch: the console calls a control handler instead, on a thread
# of its own, with CTRL_C_EVENT, CTRL_BREAK_EVENT, CTRL_CLOSE_EVENT (the
# window closed), CTRL_LOGOFF_EVENT or CTRL_SHUTDOWN_EVENT, and by default
# ends the process.  native/ncsys.c's win-native-rest block installs that
# handler (sys/console-ctrl-arm): it counts the interrupts and holds a
# closing console open while this process winds down; a fiber here takes
# what it counted (sys/console-ctrl-take) every tenth of a second and hands
# each event to the program, which answers it as its POSIX signal handler
# answers SIGINT or SIGHUP.

(import ../sys)
(import ../util)

(def poll-seconds "How often the counted events are taken." 0.1)

(def hold-ms
  "How long a closing console is held open for the program to finish:
  under the five seconds Windows allows a handler before it ends the
  process regardless."
  4500)

(defn watch
  "On Windows, take the console's control events from here on and call
  ON-EVENT with each, in a fiber: :interrupt for a Ctrl-C or Ctrl-Break,
  then :close, :logoff or :shutdown, once, when the console is ending
  (Windows ends the process once ON-EVENT's work is done or after
  `hold-ms`).  Returns a function that stops the watch and gives the
  console its default handling back; nil off Windows or without a console,
  where nothing is watched."
  [on-event]
  (when (and util/windows? (try (sys/console-ctrl-arm hold-ms) ([_] false)))
    (var ending false)
    (def fiber
      (util/go-stoppable (fn []
                        (forever
                          (ev/sleep poll-seconds)
                          (each e (sys/console-ctrl-take)
                            (if (= e :interrupt)
                              (on-event e)
                              (unless ending
                                (set ending true)
                                (on-event e))))))))
    (fn []
      (util/stop-fiber fiber)
      (try (sys/console-ctrl-disarm) ([_] nil))
      nil)))

(defn done
  "What a closing console waited for is done: Windows may end the process."
  []
  (when util/windows? (try (sys/console-ctrl-done) ([_] nil))))
