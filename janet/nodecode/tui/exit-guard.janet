# exit-guard.janet -- Ctrl+C's double-press quit.
#
# SPDX-License-Identifier: MIT
#
# After prime-agent's exit_guard.rs and its session keys: Ctrl+C on a
# draft clears it (recallable with Up), and does nothing else; on an empty
# composer it stops a running turn and arms the guard, saying `Press
# ctrl+c again to quit' in the composer status; a second press inside the
# window quits.  Any other key disarms it.  Over an open dialog Ctrl+C is
# the dialog's Esc and arms nothing (tui/frame's handle-key).
#
# Narrowed: prime's reader-thread watchdog that force-quits a wedged
# runtime has no counterpart -- the loop that reads the second press is the
# loop that quits.

(import ./composer)

(def exit-window "Seconds the second Ctrl+C has to land." 1.5)

(def exit-hint "What the composer says while the guard is armed." "Press ctrl+c again to quit")

(var clock
  "(fn [] seconds): the guard's clock, a monotonic one; tests set their own."
  (fn [] (os/clock :monotonic)))

(defn set-clock! "Read time from F, (fn [] seconds); nil restores the monotonic clock." [f]
  (set clock (or f (fn [] (os/clock :monotonic)))))

(defn armed?
  "Whether a first press stands inside the window."
  [model]
  (when-let [at (model :exit-armed-at)]
    (< (- (clock) at) exit-window)))

(defn arm!
  "Record a first press and say the hint for the window's length."
  [model]
  (put model :exit-armed-at (clock))
  (composer/show-status model exit-hint)
  (when-let [s (model :composer-status)] (put s :for exit-window))
  nil)

(defn disarm!
  "Forget a first press and take its hint down."
  [model]
  (when (model :exit-armed-at)
    (put model :exit-armed-at nil)
    (when (= exit-hint (get (model :composer-status) :text))
      (composer/show-status model nil)))
  nil)
