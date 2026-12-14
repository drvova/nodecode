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
# The force-quit half is term/watchdog.janet, under the program loop: an
# OS thread that reads the terminal sees the pair even while a fiber spins
# and the loop never runs, and once quit is decided (here, Ctrl+Q, Ctrl+D,
# /exit) the process is gone within its window, the terminal handed back.

(import ./composer)
(import ../term/watchdog)

(def exit-window "Seconds the second Ctrl+C has to land: the watchdog's pair window." watchdog/pair-window)

(def exit-hint "What the composer says while the guard is armed." "Press ctrl+c again to quit")

(def stop-hint "What it says when the press also stopped a running turn." "Stopping the turn · ctrl+c again quits")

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
  "Record a first press and say HINT (the Ctrl+C one by default) for the
  window's length."
  [model &opt hint]
  (def hint (or hint exit-hint))
  (put model :exit-armed-at (clock))
  (put model :exit-hint hint)
  (composer/show-status model hint)
  # Shown under a draft too: the second press must never come as a surprise.
  (when-let [s (model :composer-status)] (put s :for exit-window) (put s :held true))
  nil)

(def stopped-hint "What it says once the stopped turn has ended, still armed." "Stopped · ctrl+c again quits")

(defn note-stopped!
  "The turn ended stopped: an armed guard's stop hint turns past tense,
  else a plain \"Stopped\" (Esc arms nothing, and said nothing)."
  [model]
  (if (and (armed? model) (= stop-hint (model :exit-hint)))
    (do (put model :exit-hint stopped-hint)
      (when-let [s (model :composer-status)]
        (when (= stop-hint (s :text)) (put s :text stopped-hint))))
    (unless (armed? model) (composer/show-status model "Stopped")))
  nil)

(defn disarm!
  "Forget a first press and take its hint down."
  [model]
  (when (model :exit-armed-at)
    (put model :exit-armed-at nil)
    (when (= (or (model :exit-hint) exit-hint) (get (model :composer-status) :text))
      (composer/show-status model nil)))
  nil)
