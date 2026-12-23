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
  window's length.  LINE: the typed command that armed it (/exit), put
  back in the composer: Enter on it is the second press."
  [model &opt hint &named line]
  (def hint (or hint exit-hint))
  (put model :exit-armed-at (clock))
  (put model :exit-armed-line line)
  (put model :exit-hint hint)
  (composer/show-status model hint)
  # Shown under a draft too: the second press must never come as a surprise.
  (when-let [s (model :composer-status)] (put s :for exit-window) (put s :held true))
  nil)

(defn running-turn-hint
  "What a quit says first while a turn runs that it would stop, or while a
  /backup of this shell's is being made (:backing-up), or nil: a turn is
  this session's, or one in a session this shell left mid-turn (a /clear,
  a switch) that the organism still runs (:running-sessions, its activity).
  AGAIN is the second press, as said (`/exit', `press ctrl+q')."
  [model again]
  (def tail (string ": " again " again to quit and stop it"))
  (def left (when-let [running (model :running-sessions)]
              (find |(and (not= $ (model :session-id)) (find (fn [r] (= $ (get r "id"))) running))
                    (sort (keys (or (model :left-running) {}))))))
  (cond (model :turn-in-flight) (string "A turn is running" tail)
        left (let [title (get-in model [:left-running left])]
               (if (empty? title)
                 (string "A turn is running in another session" tail)
                 (composer/titled-status model "A turn is running in “" title (string "”" tail)
                                         (string "A turn is running in another session" tail))))
        (model :backing-up) (string "A backup is being made: " again " again to quit, and it is finished all the same")))

(defn armed-over?
  "Whether the guard stands armed by the typed command DRAFT, still as it
  was put back: Enter on it is the second press, and keeps the guard."
  [model draft]
  (and (armed? model) (model :exit-armed-line) (= draft (model :exit-armed-line))))

(def stopped-hint "What it says once the stopped turn has ended, still armed." "Stopped · ctrl+c again quits")

(defn note-stopped!
  "The turn ended stopped: an armed guard's stop hint turns past tense.
  Esc arms nothing and the composer says nothing: the answer's `Stopped.'
  and the turn's `Stopped after' already do."
  [model]
  (when (and (armed? model) (= stop-hint (model :exit-hint)))
    (put model :exit-hint stopped-hint)
    (when-let [s (model :composer-status)]
      (when (= stop-hint (s :text)) (put s :text stopped-hint))))
  nil)

(defn disarm!
  "Forget a first press and take its hint down."
  [model]
  (when (model :exit-armed-at)
    (put model :exit-armed-at nil)
    (when (= (or (model :exit-hint) exit-hint) (get (model :composer-status) :text))
      (composer/show-status model nil)))
  nil)
