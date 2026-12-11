# cron -- prompts that run on a schedule.
#
# Config: "cron": {"jobs": [{"name": "standup", "every_seconds": 86400,
#                            "prompt": "summarise yesterday's commits", "cwd": "~/src/app"}]}
# Each job runs in a fiber of its own; a fire starts a turn in a session the
# job keeps for its life.  Stopping the cell cancels every job's fiber.

(var jobs @[])

(defn run-job [job]
  (def every (max 60 (or (get job "every_seconds") 3600)))
  (var sid nil)
  (try
    (forever
      (ev/sleep every)
      (unless sid (set sid (new-session :cwd (get job "cwd"))))
      (submit sid (or (get job "prompt") "(empty cron prompt)")))
    ([e] e)))

(define-cell cron
  :section ["cron"]
  :command ["cron" (fn [args sid] (string/join (map |(string (get $ "name") " every " (get $ "every_seconds") "s") jobs) "\n")) "The scheduled jobs"]
  :start (fn [cfg]
           (set jobs (or (get cfg "jobs") @[]))
           (def fibers (seq [job :in jobs] (ev/go (fn [] (run-job job)))))
           (fn [] (each f fibers (ev/cancel f :stopped)))))
