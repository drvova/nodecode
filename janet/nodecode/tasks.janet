# tasks.janet -- supervised fibers: every long-lived piece of work the
# organism starts (a turn, a connection, a cell's loop) runs as a named task
# whose failure is caught, logged and reported, never lost and never fatal
# to the process.
#
# SPDX-License-Identifier: MIT

(import ./util)

(def state @{:next 0 :tasks @{} :log-fn nil})

(defn log [& parts]
  (def line (string (util/iso-time) " " ;parts))
  (if-let [f (state :log-fn)] (f line) (eprint line)))

(defn spawn
  "Run F in a supervised fiber named NAME. ON-ERROR receives a crash's error.
  Returns the task record {:id :name :fiber :status}."
  [name f &named on-error on-exit]
  (def id (++ (state :next)))
  (def task @{:id id :name name :status :running :started (util/now-ms)})
  (put-in state [:tasks id] task)
  (def fib
    (ev/go
      (fn []
        # A cancel that came before the fiber first ran waits in :pending
        # and is raised here, inside the try, so it ends as every cancel does.
        (put task :begun true)
        (def [ok v fib] (try [true (if-let [why (task :pending)] (error why) (f)) nil] ([e fib] [false e fib])))
        (put task :finished (util/now-ms))
        (put-in state [:tasks id] nil)
        (if ok
          (do (put task :status :done) (put task :value v))
          (do
            (put task :status (if (= v :nodecode/cancelled) :cancelled :failed))
            (put task :error v)
            (unless (= v :nodecode/cancelled)
              (log "task " name " failed: "
                   (if (and (dictionary? v) (v :provider-error)) (v :provider-error) (string/format "%s" v)))
              (when (and fib (os/getenv "NODECODE_DEBUG")) (debug/stacktrace fib v "  ")))
            (when on-error (try (on-error v) ([e] (log "on-error of " name ": " e))))))
        (when on-exit (try (on-exit task) ([e] (log "on-exit of " name ": " e)))))))
  (put task :fiber fib)
  task)

(defn cancel
  "Cancel TASK with WHY (default :nodecode/cancelled). A task whose fiber
  has not run yet is cancelled as it starts: a fiber cancelled before its
  first resume would raise outside its own handler, ending unreported."
  [task &opt why]
  (when (and task (= :running (task :status)))
    (def why (or why :nodecode/cancelled))
    (if (task :begun)
      (ev/cancel (task :fiber) why)
      (unless (task :pending) (put task :pending why)))
    true))

(defn running []
  (seq [t :in (sort-by |($ :id) (values (state :tasks)))]
    {:id (t :id) :name (t :name) :seconds (/ (- (util/now-ms) (t :started)) 1000)}))

(defn with-timeout
  "Run F; raise when it takes longer than SECONDS."
  [seconds f]
  (ev/with-deadline seconds (f)))

(defn gather-bounded
  "Call each thunk in THUNKS, at most N at a time, returning results in order.
  A thunk's error is returned as {:error e} in its place."
  [n thunks]
  (def results (array/new-filled (length thunks)))
  (def slots (ev/chan n))
  (def done (ev/chan (max 1 (length thunks))))
  (eachp [i th] thunks
    (ev/give slots true)
    (ev/go (fn []
             (put results i (try (th) ([e] {:error e})))
             (ev/take slots)
             (ev/give done i))))
  (repeat (length thunks) (ev/take done))
  results)
