# boot.janet -- bringing an organism up: the store, the floor, the cells,
# the layer, the generation; and bringing its evolved state back from disk
# live, for a rollback.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./json)
(import ./paths)
(import ./store)
(import ./registry)
(import ./evolve)
(import ./layer)
(import ./knowledge)
(import ./cells)
(import ./generations)
(import ./organism)
(import ./tasks)
(import ./exec)
(import ./turn)
(import ./context)
(import ./config)
(import ./verbs)
(import ./fork)
(import ./made-cells)

(def hooks
  "Seams later modules fill, each (fn [] ...):
    :seal     names what the binary ships, before anything evolves (freeze.janet);
    :restore  boots a saved snapshot in place of the folder when one was
              asked for, returning the boot report or nil (images.janet);
    :warm     boots the folder's published launch image, the report or nil;
              after a direct load, asks for one to be built (launch.janet)."
  @{})

(defn pristine? [] (= "1" (os/getenv "NODECODE_PRISTINE")))

(defn- organism-event [type payload]
  (store/append (organism/store) nil type payload))

(defn load-evolved
  "Load the cells, then the layer. Returns the boot report."
  []
  (def report @{:cells @[] :layer {:loaded @[] :skipped @[]}})
  (unless (pristine?)
    (cells/load-all)
    (put report :layer (evolve/boot-layer)))
  (put report :cells (cells/report))
  (put organism/state :boot report)
  report)

(defn reset-evolved!
  "Take every cell down and every definition back to what the binary shipped."
  []
  (each [name rec] (pairs (cells/state :cells)) (cells/unload-cell name))
  (table/clear (cells/state :cells))
  (each name (registry/names)
    (def e (registry/entry name))
    (if (e :shipped)
      (do (put e :hooks @{}) (put e :probation nil) (put e :base (get-in e [:shipped :value]))
        (registry/define! name (get-in e [:shipped :value]) :origin :shipped))
      (registry/forget! name))))

(defn reload-evolved!
  "Reset, then load cells and layer again from disk: the restart a rollback
  needs, without stopping the process."
  []
  (def floor (registry/floor-engaged?))
  (registry/lower-floor!)
  (reset-evolved!)
  (when floor (registry/engage-floor!))
  # The folder is what runs now, not a snapshot.
  (put organism/state :image nil)
  (load-evolved))

(defn start
  "Open the store at PATH (already owned) and bring the organism up."
  [path]
  (put organism/state :store (store/open path))
  # The turns the process before left running are marked resumable as the
  # store opens, and their sessions held until serve dispatches them
  # (turn/start-recovery), once the cells below are up.
  (turn/recover-interrupted-turns (organism/store))
  (put organism/state :resumable
       (turn/hold-resumable (turn/recoverable-interrupted-turns (organism/store))))
  # And the prompts their queues kept wait again behind them.
  (turn/restore-queues (organism/store))
  (put evolve/state :pristine (pristine?))
  (put evolve/state :keep-hook
       (fn [info] (store/append (organism/store) (info :session) "organism.definition_recorded"
                                @{"name" (info :name) "kind" (string (info :kind)) "path" (info :path)})))
  (util/mkdirp (paths/cells-dir))
  (evolve/env)
  (when-let [f (hooks :seal)] (f))
  (registry/engage-floor!)
  (organism-event "organism.floor_engaged" @{"pid" (os/getpid)})
  # A restore asked for (nodecode snapshots restore NAME) outranks the
  # folder: the saved organism is what the operator chose to boot.
  (def report (or (unless (pristine?) (when-let [f (hooks :restore)] (f)))
                  (unless (pristine?) (when-let [f (hooks :warm)] (f)))
                  (load-evolved)))
  (def gen (unless (pristine?) (generations/seal! "boot")))
  (organism-event "organism.loaded"
                  @{"version" organism/version "pristine" (pristine?)
                    "cells" (report :cells)
                    "layer_loaded" (length (get-in report [:layer :loaded]))
                    "layer_skipped" (get-in report [:layer :skipped])
                    "generation" (when gen (gen "n"))
                    "snapshot" (report :snapshot)})
  report)

# ------------------------------------------------------------- helpers

(defn rollback!
  "Restore generation N and reload the evolved state live."
  [n]
  (def changed (generations/restore! n))
  (reload-evolved!)
  (def g (generations/seal! (string "rollback to " n)))
  {:restored n :changes changed :generation (g "n") :cells (cells/report)})

(def topics
  {:eval "eval runs Janet forms in this process. Each form's value prints as => VALUE; only the last prints whole. A form running past yield_time_ms continues in the background: (eval-status N), (eval-await N), (eval-interrupt N). Use `strings` for text with quotes or newlines and read it with ($ \"name\")."
   :layer "Top-level defn/def/var/defmacro/define-hook forms are kept: one file each under ~/.nodecode/cells/<you>/, one git commit each, loaded at every start. (forget name) removes one; (revert 'name) puts back the previous definition live; (generations) and (rollback N) undo whole changes."
   :cells "A cell is a folder with cell.jdn and cell.janet. (define-cell name :hook [...] :tool [...] :provider [...] :command [...] :start fn) declares what it adds; (reload-cell \"name\") hot-reloads it; (cells) reports every folder."
   :fork "(fork \"task\" ...) forks this session once per task, at most 4; each fork holds this whole context and answers. Bounded by fork.seconds."
   :isolation "Set \"eval\": {\"isolation\": \"worker\", \"policy\": \"readonly\"} to evaluate in a separate, capability-dropped process. Policies: pure, readonly, offline, none."})

(defn help
  "(help) lists the helpers; (help :topic) explains one; (help 'name) reads a
  definition's documentation, or a kept memory or skill."
  [&opt what]
  (cond
    (nil? what)
    (string "Helpers:\n"
            (string/join (seq [n :in (registry/names) :let [e (registry/entry n)]
                               :when (= "helper" (e :module))]
                           (string "  " n (if-let [d (get-in e [:binding :doc])] (string " -- " (util/first-line d)) "")))
                         "\n")
            "\nTopics: " (string/join (map string [;(sort (keys topics)) ;(map first (organism/state :help-topics))]) " ")
            "\nShipped evolvables: " (string/join (seq [n :in (registry/names) :let [e (registry/entry n)]
                                                        :when (and (e :shipped) (not= "helper" (e :module)))] n) " "))
    (keyword? what) (or (topics what) (organism/help-topic what) (string "no topic " what))
    (let [name (string what)
          k (find |(= name ($ :name)) (layer/knowledge))]
      (cond
        k (do (try (knowledge/note-use (k :name) "view" :session (get (dyn :nc/ctx) :session-id)) ([_] nil))
            (string (k :summary) "\n\n" (k :body)))
        (registry/entry name) (or (get-in (registry/entry name) [:binding :doc])
                                  (evolve/definition-text name))
        (when-let [b (get (evolve/env) (symbol name))] (or (b :doc) (string name " has no documentation")))))))

(defn index
  "Kept memories and skills whose name, summary or body mention TEXT, in the
  order the use ledger ranks them (knowledge.janet): hot first, best first,
  then cold by name."
  [&opt text]
  (def t (string/ascii-lower (or text "")))
  (def rank (tabseq [[i [e hot]] :pairs (knowledge/ranked)] (e :name) [i hot]))
  (def found (seq [k :in (layer/knowledge)
                   :when (or (= t "") (some |(string/find t (string/ascii-lower (or $ ""))) [(k :name) (k :summary) (k :body)]))
                   :let [r (rank (string/ascii-lower (or (k :name) "")))]]
               [(if r (r 0) math/inf) {:name (k :name) :kind (k :kind) :type (k :type) :summary (k :summary)
                                       :hot (truthy? (and r (r 1)))}]))
  (map |($ 1) (sort-by |($ 0) found)))

(evolve/expose 'help help "Helpers, topics, and any definition's documentation.")
(evolve/expose 'index index "Find kept memories and skills.")
(evolve/expose 'generations (fn [] (map |{:n ($ "n") :at ($ "at") :version ($ "version") :reason ($ "reason")} (generations/all))) "The sealed generations.")
(evolve/expose 'rollback rollback! "Restore generation N, live.")
(evolve/expose 'notice (fn [text &named level key] (organism/notice text :level level :key key)) "Say something to every attached client.")
(evolve/expose 'config-get (fn [path] (config/redact (config/get-in path))) "Read the config at a path; secrets read as [set].")
(evolve/expose 'config-set config/config-set (get (dyn 'config/config-set) :doc))
(evolve/expose 'lower-floor (fn [&named session-id requested-by reason]
                              (unless (and session-id requested-by reason)
                                (error "lower-floor needs :session-id, :requested-by and :reason"))
                              (store/append (organism/store) session-id "organism.floor_lowered"
                                            @{"requested_by" requested-by "reason" reason})
                              (registry/lower-floor!)
                              "the floor is lowered: kernel names may be redefined") "Unlock the kernel.")
(evolve/expose 'tasks tasks/running "The organism's running tasks.")
(evolve/expose 'agents-md (fn [] (paths/home "AGENTS.md")) "The operator's rules file.")
(evolve/expose 'system-prompt-file (fn [] (paths/home "SYSTEM.md")) "The base prompt file.")
