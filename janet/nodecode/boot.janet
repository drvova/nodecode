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
(import ./manual)
(import ./config)
(import ./eval-verbs)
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

(defn- note-config
  "Tell the operator what the shared config has to say, and in every shell
  WHY it no longer reads, when it stopped while this organism runs; nil
  once it reads again."
  [&opt why]
  (organism/notice (if why (string why " · using the settings from before") (config/start-notice))
                   :level (if why :error :warning) :key "shared config" :answer (truthy? why)))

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
                                @{"names" @[(info :name)] "name" (info :name) "kind" (string (info :kind))
                                  "path" (info :path)})))
  # A name forgotten is the tombstone an eviction stub's defined: clause
  # honours (upstream's organism.definition_forgotten).
  (put evolve/state :forget-hook
       (fn [info] (store/append (organism/store) (info :session) "organism.definition_forgotten"
                                @{"names" (array ;(info :names)) "operator" (info :operator)})))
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
  # Whichever way it came up: an image runs none of the folder's loading.
  (note-config)
  (set config/on-problem note-config)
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

(defn- first-sentence
  "DOC's first sentence on one line, white space collapsed: a period ends
  it when it closes a word."
  [text]
  (def flat (string/join (util/words (string/replace-all "\n" " " (string text))) " "))
  (def m (peg/match ~(* (<- (to (* (if-not " " 1) "." (+ " " -1)))) 2) flat))
  (if m (string (m 0) (string/slice flat (length (m 0)) (+ 2 (length (m 0))))) flat))

(defn help-index
  "The (help) index: every helper with the first sentence of its contract,
  then the topics."
  []
  (string "eval is the one tool; (help 'verb) prints a verb's contract, (help :topic) a topic.\nverbs\n"
          ;(seq [n :in (registry/names) :let [e (registry/entry n)] :when (= "helper" (e :module))]
             (string "  " n " - " (string/triml (first-sentence (or (get-in e [:binding :doc]) "(no docstring)"))) "\n"))
          "topics\n" (context/help-topic-lines)))

(defn help
  "The manual, from inside the organism. (help) is the index: every verb
  with the first sentence of its contract, then the topics. (help 'verb) is
  a verb's whole docstring; (help :topic) is a topic's text; (help 'name) on
  a memory or a skill you kept reads it from its file. A name the organism
  does not know answers the index so the next call can pick from it.
  Returns the text."
  [&opt what]
  (def topic (when (or (keyword? what) (string? what))
               (find |(= (string/ascii-lower (string what)) (string/ascii-lower (string ($ 0)))) (context/help-topics))))
  (cond
    (nil? what) (help-index)
    # a cell's text may be a function answering it now
    topic (or (organism/help-topic (topic 0)) (get topic 2) (get (manual/topic (topic 0)) 2)
              "(no text for this topic)")
    (let [name (string what)
          k (find |(= name ($ :name)) (layer/knowledge))]
      (cond
        k (do (try (knowledge/note-use (k :name) "view" :session (get (dyn :nc/ctx) :session-id)) ([_] nil))
            (string (k :summary) "\n\n" (k :body)))
        (registry/entry name) (or (get-in (registry/entry name) [:binding :doc])
                                  (evolve/definition-text name))
        (when-let [b (get (evolve/env) (symbol name))]
          (or (b :doc) (string name " is defined but carries no docstring; (definition-text '" name ") reads its body")))
        (string "no help for " (if (keyword? what) what (string/format "%j" what)) "; the index:\n" (help-index))))))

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
