# api.janet -- `nodecode import': read another coding agent's home into this one.
#
# SPDX-License-Identifier: MIT
#
#   nodecode import [WORLD] [--source PATH] [--only KINDS] [--dry-run]
#                   [--overwrite] [--keep-running] [--yes]
#
# The verbs are plain functions answering a string: `worlds' lists the homes
# on the box, `scan' is the dry run's report, `run-import' plans and, asked
# to, applies.  The command prints the plan as its report and lands it on
# --yes, or when the operator says so at the terminal; --dry-run never
# lands.  Naming no world reads every world the box carries and merges them.
#
# The import writes this home's config, auth.json, knowledge cells and
# store.  With an organism serving the home, the command asks it to run the
# import (the admin op `import'), so its store and its config cache stay its
# own; with none, the command takes the store's lock for the length of the
# import.

(import ../util)
(import ../json)
(import ../paths)
(import ../config)
(import ./text)
(import ./worlds)
(import ./plan)
(import ./takeover)

(def usage-line "[WORLD] [--source PATH] [--only KINDS] [--dry-run] [--overwrite] [--keep-running] [--yes]")

(def help
  (string
    "nodecode import " usage-line "\n\n"
    "Read another coding agent's home into this one; a preview until --yes.\n\n"
    "Providers, standing instructions, memory, skills, the use ledgers the index ranks by, MCP servers, channels, cron jobs, sessions and profiles, "
    "each through the module that owns it, keys and tokens with them. WORLD names one harness to read ("
    (string/join (worlds/world-names) ", ") "); naming none reads every coding-agent home on this box and "
    "merges them, newest first, with an existing fact here always winning. --source reads a home at a path "
    "instead, or a repository's skills and MCP servers (OWNER/REPO, an https URL, #REF pinning a branch, tag "
    "or commit); --only names the kinds, comma-separated; --overwrite replaces what is already here. Skills are "
    "linked, each folder of them one link in the linked-skills cell, so each SKILL.md is read where it is and an "
    "edit in the other harness shows here at once. A foreign gateway polling the same bots is stopped and "
    "disabled so they answer from here (the report names the command that gives them back); --keep-running "
    "leaves it running, and its bots land off and come on by themselves once it stops. --dry-run prints the "
    "preview and writes nothing but the report; --yes applies it without asking.\n\n"
    "nodecode import --sources lists the repositories an import holds skills and MCP servers from; "
    "--remove LABEL takes one back: its links, the servers it declares as configured here, and its folder."))

(defn settings
  "The settings an import runs on: this home, the `import' section's
  session_budget (how many conversations one plan carries, newest first),
  and the store the sessions land in."
  [&opt st]
  (def budget (config/get-in ["import" "session_budget"]))
  {:home (paths/home)
   :session-budget (if (and (int? budget) (>= budget 1)) budget 200)
   :store st})

(defn run-import
  "The plan for SRC, applied when APPLY -- and then the watch started for
  any bot it held for a running foreign gateway; the report written.
  KEEP-RUNNING leaves a foreign gateway polling the bots running.  Answers
  the plan.  A relative SRC is read against BASE."
  [&named src base overwrite only without apply store keep-running progress]
  (def p (plan/make-plan (settings store) :src src :base base :overwrite overwrite :only only :without without
                         :keep-running keep-running))
  (when apply
    (plan/apply-plan p progress)
    (takeover/*start-watch*))
  (plan/write-report p plan/report-text)
  p)

(defn worlds
  "Every coding-agent home on this box, most recently used first, one line each."
  []
  (def found (worlds/detect))
  (if (empty? found)
    "no coding-agent home found on this box"
    (string/join (seq [row :in found]
                   (string/format "%-30s%-30s%s" ((row :world) :name) (row :root)
                                  (if (row :last-used) (text/iso-time (row :last-used)) "")))
                 "\n")))

(defn scan
  "What an import of SRC would do, as the report; nothing is written but it."
  [&named src only]
  (plan/report-text (run-import :src src :only only)))

# --- the command line -----------------------------------------------------------

(defn request-of
  "The command line's WORDS (after `import') and FLAGS (a table holding
  :source :only :dry-run :overwrite :keep-running :yes) as a request, or an
  error carrying the usage refusal."
  [words flags]
  (when (> (length words) 1)
    (error (string "import reads one world: nodecode import " usage-line)))
  (def named (get words 0))
  (when (and named (not (flags :source)) (not (worlds/find-world named)))
    (error (string/format "%j is not a world this build reads (%s); name a home at a path with --source: nodecode import %s"
                          named (string/join (worlds/world-names) ", ") usage-line)))
  # --source names the home; it wins over WORLD.
  @{:source (or (flags :source) named)
    :only (flags :only)
    :dry-run (truthy? (flags :dry-run))
    :overwrite (truthy? (flags :overwrite))
    :keep-running (truthy? (flags :keep-running))
    :yes (truthy? (flags :yes))})

(defn run-request
  "Run REQUEST (string keys over the wire, or keywords) on store ST, nil
  when none is open; APPLY lands it. Answers the report text -- the plan's
  JSON when REQUEST asks for json; an error answers `import: ' and why."
  [request st apply]
  (defn field [k] (or (get request k) (get request (string k))))
  (def p (run-import :src (field :source) :base (field :base) :overwrite (truthy? (field :overwrite))
                     :keep-running (truthy? (or (field :keep_running) (field :keep-running)))
                     :only (field :only) :without (field :without) :apply apply :store st))
  # A request asking for JSON (the setup walk's) gets the route's answer,
  # the report in it.
  (if (field :json) (json/encode (plan/plan-json p)) (plan/report-text p)))

(defn wire-request
  "REQUEST as the admin op's JSON argument."
  [request]
  @{"source" (request :source) "only" (request :only) "overwrite" (request :overwrite)
    "keep_running" (request :keep-running)})

(defn admin-op
  "The organism's side of `nodecode import': ARGS is [request apply?]; the
  import runs on the organism's store, ST."
  [args st]
  (try (run-request (get args 0 {}) st (truthy? (get args 1)))
    ([e] (error (text/error-text e)))))

(defn command
  "Run REQUEST from the command line. CALL runs the admin op [request
  apply?] on the organism serving this home and answers [ok text], or is nil
  when none runs; LOCAL runs it here and answers the same. ASK asks the
  operator whether to land the preview: true, false, or nil when there is no
  terminal. Answers [exit-code text]."
  [request &named call local ask]
  (def runner (or call local))
  (defn run [apply]
    (runner [(wire-request request) apply]))
  (cond
    (request :dry-run) (let [[ok t] (run false)] [(if ok 0 1) t])
    (request :yes) (let [[ok t] (run true)] [(if ok 0 1) t])
    (let [[ok t] (run false)]
      (if (not ok) [1 t]
        (do (print t) (flush)
          (case (and ask (ask))
            true (let [[ok2 t2] (run true)] [(if ok2 0 1) t2])
            false [0 "nothing was imported"]
            [0 "a preview: nothing was imported; run it again with --yes to bring it over"]))))))
