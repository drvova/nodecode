# slash.janet -- /import where no shell walks it: a room, the web page, the
# headless slash catalog.  Upstream import/api.lisp's RUN-SLASH,
# PREVIEW-DIALOG and SOURCES-DIALOG, and tui/setup.lisp's IMPORT-DIALOG
# (bare /import's offer of what to read).
#
# SPDX-License-Identifier: MIT
#
# A dialog here is the plain table cells.janet's list-dialog makes
# ({:dialog true :title :summary :context :rows}, a row {:kind :run :label
# :line :detail} or {:kind :ask ...}): the walk rides a slot of its own and
# reaches for no module it does not need.

(import ../organism)
(import ../util)
(import ./text)
(import ./worlds)
(import ./source)
(import ./sources)
(import ./plan)
(import ./api)

(defn- run-row [lbl line &opt detail] {:kind :run :label lbl :line line :detail detail})

(defn- dialog [&named title summary context rows]
  {:dialog true :title title :summary summary :context context :rows (or rows [])})

(defn import-dialog
  "/import typed alone: where to read from -- every agent found here, one of
  them, a folder or a repository -- each previewed before anything lands,
  and the repositories already held."
  []
  (def found (try (worlds/detect) ([_] [])))
  (dialog
    :title "Import"
    :summary "Another coding agent's home brought into this one: a preview first, nothing lands until you say so"
    :rows [(run-row "Every agent found here" "/import all"
                    (if (empty? found) "none found on this machine"
                      (text/and-list (map |(get-in $ [:world :label]) found))))
           ;(seq [row :in found :let [w (row :world)]]
              (run-row (w :label) (string "/import " (w :name))
                       (if-let [root (first (or (w :roots) []))] (string "~/" root) "")))
           {:kind :ask :label "A folder or a repository" :what "Source" :line "/import --source"
            :detail "another home at a path, or skills and MCP servers from git"
            :placeholder "a path, OWNER/REPO or an https URL" :verb "preview"}
           (run-row "Repositories held" "/import --sources" "what each brought, and the way to take one back")]))

(defn sources-dialog
  "The dialog `--sources' answers: a row each repository held, taking it
  back; nil when none is."
  [settings]
  (def rows (sources/source-folders settings))
  (unless (empty? rows)
    (dialog :title "Repositories held"
            :summary "Each one's skills and the MCP servers it declares"
            :rows (seq [[lbl] :in rows]
                    (run-row (string "Take back " lbl) (string "/import --remove " lbl)
                             "its skills and servers go, and its folder")))))

(defn preview-dialog
  "The dialog a preview of PLAN answers, LINE the words /import read for it:
  the rows that land it -- as planned, over what this home already has, the
  foreign gateway left running -- and, while it brings more than one kind,
  the rows that preview one kind alone."
  [p line &named overwrite takeover only]
  (def head (if (empty? line) "/import all" (string "/import " line)))
  (def kinds (seq [k :in plan/kinds
                   :when (find |(and (= k ($ :kind)) (= "imported" ($ :status))) (p :items))]
               k))
  (def held (find |(index-of ($ :status) ["skipped" "conflict"]) (p :items)))
  (def unit (and takeover (plan/plan-takeover-unit p)
                 (some |(get-in $ [:detail :bot]) (p :items))
                 (plan/plan-takeover-unit p)))
  (dialog
    :title "Import" :context (plan/plan-source-line p) :summary (plan/summary-line p)
    :rows [(run-row "Bring it over" (string head " --yes") "everything the preview lists, keys and tokens with it")
           ;(if (and held (not overwrite))
              [(run-row "Bring it over, replacing what is here" (string head " --overwrite --yes")
                        "what this home already has gives way to what the import brings")] [])
           ;(if unit
              [(run-row (string "Bring it over, leaving " unit " running") (string head " --keep-running --yes")
                        "its bots answer from here once it stops")] [])
           ;(if (and (> (length kinds) 1) (nil? only))
              (seq [k :in kinds] (run-row (string "Only its " k) (string head " --only " k) "previewed alone first"))
              [])]))

(defn run-slash
  "The answer to one /import, [TEXT DIALOG]: the summary line and where the
  report file is, said as a notice too, and a preview's dialog, whose rows
  land it; `--sources' lists the repositories held, its dialog's rows each
  taking one back, and `--remove LABEL' takes one back.  `all', the line
  bare /import's first row runs, reads every world, as naming none does.
  ST is the store the sessions land in."
  [args st]
  (def settings (api/settings st))
  (def words (filter |(not (empty? $)) (string/split " " (string/trim (or args "")))))
  (var head (first words))
  (var rest (array/slice words 1))
  (cond
    (= head "--sources") [(sources/sources settings) (sources-dialog settings)]
    (= head "--remove") [(sources/remove-source (or (first rest) (text/fail "--remove needs a source's label")) settings) nil]
    (do
      (var src nil) (var overwrite false) (var takeover true) (var only nil) (var yes false)
      (when (= head "all") (set head nil))
      (if (and head (not (string/has-prefix? "--" head)))
        (do (unless (or (worlds/find-world head) (try (source/parse-source head) ([_] nil)))
              (text/fail head " is not a world this build knows (" (string/join (worlds/world-names) ", ")
                         ") nor a repository (OWNER/REPO, an https URL)"))
            (set src head))
        (when head (set rest (array/slice words 0))))
      (while (not (empty? rest))
        (def w (rest 0))
        (array/remove rest 0)
        (defn take [why] (def v (or (first rest) (text/fail why))) (array/remove rest 0) v)
        (case w
          "--source" (set src (take "--source needs a PATH or a repository"))
          "--only" (set only (take "--only needs KINDS, comma-separated"))
          "--overwrite" (set overwrite true)
          "--keep-running" (set takeover false)
          "--yes" (set yes true)
          "--dry-run" (set yes false)
          (text/fail "unknown word " w ": /import alone offers what it reads")))
      (def p (api/run-import :src src :overwrite overwrite :keep-running (not takeover)
                             :only only :apply yes :store st))
      (def report (when (p :report-path) (string "the report is in " (util/home-abbreviated (p :report-path)))))
      # The report is a file, and the notice and the text say where.
      (organism/notice (if report
                         (string "import " (plan/plan-source-line p) (if (p :applied) "" " (dry run)") ": "
                                 (plan/summary-line p) " — " report)
                         (plan/report-text p))
                       :level :info)
      (if yes
        [(string "import " (plan/plan-source-line p) ": " (plan/summary-line p) (if report (string " — " report) "")) nil]
        [(string "import " (plan/plan-source-line p) " (dry run): " (plan/summary-line p) (if report (string " — " report) ""))
         (preview-dialog p (string/trim (or args "")) :overwrite overwrite :takeover takeover :only only)]))))
