# cell-panels.janet -- /mcp and /cron as sheets in the middle of the window:
# the MCP servers and the cron jobs, each laid open beside the list.
#
# SPDX-License-Identifier: MIT
#
# Port of the panels the cells hub's nodecode-mcp (cell.lisp servers-panel,
# server-panel) and nodecode-cron (cell.lisp panel, record-panel) answer on
# a bare /mcp and /cron, over the list sheet (tui/sheet.janet
# open-list-sheet) and the cells' own routes: /api/mcp and /api/cron/jobs,
# so the sheet, the web page and the verbs the model calls move the one
# registry.  /mcp lists the configured servers, a ● on the ready ones, the
# chosen one laid open (its state, tools, error, sign-in, log); Enter
# restarts it, l signs it in, o signs it out, t tests it.  /cron lists the
# jobs in the summary's order, marked by how each stands, the chosen one's
# record beside it; Space pauses or resumes, Enter runs it now, x removes it
# after a confirm.  Each answer flashes on the key row.
#
# Narrowed, said here: a server's on/off switch is the config's
# (mcp.servers.NAME.enabled; /mcp on|off NAME in the line shell), since
# /api/mcp has no switch op upstream either; a pasted sign-in address goes
# through /mcp login NAME ADDRESS.

(import ./sheet)
(import ../util)
(import ./dialog)

(var api-call "(fn [model method path body then]): tui/commands' control-surface call." nil)


# -------------------------------------------------------------------- /mcp

(defn server-line
  "A server as /mcp's status says it: name, state, its tools or why not."
  [r]
  (def state (r "state"))
  (string (r "name") " " (if (= state "disabled") "off" state)
          (if (index-of state ["ready" "idle"]) (string " " (util/plural (or (r "tools") 0) "tool")) "")
          (if (and (index-of state ["error" "refused" "closed"]) (r "error")) (string " (" (util/one-line (r "error") :cap 160) ")") "")))

(defn server-items
  "A GET /api/mcp answer as the sheet's items: a row per configured server."
  [answer]
  (seq [r :in (or (get answer "servers") [])]
    (def state (r "state"))
    @{:label (r "name") :value (r "name") :row r :search (string state " " (string/join (or (r "tool_names") []) " "))
      :badge (case state
               "ready" ["●" :success]
               "idle" ["idle" :muted]
               "disabled" ["off" :muted]
               "starting" ["starting" :muted]
               "error" ["error" :danger]
               "refused" ["refused" :danger]
               "closed" ["closed" :danger]
               [state :muted])}))

(defn server-detail
  "The chosen server laid open: how it stands, its tools, its error, its
  sign-in, its log."
  [item]
  (def r (item :row))
  [[(server-line r) :foreground] ["" nil]
   [(string "Transport: " (or (r "transport") "stdio")) :muted]
   ;(if-let [ms (r "connect_ms")] [[(string "Connected in " ms " ms" (if-let [l (r "list_ms")] (string ", tools listed in " l " ms") "")) :muted]] [])
   ;(if-let [e (r "error")] [["" nil] ["Error" :danger] [e :danger]] [])
   ;(if-let [u (r "sign_in")] [["" nil] ["Sign in at" :foreground] [u :muted]] [])
   ;(let [tools (or (r "tool_list") [])]
      (if (empty? tools) []
        [["" nil] [(string "Tools (" (length tools) ")") :foreground]
         ;(seq [t :in tools] [(string "  " (t "name") (if (empty? (or (t "about") "")) "" (string " -- " (t "about")))) :muted])]))
   ;(if-let [l (r "log")] [["" nil] [(string "Log: " (util/home-abbreviated l)) :muted]] [])])

(defn open-mcp-sheet
  "/mcp: every configured server, the chosen one laid open."
  [model]
  (def s (sheet/open-list-sheet model "MCP" @[] server-detail
                                [["enter" "restart"] ["t" "test"] ["l" "sign in"] ["o" "sign out"] ["esc" "close"]]
                                :empty-label "Reading the servers…" :search-placeholder "Type to search servers…"))
  (defn load [model answer]
    (when (= s (dialog/current model))
      (if (answer :error)
        (put s :empty-label (string "MCP: " (answer :error)))
        (let [items (server-items answer)]
          (put s :items items)
          (put s :title (string "MCP (" (length items) ")"))
          (put s :empty-label "No servers configured: mcp.servers in config.jsonc")
          (sheet/list-sheet-move s 0)))))
  (defn act [model s body saying then]
    (sheet/sheet-call model s (fn [] nil)
                      (fn [model _]
                        (api-call model "POST" "/api/mcp" body
                                  (fn [model v]
                                    (if (v :error) (sheet/sheet-flash s (v :error) :danger :stays true)
                                      (do (then v)
                                        (api-call model "GET" "/api/mcp" nil load))))))
                      saying))
  (defn said [v] (sheet/sheet-flash s (string "MCP: " (or (v "text") "done")) :success :stays true))
  (put s :on-enter (fn [model s item]
                     (act model s {"op" "restart" "name" (item :value)} (string "Restarting " (item :value) "…") said)))
  (put s :on-key (fn [model s k]
                   (def item (sheet/list-sheet-chosen s))
                   (when (and item (zero? (length (s :query))) (index-of (k :code) ["t" "l" "o"]))
                     (def name (item :value))
                     (case (k :code)
                       "t" (act model s {"op" "test" "name" name} (string "Testing " name "…")
                                (fn [v] (def t (v "test"))
                                  (if (t "ok")
                                    (sheet/sheet-flash s (string name ": answers, " (util/plural (length (or (t "tools") [])) "tool")
                                                                 (if (t "connect_ms") (string " in " (t "connect_ms") " ms") ""))
                                                       :success :stays true)
                                    (sheet/sheet-flash s (string name ": " (or (t "error") "no answer")) :danger :stays true))))
                       "l" (act model s {"op" "login" "name" name} (string "Signing " name " in…") said)
                       "o" (act model s {"op" "logout" "name" name} (string "Signing " name " out…") said))
                     true)))
  (put s :refresh (fn [model] (api-call model "GET" "/api/mcp" nil load)))
  ((s :refresh) model)
  nil)

# ------------------------------------------------------------------- /cron

(defn- local-text [unix]
  (def d (os/date unix true))
  (string/format "%04d-%02d-%02d %02d:%02d" (d :year) (inc (d :month)) (inc (d :month-day)) (d :hours) (d :minutes)))

(defn- left-text [unix at]
  (def d (- unix at))
  (cond (< (math/abs d) 60) "now" (pos? d) (string "in " (util/duration-text d)) (string (util/duration-text (- d)) " ago")))

(defn- last-phrase [r]
  (if-let [l (r "last")]
    (string "last " (l "status") " " (string/slice (local-text (l "at")) 5))
    "never fired"))

(defn job-mark
  "[MARK TONE]: a job in the panel's mark column -- paused, done, its last
  fire gone wrong, else waiting on its next."
  [r]
  (cond (= "paused" (r "state")) ["‖" :muted]
        (= "done" (r "state")) ["·" :muted]
        (index-of (get-in r ["last" "status"]) ["failed" "cancelled" "missed"]) ["!" :danger]
        ["●" :success]))

(def- summary-rank {"active" 0 "paused" 1 "done" 2})

(defn job-items
  "A GET /api/cron/jobs answer as the sheet's items, in the summary's
  order: active by next fire, then paused, then done."
  [answer at]
  (def jobs (sorted-by |[(get summary-rank ($ "state") 3) (or ($ "next_at") 0) ($ "id")] (or (get answer "jobs") [])))
  (seq [r :in jobs]
    @{:label (r "id") :value (r "id") :row r :at at
      :search (string (get-in r ["schedule" "display"]) " " (r "name") " " (r "prompt"))
      :badge (job-mark r)}))

(defn job-detail
  "The chosen job's record: a fact a line, then the prompt."
  [item]
  (def r (item :row))
  (def at (item :at))
  (defn fact [k text] [(string/format "%-9s%s" k text) :muted])
  (defn lead [k] (string/format "%-9s" k))
  [(fact "state" (string (r "state") " · fired " (util/plural (or (r "fires") 0) "time")))
   (fact "schedule" (get-in r ["schedule" "display"]))
   (fact "next" (if (and (= "active" (r "state")) (r "next_at"))
                  (string (local-text (r "next_at")) " (" (left-text (r "next_at") at) ")")
                  (string "- (" (r "state") ")")))
   (fact "last" (string (last-phrase r) (if-let [l (get-in r ["last" "line"])] (string " " (util/one-line l :cap 120)) "")))
   # The folder is cut by its end to the pane, never broken mid-name.
   ;(if-let [d (r "cwd")] [[(lead "folder") :muted (util/home-abbreviated d)]] [])
   (fact "session" (r "session"))
   ;(if-let [t (r "timeout")] [(fact "timeout" (util/duration-text t))] [])
   ;(if-let [c (r "check")] [(fact "check" c)] [])
   ;(if-let [o (r "origin")] [(fact "from" o)] [])
   ;(if-let [rep (r "report")] [(fact "report" (string "waiting to be sent since " (local-text (rep "at"))))] [])
   ["" nil]
   ["Prompt" :foreground]
   # A prompt is often hard-wrapped source text: its paragraphs, each a
   # row the pane wraps, a blank row between them.
   ;(catseq [[i p] :pairs (util/paragraphs (r "prompt"))]
      [;(if (pos? i) [["" nil]] []) [p :muted]])])

(defn open-cron-sheet
  "/cron: every job, the chosen one's record laid open."
  [model &opt clock]
  (def clock (or clock os/time))
  (def s (sheet/open-list-sheet model "Cron" @[] job-detail
                                [["space" "pause/resume"] ["enter" "run now"] ["x" "remove"] ["esc" "close"]]
                                :empty-label "Reading the jobs…" :search-placeholder "Type to search jobs…"))
  (defn load [model answer]
    (when (= s (dialog/current model))
      (if (answer :error)
        (put s :empty-label (string "cron: " (answer :error)))
        (let [items (job-items answer (clock))
              counts (seq [state :in ["active" "paused" "done"]
                           :let [n (count |(= state (get-in $ [:row "state"])) items)]
                           :when (pos? n)]
                       (string n " " state))]
          (put s :items items)
          (put s :title (string/join ["Cron" ;counts] " · "))
          (put s :empty-label "No jobs yet")
          (put s :empty-detail ["No jobs yet"
                                ["Ask the agent for one in words, as in “every weekday at 9am, sum up my inbox”." :foreground]
                                ["" nil]
                                ["Each job runs its prompt on its schedule in a session of its own; here you pause, run or remove it." :muted]])
          (sheet/list-sheet-move s 0)))))
  (defn act [model s op id saying]
    (sheet/sheet-call model s (fn [] nil)
                      (fn [model _]
                        (api-call model "POST" (string "/api/cron/jobs?op=" op "&id=" id) nil
                                  (fn [model v]
                                    (if (v :error) (sheet/sheet-flash s (v :error) :danger :stays true)
                                      (do (load model v)
                                        (sheet/sheet-flash s (util/one-line (or (v "text") "done") :cap 200) :success :stays true))))))
                      saying))
  (put s :on-space (fn [model s item]
                     (def id (item :value))
                     (if (= "active" (get-in item [:row "state"]))
                       (act model s "pause" id (string "Pausing " id "…"))
                       (act model s "resume" id (string "Resuming " id "…")))))
  (put s :on-enter (fn [model s item] (act model s "run" (item :value) (string "Running " (item :value) "…"))))
  (put s :on-key (fn [model s k]
                   (when (and (= "x" (k :code)) (zero? (length (s :query))))
                     (when-let [item (sheet/list-sheet-chosen s)]
                       (def id (item :value))
                       (dialog/open-picker-dialog
                         model (string "Remove job " id "?")
                         [(dialog/picker-row :label "Keep it" :value false)
                          (dialog/picker-row :label (string "Remove " id) :value true :tone :danger)]
                         (fn [model yes]
                           (dialog/set-dialog model s)
                           (when yes (act model s "remove" id (string "Removing " id "…")))
                           nil)
                         :subtitle "Its session keeps its history."
                         :on-cancel (fn [model] (dialog/set-dialog model s))))
                     true)))
  # Space names what it does to the chosen job, so the keys fit a narrow
  # pane; a narrower one sheds them from the end (Esc kept), so x, the only
  # way to remove a job, stands before Enter: run now goes first.
  (put s :keys-for (fn [s] (when-let [item (sheet/list-sheet-chosen s)]
                             (def active (= "active" (get-in item [:row "state"])))
                             [["space" (if active "pause" "resume")] ["x" "remove"]
                              # The wake, off, wakes for no one until it is on again.
                              ;(if (or active (nil? (get-in item [:row "wake"]))) [["enter" "run now"]] [])
                              ["esc" "close"]])))
  (put s :refresh (fn [model] (api-call model "GET" "/api/cron/jobs" nil load)))
  ((s :refresh) model)
  nil)

(def panels
  "The cell commands typed alone that open a sheet here: name -> (fn [model])."
  @{"mcp" open-mcp-sheet "cron" open-cron-sheet})
