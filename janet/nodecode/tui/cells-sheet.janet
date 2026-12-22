# cells-sheet.janet -- /cells and /generations as sheets in the middle of
# the window: the organism's cells, and the generations it was.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/cells-sheet.lisp and src/tui/generations.lisp over the
# list sheet (tui/sheet.janet open-list-sheet).  /cells lists this
# machine's cells -- those that need a look first, then the ones on, the
# shipped ones not installed, the own and the off -- from
# /api/gateway/cells; the chosen one is laid open beside the list: what it
# is for, its failure whole, the commands it adds, whether it runs, its
# folder.  Space turns it on or off, r restarts it, both answered on the
# key row.  Its Hub tab (Tab, or Left and Right) lists the hub's entries
# from /api/gateway/cells/hub, under the index that lists each; Space on
# one asks in place, saying where it comes from and that it runs with the
# operator's authority, and a second installs it at the commit read; Enter
# does as Space does.
# /generations lists the sealed generations newest first, the one the
# organism stands on marked; Enter on an older one goes back to it after a
# confirm (the admin rollback op).
#
# Home's first row, + New cell, leaves "Make a cell that " in the composer
# (upstream's CELLS-NEW): the operator finishes the sentence and the agent
# builds it as a made cell (made-cells.janet's new-cell); /cells new NAME
# or /cells new WHAT IT DOES starts the sentence with them.
#
# Narrowed, said here: a generation is
# shown by what it recorded (version, reason, the cell folders' heads) --
# the Janet port seals no per-change descriptions.

(import ../generations)
(import ./sheet)
(import ../util)
(import ./format)
(import ./dialog)
(import ./composer)
(import ./history)
(import ./waiting)

(var api-call "(fn [model method path body then]): tui/commands' control-surface call." nil)
(var admin-call "(fn [model op args then]): tui/commands' admin call." nil)

# ------------------------------------------------------------------ /cells

(defn cell-items
  "A /api/gateway/cells answer as the sheet's items, grouped."
  [answer]
  (def rows (or (get answer "cells") []))
  (defn item [r]
    @{:label (r "name") :value (r "name") :row r :search (or (r "description") "")
      :badge (cond (r "failures") ["failed" :danger]
                   (r "refused") ["refused" :danger]
                   (r "started") ["on" :rail-on]
                   (r "on") ["on" :muted]
                   ["off" :muted])})
  (def groups [["Needs a look" |(or ($ "failures") ($ "refused"))]
               ["On" |(and ($ "on") (not ($ "failures")) (not ($ "refused")))]
               ["Shipped with nodecode" |(and (not ($ "on")) (= "shipped" ($ "source")))]
               ["Off" |(and (not ($ "on")) (not= "shipped" ($ "source")))]])
  (def seen @{})
  (def out @[])
  (each [heading pred] groups
    (def members (filter |(and (not (seen ($ "name"))) (pred $)) rows))
    (unless (empty? members)
      (array/push out @{:label heading :heading true})
      (each r members (put seen (r "name") true) (array/push out (item r)))))
  out)

(defn hub-items
  "A /api/gateway/cells/hub answer as the Hub tab's items, under the index
  that lists each."
  [answer]
  (def rows (or (get answer "cells") []))
  (def out @[])
  (each [heading index] [["Nodecode's hub" "hub"] ["The community's hub" "community"]]
    (def members (filter |(= index (or ($ "index") "hub")) rows))
    (unless (empty? members)
      (array/push out @{:label heading :heading true})
      (each r members
        (array/push out @{:label (r "name") :value (r "name") :row r :hub true
                          :search (or (r "description") "")
                          :badge (if (r "on") ["installed" :success] ["hub" :muted])}))))
  out)

(def new-cell-lines
  "What the pane says of the new row, a paragraph each."
  ["Say what it should do. The agent asks what it still needs, builds it as a cell of its own and turns it on here, with no restart."
   "Enter leaves \u201cMake a cell that \u201d in the composer: finish the sentence."
   "Anywhere else, in a room or on the web page, just ask for one."])

(defn new-cell-item
  "Home's `+ New cell' row: Enter or Space starts a cell by talking."
  []
  @{:label "+ New cell" :value :new :new true :search "new cell"})

(defn cells-new
  "Start a cell by talking: close the sheet and leave the composer reading
  `Make a cell that ', for the operator to finish."
  [model &opt name what]
  (when (dialog/current model) (dialog/dismiss-dialog model nil))
  (history/replace-composer-text model (format/cell-sentence name what))
  nil)

(defn- short-pin [commit] (if (string? commit) (string/slice commit 0 (min 12 (length commit))) ""))

(defn hub-source
  "Where the hub's entry R comes from: its repository, the folder in it."
  [r]
  (string (r "git") (if (r "path") (string " (" (r "path") ")") "")))

(defn cell-detail
  "The chosen cell laid open: what it is for, its failure whole, its
  commands, whether it runs, its folder."
  [item]
  (when (item :new)
    (break (seq [p :in new-cell-lines l :in [[p :foreground] ["" nil]]] l)))
  (def r (item :row))
  (when (item :hub)
    (break [[(or (r "description") "") :foreground] ["" nil]
            [(if (r "on") "Installed" (if (= "community" (r "index")) "On the community hub" "On the hub")) :muted]
            [(string "Source: " (hub-source r)) :muted]
            [(string "Pinned at " (short-pin (r "commit"))) :muted]
            ["" nil]
            ;(if (item :asked)
               [[(string "Install " (r "name") "?") :warning]
                [(string "From " (hub-source r) " at " (short-pin (r "commit")) ".") :foreground]
                ["It is code from outside this binary and runs with your authority." :foreground]
                ["Enter or Space installs it; any other key leaves it." :muted]]
               [["Enter installs it at that commit: code from outside this binary, run with your authority." :muted]])]))
  [[(or (r "description") "") :foreground] ["" nil]
   ;(if-let [f (r "failures")] [["Failed" :danger] ;(seq [x :in f] [(x "text") :danger]) ["" nil]] [])
   ;(if-let [why (r "refused")] [["Refused" :danger] [why :danger] ["" nil]] [])
   [(cond (r "started") "On and running" (r "on") "On, not started yet" "Off: enter turns it on") :muted]
   [(string "Source: " (r "source")) :muted]
   ;(if-let [k (r "kind")] [[(string "Kind: " k) :muted]] [])
   ;(if-let [c (r "commands")] [[(string "Commands: " (string/join (map |(string "/" $) c) " ")) :muted]] [])
   ;(if-let [why (r "kept")] [[(string "Stays on: " why) :muted]] [])
   ;(if-let [d (r "folder")] [["Folder: " :muted (util/home-abbreviated d)]] [])])

(defn open-cells-sheet
  "/cells: every cell, the chosen one laid open; the hub's on its tab.
  CHOOSE, asked once with the model and the cells' rows when they are read,
  gives the name of the one the sheet opens on; it may close the sheet."
  [model &named choose]
  (def s (sheet/open-list-sheet model "Cells · Home" @[] cell-detail
                                [["space" "on/off"] ["ctrl+r" "restart"] ["tab" "hub"] ["esc" "close"]]))
  # The install asked about, [ITEM QUERY FLASH]: it stands while that row is
  # the chosen one under that search, however either changes (a key, a paste,
  # a click, the hub read again).
  (var offer nil)
  (defn offered? [] (and offer (= (offer 0) (sheet/list-sheet-chosen s)) (= (offer 1) (s :query))))
  (defn withdraw []
    (when offer
      (put (offer 0) :asked nil)
      (when (= (offer 2) (s :flash)) (put s :flash nil))
      (set offer nil)))
  (def paint (s :paint))
  (put s :paint (fn [model s width height]
                  (unless (offered?) (withdraw))
                  (paint model s width height)))
  # What the Home tab says of its cells while none is read.
  (var note nil)
  (defn say-note [text]
    (set note (when (<= (length (s :home-items)) 1) text))
    (put s :note (when (= :home (s :tab)) note)))
  # The cell CHOOSE is to name is still being read: Enter waits for it.
  (var wanted choose)
  (defn awaited? [] (and wanted (not (s :refresh))))
  (put s :tab :home)
  # The Home tab's keys follow the chosen row: Enter and r only where they act.
  (put s :keys-for
       (fn [s]
         # Enter does what Space does, and a search takes the space as text.
         (def switch (if (sheet/space-acts? s) "space" "enter"))
         (if (= :hub (s :tab))
           [[switch "install"] ["tab" "home"] ["esc" "close"]]
           (do
             (def item (sheet/list-sheet-chosen s))
             (def on (and item (truthy? (get-in item [:row "on"]))))
             (cond (nil? item) nil
                   (item :new) [;(if (awaited?) [] [["enter" "new cell"]]) ["tab" "hub"] ["esc" "close"]]
                   (item :heading) nil
                   # A cell others need stays on: no Space offered (the detail says why).
                   # Short of room the keys shed from the end: Restart before
                   # the Hub tab, as the detail pane offers it too.
                   (and on (get-in item [:row "kept"])) [["tab" "hub"] ["ctrl+r" "restart"] ["esc" "close"]]
                   on [[switch "off"] ["tab" "hub"] ["ctrl+r" "restart"] ["esc" "close"]]
                   [[switch "on"] ["tab" "hub"] ["esc" "close"]])))))
  (put s :home-items @[(new-cell-item)])
  (put s :items (s :home-items))
  (put s :hub-items nil)
  (put s :sel-by-tab @{})
  (put s :offset-by-tab @{})
  (defn show [tab]
    # Each tab keeps the row it was left on, so Tab and back lands there.
    (when-let [left (s :tab) item (sheet/list-sheet-chosen s)]
      (put-in s [:sel-by-tab left] (item :value)))
    # And its own scroll: the other tab's would hide this one's heading.
    (when-let [left (s :tab)] (put-in s [:offset-by-tab left] (s :offset)))
    (put s :offset (or (get-in s [:offset-by-tab tab]) 0))
    (put s :tab tab)
    (say-note note)
    (withdraw)
    (put s :picked-under nil)
    (put s :title (if (= tab :home) "Cells · Home" "Cells · Hub"))
    (put s :items (if (= tab :home) (s :home-items) (or (s :hub-items) @[])))
    (when (= tab :hub)
      (put s :empty-label (cond (s :hub-failed) (string "The hub could not be read: " (s :hub-failed))
                                (nil? (s :hub-items)) "Reading the hub…"
                                "The hub lists nothing this machine runs")))
    (def kept (get-in s [:sel-by-tab tab]))
    (put s :sel (or (and kept (find-index |(= kept ($ :value)) (sheet/list-sheet-visible s))) 0))
    (sheet/list-sheet-move s 0)
    (when (and (= tab :hub) (s :hub-stale))
      (sheet/sheet-flash s (string "This is the copy last read: " (s :hub-stale)) :muted)))
  (var read nil)
  (defn load [model answer]
    (def named (when (and wanted (= s (dialog/current model)) (not (answer :error)))
                 (def pick wanted)
                 (set wanted nil)
                 (pick model (or (answer "cells") []))))
    (when (= s (dialog/current model))
      (if (answer :error) (do (say-note (string "Could not read the cells: " (answer :error))) (put s :refresh read))
        (do (say-note nil)
            (def chosen (sheet/list-sheet-chosen s))
            (def was (or named (when (and (= :home (s :tab)) chosen (chosen :row)) (chosen :value))))
          (put s :home-items @[(new-cell-item) ;(cell-items answer)])
          (when (= :home (s :tab))
            (put s :items (s :home-items))
            (if-let [at (and was (find-index |(= was ($ :value)) (sheet/list-sheet-visible s)))]
              # A cell turned on or off moves between the groups: the
              # selection goes with it, so a second Space turns it back.
              (put s :sel at)
              # The sheet opens on a cell, so Space never starts one.
              (unless (get-in s [:items (s :sel) :row])
                (put s :sel (or (find-index |($ :row) (s :items)) 0))))
            (sheet/list-sheet-move s 0))))
      (when-let [t (and (not (answer :error)) (answer "text"))]
        (sheet/sheet-flash s t :success))))
  (defn load-hub [model answer]
    (when (= s (dialog/current model))
      (put s :hub-failed (or (answer :error) (answer "error")))
      (when (s :hub-failed) (put s :refresh read))
      (put s :hub-stale (answer "stale"))
      (put s :hub-items (if (s :hub-failed) @[] (hub-items answer)))
      (when (= :hub (s :tab)) (show :hub))))
  # One change of a cell at a time: another Enter before its answer would
  # be answered `already off'.  FAILED says it was not made, THEN goes on.
  (defn switch [model s body saying failed &opt then]
    (waiting/saving model saying |(api-call model "POST" "/api/gateway/cells" body $)
                    (fn [model v]
                      (cond (v :error) (composer/say-late model (waiting/not-done failed saying (v :error)) :error-p true)
                            (= s (dialog/current model)) (load model v)
                            (v "text") (composer/say-late model (v "text")))
                      (when then (then model)))
                    :key [:cell (body "name")]))
  (put s :on-space (fn [model s item]
                     # Space turns cells on and off; a new cell is Enter's.
                     (if (item :new) (sheet/sheet-flash s "Enter starts a new cell" :muted)
                     (unless (item :heading)
                       (def on (truthy? (get-in item [:row "on"])))
                       (cond
                         (and on (not (item :hub)) (get-in item [:row "kept"]))
                         (sheet/sheet-flash s (string (item :value) " stays on: " (get-in item [:row "kept"])) :muted)
                         (and (item :hub) on) (sheet/sheet-flash s (string (item :value) " is installed; the Home tab turns it off") :muted)
                         (and (item :hub) (not (offered?)))
                         (do (withdraw)
                           (put item :asked true)
                           (sheet/sheet-flash s (string "Enter or Space installs " (item :value)) :warning :stays true)
                           (set offer [item (s :query) (s :flash)]))
                         (item :hub)
                         (do (withdraw)
                           ((s :hub-install) model s item))
                         (switch model s {"name" (item :value) "on" (not on)}
                                 (string "Turning " (item :value) (if on " off…" " on…"))
                                 (string (item :value) (if on " not turned off" " not turned on"))))))))
  # Enter does what Space does on a cell (on, off, install from the hub),
  # so the key a list is opened with is never a dead one.
  (put s :on-enter (fn [model s item]
                     (cond (item :new) (unless (awaited?) (cells-new model))
                           (item :heading) nil
                           ((s :on-space) model s item))))
  (put s :on-key (fn [model s k]
                   (unless (index-of (k :code) [" " :enter]) (withdraw))
                   (cond
                     (= :tab (k :code)) (do (show (if (= :home (s :tab)) :hub :home)) true)
                     (and (= :right (k :code)) (not (s :stacked)) (= :home (s :tab))) (do (show :hub) true)
                     (and (= :left (k :code)) (not (s :open)) (= :hub (s :tab))) (do (show :home) true)
                     # Ctrl+R, not a bare r: a search may start with one.
                     (and (= "r" (k :code)) (= :home (s :tab)) (pos? (band (or (k :mod) 0) 4)))
                     (do (when-let [item (sheet/list-sheet-chosen s)]
                           (unless (or (item :heading) (item :new))
                             (switch model s {"name" (item :value)} (string "Restarting " (item :value) "…")
                                     (string (item :value) " not restarted"))))
                       true))))
  (put s :hub-install
       (fn [model s item]
         (switch model s {"name" (item :value) "on" true "commit" (get-in item [:row "commit"])}
                 (string "Installing " (item :value) " from the hub…") (string (item :value) " not installed")
                 (fn [model] (api-call model "GET" "/api/gateway/cells/hub" nil load-hub)))))
  (set read (fn [model]
              (put s :refresh nil)
              (say-note "Reading the cells…")
              (api-call model "GET" "/api/gateway/cells" nil load)
              (api-call model "GET" "/api/gateway/cells/hub" nil load-hub)))
  (read model)
  nil)

# ------------------------------------------------------------ /generations

(defn generation-items
  "The sealed generations, newest first, the one stood on marked."
  [gens]
  (def newest (last gens))
  # The numbers right-aligned, so the reasons start at one column.
  (def wide (max 0 ;(map |(length (string ($ "n"))) gens)))
  (seq [g :in (reverse gens)]
    @{:label (string (string/repeat " " (- wide (length (string (g "n"))))) (g "n") ". " (or (g "reason") ""))
      :value (g "n") :gen g
      :search (string (g "at") " " (g "version"))
      :tone (if (= g newest) :foreground :muted)
      # The one stood on is now; the rest say how long ago they were sealed.
      :badge (if (= g newest) ["now" :rail-on] [(format/age-ago (g "at")) :muted])}))

(defn generation-detail [item]
  (def g (item :gen))
  [[(string "Sealed " (format/when-said (g "at"))) :muted]
   [(string "nodecode " (g "version")) :muted]
   ["" nil]
   ;(let [heads (sort (pairs (or (g "heads") {})))]
      # A generation with no cell folder of its own says so, not a heading over nothing.
      (if (empty? heads)
        [["No cell folders of your own at this generation" :muted]]
        (let [wide (max ;(map |(length ($ 0)) heads))]
          [["Cell folders at" :foreground]
           ;(seq [[name sha] :in heads]
              [(string "  " name (string/repeat " " (- wide (length name))) "  " (string/slice sha 0 (min 12 (length sha)))) :muted])])))])

(defn open-generations-sheet
  "/generations: the organism's history, and the way back to a change in it."
  [model]
  (def gens (try (generations/all) ([_] @[])))
  (def s (sheet/open-list-sheet model (string "Generations (" (length gens) ")") (generation-items gens) generation-detail
                                [["enter" "go back to it"] ["esc" "close"]]
                                :empty-label "No generation sealed yet"))
  # The generation stood on is no way back.
  (put s :keys-for (fn [s] (when-let [item (sheet/list-sheet-chosen s)]
                             (when (= (item :gen) (last gens)) [["esc" "close"]]))))
  (put s :on-enter
       (fn [model s item]
         (unless (= (item :gen) (last gens))
           (dialog/come-back-to model s)
           (dialog/open-picker-dialog
             model (string "Go back to generation " (item :value) "?")
             [(dialog/picker-row :label "Stay where it is" :value false)
              (dialog/picker-row :label (string "Restore generation " (item :value)) :value true :tone :danger)]
             (fn [model yes]
               (if yes
                 (let [n (item :value) saying (string "Restoring generation " n "…")]
                   (waiting/saving model saying |(admin-call model "rollback" [(string n)] $)
                                   (fn [model text error-p]
                                     (def said (if error-p (waiting/not-done (string "Generation " n " not restored") saying text) text))
                                     (composer/say-late model said :error-p error-p))
                                   :key [:restore n]))
                 (dialog/back-to model s))
               nil)
             :subtitle "Every cell folder goes back to what it recorded; newer folders go to the trash."))))
  nil)
