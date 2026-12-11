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
# key row.  /generations lists the sealed generations newest first, the
# one the organism stands on marked; Enter on an older one goes back to it
# after a confirm (the admin rollback op).
#
# Narrowed, said here: the Janet organism has no cell hub, so /cells has no
# Hub tab and no new-cell scaffold; a generation is shown by what it
# recorded (version, reason, the cell folders' heads) -- the Janet port
# seals no per-change descriptions.

(import ../generations)
(import ./sheet)
(import ./dialog)
(import ./composer)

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
                   (r "started") ["on" :success]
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

(defn cell-detail
  "The chosen cell laid open: what it is for, its failure whole, its
  commands, whether it runs, its folder."
  [item]
  (def r (item :row))
  [[(or (r "description") "") :foreground] ["" nil]
   ;(if-let [f (r "failures")] [["Failed" :danger] ;(seq [x :in f] [(x "text") :danger]) ["" nil]] [])
   ;(if-let [why (r "refused")] [["Refused" :danger] [why :danger] ["" nil]] [])
   [(string "Runs: " (cond (r "started") "yes, started" (r "on") "on, not started" "no, off")) :muted]
   [(string "Source: " (r "source")) :muted]
   ;(if-let [k (r "kind")] [[(string "Kind: " k) :muted]] [])
   ;(if-let [c (r "commands")] [[(string "Commands: " (string/join (map |(string "/" $) c) " ")) :muted]] [])
   ;(if-let [why (r "kept")] [[(string "Stays on: " why) :muted]] [])
   ;(if-let [d (r "folder")] [[(string "Folder: " (dialog/home-abbreviated d)) :muted]] [])])

(defn open-cells-sheet
  "/cells: every cell, the chosen one laid open."
  [model]
  (def s (sheet/open-list-sheet model "Cells" @[] cell-detail
                                [["space" "on/off"] ["enter" "install"] ["r" "restart"] ["esc" "close"]]
                                :empty-label "Reading the cells…"))
  (defn load [model answer]
    (when (= s (dialog/current model))
      (if (answer :error) (put s :empty-label (answer :error))
        (do (put s :items (cell-items answer)) (put s :empty-label "No cells")
          (sheet/list-sheet-move s 0)))
      (when-let [t (and (not (answer :error)) (answer "text"))]
        (sheet/sheet-flash s t :success))))
  (defn switch [model s body saying]
    (sheet/sheet-call model s (fn [] nil)
                      (fn [model _]
                        (api-call model "POST" "/api/gateway/cells" body
                                  (fn [model v]
                                    (if (v :error) (sheet/sheet-flash s (v :error) :danger) (load model v)))))
                      saying))
  (put s :on-space (fn [model s item]
                     (unless (item :heading)
                       (def on (truthy? (get-in item [:row "on"])))
                       (switch model s {"name" (item :value) "on" (not on)}
                               (string "Turning " (item :value) (if on " off…" " on…"))))))
  (put s :on-enter (fn [model s item]
                     (when (and (not (item :heading)) (not (get-in item [:row "on"]))
                                (= "shipped" (get-in item [:row "source"])))
                       (switch model s {"name" (item :value) "on" true} (string "Installing " (item :value) "…")))))
  (put s :on-key (fn [model s k]
                   (when (and (= "r" (k :code)) (zero? (length (s :query))))
                     (when-let [item (sheet/list-sheet-chosen s)]
                       (unless (item :heading)
                         (switch model s {"name" (item :value)} (string "Restarting " (item :value) "…"))))
                     true)))
  (api-call model "GET" "/api/gateway/cells" nil load)
  nil)

# ------------------------------------------------------------ /generations

(defn generation-items
  "The sealed generations, newest first, the one stood on marked."
  [gens]
  (def newest (last gens))
  (seq [g :in (reverse gens)]
    @{:label (string (g "n") ". " (or (g "reason") "")) :value (g "n") :gen g
      :search (string (g "at") " " (g "version"))
      :tone (if (= g newest) :foreground :muted)
      :badge (when (= g newest) ["now" :success])}))

(defn generation-detail [item]
  (def g (item :gen))
  [[(string "Sealed " (g "at")) :muted]
   [(string "nodecode " (g "version")) :muted]
   ["" nil]
   ["Cell folders at" :foreground]
   ;(seq [[name sha] :in (sort (pairs (or (g "heads") {})))] [(string "  " name "  " (string/slice sha 0 (min 12 (length sha)))) :muted])])

(defn open-generations-sheet
  "/generations: the organism's history, and the way back to a change in it."
  [model]
  (def gens (try (generations/all) ([_] @[])))
  (def s (sheet/open-list-sheet model (string "Generations (" (length gens) ")") (generation-items gens) generation-detail
                                [["enter" "go back to it"] ["esc" "close"]]
                                :empty-label "No generation sealed yet"))
  (put s :on-enter
       (fn [model s item]
         (unless (= (item :gen) (last gens))
           (dialog/open-picker-dialog
             model (string "Go back to generation " (item :value) "?")
             [(dialog/picker-row :label "Stay where it is" :value false)
              (dialog/picker-row :label (string "Restore generation " (item :value)) :value true :tone :danger)]
             (fn [model yes]
               (when yes
                 (admin-call model "rollback" [(string (item :value))]
                             (fn [model text error-p] (composer/show-status model text :error-p error-p))))
               nil)
             :subtitle "Every cell folder goes back to what it recorded; newer folders go to the trash."))))
  nil)
