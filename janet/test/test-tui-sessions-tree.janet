# test-tui-sessions-tree.janet -- /sessions as the fork tree: forks folded
# under the session they came off, opened with Right and folded with Left,
# under a heading for each day the top-level sessions moved on.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream's client-session.lisp sessions picker
# (session-picker-rows, day-heading) as far as this port draws it.

(use /test/harness)
(import /nodecode/tui/editor)
(import /nodecode/tui/mouse)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/commands)
(import /nodecode/tui/format)
(import /nodecode/images)
(import /nodecode/activity)
(import /nodecode/organism)
(import /nodecode/freeze)
(import /nodecode/json)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/tui/transcript/ingest :as ig)
(import /nodecode/tui/composer)
(import /nodecode/ui/text)

(def home (scratch-home "tui-sessions-tree"))
(os/setenv "HOME" home)
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)

(def NOW-MS (* 1000 (os/mktime {:year 2026 :month 8 :month-day 3 :hours 12} true)))
(defn iso [ms] (let [d (os/date (math/floor (/ ms 1000)))]
                 (string/format "%04d-%02d-%02dT%02d:%02d:%02d.000Z" (d :year) (inc (d :month)) (inc (d :month-day)) (d :hours) (d :minutes) (d :seconds))))
(def today (iso (- NOW-MS 60000)))
(def yesterday (iso (- NOW-MS 86400000)))
(def entries
  [@{"id" "s-a" "title" "Build the parser" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
   @{"id" "s-a1" "title" "try the peg" "parent_id" "s-a" "depth" 1 "updated_at" today "working_directory" "/w"}
   @{"id" "s-a1x" "title" "deeper" "parent_id" "s-a1" "depth" 2 "updated_at" today "working_directory" "/w"}
   @{"id" "s-a2" "title" "try regex" "parent_id" "s-a" "depth" 1 "updated_at" today "working_directory" "/w"}
   @{"id" "s-b" "title" :null "prompt" "fix the build" "parent_id" :null "depth" 0 "updated_at" yesterday "working_directory" "/v"}])

(defn labels [rows] (map |($ :label) rows))

(deftest "sessions: forks fold under their session until opened"
  (def rows (commands/session-tree-rows entries @{} "s-b" NOW-MS))
  (check (deep= @["Today" "▸ Build the parser" "Yesterday" "fix the build"] (labels rows)) "forks hidden, days headed")
  (check (string/find "2 forks" ((rows 1) :detail)) "the forks counted")
  (check (peg/match ~(+ "just now" (* :d+ (set "mhd") " ago")) ((rows 1) :detail)) (string "the age leads: " ((rows 1) :detail)))
  (check (deep= ["current" :success] ((rows 3) :badge)) "the current session badged")
  (def opened (commands/session-tree-rows entries @{"s-a" true} nil NOW-MS))
  (check (deep= @["Today" "▾ Build the parser" "  ▸ try the peg" "  try regex" "Yesterday" "fix the build"] (labels opened))
         "one level opens; a fork with forks stays folded")
  (def deep (commands/session-tree-rows entries @{"s-a" true "s-a1" true} nil NOW-MS))
  (check (= "    deeper" ((deep 3) :label)) "two levels in"))

(deftest "sessions: the fork open now is shown where it hangs"
  (def by-id (tabseq [e :in entries] (e "id") e))
  (def open (commands/open-ancestors @{} by-id "s-a1x"))
  (check (deep= @{"s-a" true "s-a1" true} open) "every session above it opened")
  (def rows (commands/session-tree-rows entries open "s-a1x" NOW-MS))
  (check (deep= ["current" :success] ((find |(= "s-a1x" ($ :value)) rows) :badge)) "and it shows, badged")
  (check (empty? (commands/open-ancestors @{} by-id "s-b")) "a top-level session opens nothing"))

(deftest "sessions: a session nothing was said in is not listed, but the open one is"
  (def es [@{"id" "used" "message_count" 4 "title" :null "parent_id" :null}
           @{"id" "blank" "message_count" 0 "title" :null "parent_id" :null}
           @{"id" "here" "message_count" 0 "title" :null "parent_id" :null}
           @{"id" "named" "message_count" 0 "title" "kept" "parent_id" :null}
           @{"id" "root" "message_count" 0 "title" :null "parent_id" :null}
           @{"id" "fork" "message_count" 2 "title" :null "parent_id" "root"}
           @{"id" "old" "title" :null "parent_id" :null}])
  (check (deep= @["used" "here" "root" "fork" "old"] (map |($ "id") (commands/listable-sessions es "here")))
         "the blank one and one with a name alone go; the open one, a fork's root and one with no count stay"))

(deftest "sessions: the day headings"
  (check (= "Today" (format/day-heading NOW-MS NOW-MS)))
  (check (= "Yesterday" (format/day-heading (- NOW-MS 86400000) NOW-MS)))
  (check (= "Tue 1 Sep" (format/day-heading (- NOW-MS (* 3 86400000)) NOW-MS))))

(deftest "sessions: without a gateway the dialog says so"
  (def model (m/make-model :session-id "s-x"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= "Sessions" (d :title)))
  (check (= "Could not read the sessions: not connected" (get-in (dialog/picker-visible-rows d) [0 :label])))
  (check (deep= @["This folder" "All"] (map |($ :label) (d :tabs))) "opens on This folder, Tab reaching All"))


(deftest "sessions: the This folder and All tabs"
  (def by-id (tabseq [e :in entries] (e "id") e))
  (check (= "/w" (commands/session-folder by-id "s-a1x")) "a fork belongs to the folder its tree began in")
  (def tabs (commands/sessions-folder-tabs entries by-id "/v"))
  (check (deep= @["This folder" "All"] (map |($ :label) tabs)))
  (check (= 1 ((tabs 0) :count)) "this folder's count")
  (check (= 5 ((tabs 1) :count)) "every session")
  (check (nil? ((first (commands/sessions-folder-tabs nil by-id "/v")) :count)) "no count while the read is out")
  (def model (m/make-model :session-id "s-x"))
  (frame/update model (msg/window-size 100 30))
  (def d (dialog/open-picker-dialog model "Sessions" (commands/sessions-fold-rows entries by-id @{} nil NOW-MS) (fn [&] nil)
                                    :tabs tabs))
  (check (deep= @["Yesterday" "fix the build"] (labels (dialog/picker-visible-rows d))) "This folder: its sessions under their day")
  (frame/update model (msg/key :tab))
  (check (deep= @["Today" "▸ Build the parser" "Yesterday" "fix the build"] (labels (dialog/picker-visible-rows d))) "Tab: All"))

(deftest "sessions: the folder starts at one column whatever the age"
  (def now (* 1000 (os/time)))
  (def rows (commands/session-tree-rows
              [@{"id" "n1" "title" "fresh" "parent_id" :null "depth" 0 "updated_at" (iso now) "working_directory" "/w"}
               @{"id" "n2" "title" "older" "parent_id" :null "depth" 0 "updated_at" (iso (- now 300000)) "working_directory" "/v"}]
              @{} nil now))
  # By id: a day heading comes between them when the clock has just passed midnight.
  (defn detail-of [id] ((find |(= id ($ :value)) rows) :detail))
  (def [a b] [(detail-of "n1") (detail-of "n2")])
  (check (not= (string/slice a 0 3) (string/slice b 0 3)) (string "two ages: " a " | " b))
  (check (= (string/find "/w" a) (string/find "/v" b)) (string "lined up: " a " | " b)))

(deftest "a session row names a long folder by its end"
  (check (= "/w" (commands/short-folder "/w")) "a short one whole")
  (check (= "…/scratchpad/tui/home/work" (commands/short-folder "/tmp/claude-0/s/277907002467/scratchpad/tui/home/work"))
         "a long one by its last folders")
  (check (= "…/a-folder-name-far-too-long-to-fit-whole" (commands/short-folder "/x/y/a-folder-name-far-too-long-to-fit-whole"))
         "one too long alone keeps its own name"))

(deftest "sessions: the list opens on All when the session open now began elsewhere; a rename comes back to the list as it stood"
  (def was commands/api-call)
  (def posted @[])
  (set commands/api-call
       (fn [model method path body then & _]
         (if (= method "GET")
           (then model (map |(table/clone $) entries))
           (do (array/push posted [path body]) (then model @{"title" (body "title")})))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= 1 (d :tab)) "All: the open session is not this folder's")
  (each c "fix" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (= "fix the build" ((dialog/picker-highlighted-row d) :label)) "the search narrows to it")
  (frame/update model (msg/key :f2))
  (check (= "Rename session" ((dialog/current model) :title)) "F2 asks for the name")
  (frame/update model (msg/key :escape))
  (check (= d (dialog/current model)) "Esc on the name: back to the list")
  (check (= "fix" (d :search)) "its search kept")
  (frame/update model (msg/key :f2))
  (each c "fix it now" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :enter))
  (check (= "/api/gateway/sessions/s-b/title" (get-in posted [0 0])) "the name is posted")
  (check (= "fix it now" (get-in posted [0 1 "title"])) "as typed: an untitled session's field starts empty, not \"null\"")
  (check (= d (dialog/current model)) "named: back to the list")
  (check (= 1 (d :tab)) "on the tab it was on")
  (check (= "s-b" ((dialog/picker-highlighted-row d) :value)) "the row renamed highlighted")
  # The arrows only fold forks: they never walk the tabs, Tab does.
  (frame/update model (msg/key :right))
  (frame/update model (msg/key :right))
  (check (= 1 (d :tab)) "→ stays on the tab")
  (frame/update model (msg/key :left))
  (frame/update model (msg/key :left))
  (check (= 1 (d :tab)) "← too")
  (frame/update model (msg/key :tab))
  (check (= 0 (d :tab)) "Tab walks them")
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: the footer offers → and ← only where they fold"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) entries))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (defn keys-now [] (map first ((d :footer-hints) d)))
  (dialog/picker-reseat-selection d "s-b")
  (check (not (index-of "→" (keys-now))) "no forks, no →")
  (dialog/picker-reseat-selection d "s-a")
  (check (index-of "→" (keys-now)) "a session with forks offers →")
  (frame/update model (msg/key :right))
  (check (and (index-of "←" (keys-now)) (not (index-of "→" (keys-now)))) "opened, it offers ← to fold")
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: Enter says what it did when the screen would not"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) entries)))))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (dialog/picker-reseat-selection (dialog/current model) "s-b")
  (frame/update model (msg/key :enter))
  (check (= "Already in this session" (said model)) "Enter on the open session's row")
  # A fork /fork made and no prompt sent: the gateway lists it not yet.
  (def fork (m/make-model :session-id "s-f"))
  (put fork :standby-fork {"id" "s-f" "parent_id" "s-a" "title" nil "message_count" 0})
  (frame/update fork (msg/window-size 100 30))
  (commands/open-sessions-dialog fork)
  (dialog/picker-reseat-selection (dialog/current fork) "s-b")
  (frame/update fork (msg/key :enter))
  (check (= "Left the unsent fork: nothing was kept" (said fork)) "leaving it says nothing was kept")
  (def other (m/make-model :session-id "s-a"))
  (frame/update other (msg/window-size 100 30))
  (commands/open-sessions-dialog other)
  (dialog/picker-reseat-selection (dialog/current other) "s-b")
  (frame/update other (msg/key :enter))
  (check (string/has-prefix? "Opened “" (said other)) (string "a switch names the session opened: " (said other)))
  (set commands/api-call was))

(deftest "sessions: the session opened is named to the status row's room, cut at a word"
  (def long "Markdown table, code block, and repeated long word")
  (def listed (map |(table/clone $) [;entries @{"id" "s-m" "title" long "parent_id" :null "depth" 0
                                                 "updated_at" today "working_directory" "/w"}]))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model listed))))
  (defn opened-at [w]
    (def model (m/make-model :session-id "s-a"))
    (frame/update model (msg/window-size w 30))
    (commands/open-sessions-dialog model)
    (dialog/picker-reseat-selection (dialog/current model) "s-m")
    (frame/update model (msg/key :enter))
    (get-in model [:composer-status :text] ""))
  (check (= (string "Opened “" long "”") (opened-at 100)) (string "whole with room for it: " (opened-at 100)))
  (def narrow (opened-at 40))
  (def cut (string/slice narrow (length "Opened “") (- (length narrow) (length "…”"))))
  (check (and (string/has-suffix? "…”" narrow) (string/has-prefix? cut long) (= 32 (get long (length cut))))
         (string "cut at a word: " narrow))
  (each w [20 24 30]
    (def said (opened-at w))
    (check (<= (text/display-width said) (composer/status-width @{:term-width w}))
           (string w " columns: one row, never wrapped: " said)))
  (set commands/api-call was))

(deftest "sessions: a folder column too narrow to name anything is left out, not a lone …"
  (def narrow (commands/session-tree-rows entries @{} "s-b" NOW-MS 14))
  (def row (find |(= "s-b" ($ :value)) narrow))
  (check (not (string/find "/" (row :detail))) (row :detail))
  (check (<= (length (commands/short-folder "/tmp/a/b/c/scratchpad/tui/home/work" 9)) 9) "a folder kept to the room it is given")
  (def wide (commands/session-tree-rows entries @{} "s-b" NOW-MS 30))
  (check (string/find "/v" ((find |(= "s-b" ($ :value)) wide) :detail)) "with room, the folder shows"))

(deftest "sessions: two folders with one end read apart, the folder that differs kept"
  (check (= "…/r19c/…/work" (commands/short-folder "/tmp/x/r19c/home/work" 14 2)) (commands/short-folder "/tmp/x/r19c/home/work" 14 2))
  (def es [@{"id" "s-p" "title" "say hi" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/tmp/scratch/r19c/home/work"}
           @{"id" "s-q" "title" "run ls" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/tmp/scratch/tui/home/work"}])
  (def rows (commands/session-tree-rows es @{} nil NOW-MS 24))
  (def p ((find |(= "s-p" ($ :value)) rows) :detail))
  (def q ((find |(= "s-q" ($ :value)) rows) :detail))
  (check (string/find "r19c" p) (string "the first names r19c: " p))
  (check (string/find "tui" q) (string "the second names tui: " q)))

(deftest "snapshots: Fresh from files offers no rename or delete"
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-snapshots-dialog model)
  (def d (dialog/current model))
  (dialog/picker-reseat-selection d "fresh")
  (def ks (map first ((d :footer-hints) d)))
  (check (not (index-of "f2" ks)) "no f2 rename")
  (check (not (index-of "del" ks)) "no del delete")
  (frame/update model (msg/key :escape)))

(deftest "snapshots: the running one is marked; a refused new name stays in the field"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (def calls @[])
  (set commands/snapshot-names (fn [] @["snap-b" "snap-a"]))
  (set commands/admin-call
       (fn [model op args then]
         (array/push calls [op ;args])
         (case op
           "images" (then model "snap-a  2026  1 MB  <- running now\nsnap-b  2026  1 MB\n" false)
           "image-switch" (then model (string "running from snapshot " (first args) " now") false)
           "image-rename" (if (= "snap-c" (args 1)) (then model "snapshot snap-b renamed snap-c" false)
                            (then model "\"snap-a\" is already a snapshot" true)))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-snapshots-dialog model)
  (def d (dialog/current model))
  (check (= ["current" :success] ((find |(= "snap-a" ($ :value)) (d :rows)) :badge)) "the running snapshot carries current")
  (check (nil? ((find |(= "snap-b" ($ :value)) (d :rows)) :badge)) "only that one")
  (check (= "snap-a" ((dialog/picker-highlighted-row d) :value)) "the list opens on the one running")
  (dialog/picker-reseat-selection d "snap-b")
  (frame/update model (msg/key :f2))
  (def f (dialog/current model))
  (check (string/has-prefix? "Rename" (f :title)) "f2 opens the rename field")
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (each c "bad name" (frame/update model (msg/key (string/from-bytes c))))
  (frame/update model (msg/key :enter))
  (check (= f (dialog/current model)) "a refused name keeps the field open")
  (check (= "Letters, digits, . _ and - only" (f :input-context)) (string "and says why under the field, not in the CLI's quoting: " (f :input-context)))
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (frame/update model (msg/key :enter))
  (check (= "Type a name first" (f :input-context)) (string "an empty field says what to do: " (f :input-context)))
  (check (not (find |(= "image-rename" (first $)) calls)) "nothing sent")
  (each c "snap-a" (frame/update model (msg/key (string/from-bytes c))))
  (frame/update model (msg/key :enter))
  (check (= f (dialog/current model)) "the store's refusal reopens the field")
  (check (string/find "already" (f :input-context)) (f :input-context))
  # A good name: back on the list, on the renamed row, said in a sentence.
  (set commands/snapshot-names (fn [] @["snap-c" "snap-a"]))
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (each c "snap-c" (frame/update model (msg/key (string/from-bytes c))))
  (frame/update model (msg/key :enter))
  (def back (dialog/current model))
  (check (and back (string/has-prefix? "Snapshots" (back :title))) "the list again")
  (check (= "snap-c" (dialog/picker-highlighted-value back)) "on the renamed row")
  (check (= "Renamed snap-b to snap-c" (get-in model [:composer-status :text])) (string/format "%q" (model :composer-status)))
  # Enter on the running one switches nothing.
  (dialog/picker-reseat-selection back "snap-a")
  (array/clear calls)
  (frame/update model (msg/key :enter))
  (check (not (find |(= "image-switch" (first $)) calls)) "no switch to itself")
  (check (= "Already running from snapshot snap-a" (get-in model [:composer-status :text])) (string/format "%q" (model :composer-status)))
  (commands/open-snapshots-dialog model)
  (dialog/picker-reseat-selection (dialog/current model) "snap-c")
  (frame/update model (msg/key :enter))
  (check (= "Running from snapshot snap-c now" (get-in model [:composer-status :text])) (string/format "%q" (model :composer-status)))
  (frame/update model (msg/key :escape))
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "sessions at 50 columns: no row ends on a lone …"
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) entries)))))
  (each w [50 56 62 70]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size w 16))
    (commands/open-sessions-dialog model)
    (frame/compose-frame model)
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (def lone (find |(peg/match ~(* (thru " …") (any " ") -1) $) rows))
    (check (nil? lone) (string w ": " lone))
    (frame/update model (msg/key :escape))))

(deftest "sessions at 100 columns: a long current title keeps its row's count whole"
  (def was commands/api-call)
  (def long-title "Seventy char title ABCDEFGHIJ abcdefghij 0123456789 KLMNOPQRST k")
  (def es [@{"id" "cur" "title" long-title "parent_id" :null "depth" 0 "message_count" 16
             "updated_at" (iso (- (* 1000 (os/time)) 120000)) "working_directory" "/w"}
           @{"id" "oth" "title" "short one" "parent_id" :null "depth" 0 "message_count" 3
             "updated_at" (iso (- NOW-MS 300000)) "working_directory" "/w"}])
  (def es [(first es) ;(seq [i :range [0 8]] @{"id" (string "o" i) "title" (string "short " i) "parent_id" :null "depth" 0
                                               "message_count" 3 "updated_at" (iso (- (* 1000 (os/time)) 300000)) "working_directory" "/w"})])
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) es)))))
  (def model (m/make-model :session-id "cur"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (def cur (find |(string/find "Seventy" $) rows))
  (check (string/find "16 msgs" cur) (string "the count whole: " cur))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: a fork's folder lines up with its parent's"
  (def opened (commands/session-tree-rows entries @{"s-a" true} nil NOW-MS 60))
  (def details (map |($ :detail) (filter |($ :value) opened)))
  (def starts (distinct (map |(string/find "/w" $) (filter |(string/find "/w" $) details))))
  (check (= 1 (length starts)) (string "every folder starts in one column: " (string/format "%q" details))))

(deftest "sessions: the list opens on the newest other session, the open fork shown under its parent"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) entries)))))
  (def model (m/make-model :session-id "s-a1x"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (def seat ((dialog/picker-highlighted-row d) :value))
  (check (and (string? seat) (not= "s-a1x" seat)) (string "Enter switches: " seat))
  (check (= seat ((find |(string? ($ :value)) (dialog/picker-visible-rows d)) :value)) "the first one listed")
  (check (find |(= "s-a1x" ($ :value)) (dialog/picker-visible-rows d)) "the open fork still shows")
  (frame/update model (msg/key :escape))
  # Alone, the open one keeps the seat.
  (set commands/api-call (fn [model method path body then & _]
                           (when (= method "GET") (then model @[(table/clone (find |(= "s-b" ($ "id")) entries))]))))
  (def solo (m/make-model :session-id "s-b"))
  (frame/update solo (msg/window-size 100 30))
  (commands/open-sessions-dialog solo)
  (check (= "s-b" ((dialog/picker-highlighted-row (dialog/current solo)) :value)) "the only one")
  (set commands/api-call was)
  (frame/update solo (msg/key :escape)))

(deftest "sessions: another folder's forks take no room from this folder's rows"
  (def es [@{"id" "x" "title" "elsewhere" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/other"}
           @{"id" "x1" "title" "fork a" "parent_id" "x" "depth" 1 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/other"}
           @{"id" "x2" "title" "fork b" "parent_id" "x" "depth" 1 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/other"}
           @{"id" "h" "title" "here" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w"}])
  (def rows (commands/session-tree-rows es @{} nil NOW-MS 40))
  (def here (find |(= "h" ($ :value)) rows))
  (check (not (string/find "        /w" (here :detail))) (string "no forks padding: " (here :detail))))

(deftest "sessions: a session with forks costs the others nothing of their folder"
  (def es [@{"id" "r" "title" "root" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w"}
           @{"id" "r1" "title" "fork a" "parent_id" "r" "depth" 1 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w"}
           @{"id" "r2" "title" "fork b" "parent_id" "r" "depth" 1 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w"}
           @{"id" "o" "title" "other" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/v"}])
  (def rows (commands/session-tree-rows es @{} nil NOW-MS 20))
  (def plain (filter |(and ($ :value) (nil? ($ :forks))) rows))
  (check (not (empty? plain)) "rows with no forks listed")
  (each r plain (check (string/find "/" (r :detail)) (string "its folder kept: " (r :detail)))))

(deftest "sessions: rows all in one folder name their length, not the folder they share"
  (def es [@{"id" "a" "title" "one" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w" "message_count" 3}
           @{"id" "b" "title" "two" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w/" "message_count" 1}])
  (def rows (filter |($ :value) (commands/session-tree-rows es @{} nil NOW-MS 40)))
  (check (string/find "3 msgs" ((first rows) :detail)) ((first rows) :detail))
  (check (string/find "1 msg" ((last rows) :detail)) ((last rows) :detail))
  (check (not (find |(string/find "/w" ($ :detail)) rows)) "the shared folder is not repeated"))

(deftest "sessions: a row counts its turns, as /tree and /export do, when the gateway sends them"
  (def es [@{"id" "a" "title" "one" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w" "message_count" 6 "turn_count" 2}
           @{"id" "b" "title" "two" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w" "message_count" 1 "turn_count" 1}])
  (def rows (filter |($ :value) (commands/session-tree-rows es @{} nil NOW-MS 60)))
  (check (string/find "2 turns" ((first rows) :detail)) ((first rows) :detail))
  (check (string/find "1 turn" ((last rows) :detail)) ((last rows) :detail))
  (check (not (find |(string/find "msg" ($ :detail)) rows)) "no message count beside it")
  # A fork not yet sent (the shell's own row) says so, never "0 msgs".
  (def forked [;es @{"id" "f" "parent_id" "a" "depth" 1 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w"
                     "message_count" 0 "unsent" true}])
  (def unsent (find |(= "f" ($ :value)) (commands/session-tree-rows forked @{"a" true} nil NOW-MS 60)))
  (check (and unsent (string/find "unsent" (unsent :detail)) (not (string/find "msg" (unsent :detail))))
         (string "the unsent fork: " (and unsent (unsent :detail)))))

(deftest "sessions: Ctrl+S seats on the session left last, its fork opened; a tree moves by its newest member"
  (def was commands/api-call)
  (def later (iso (- NOW-MS 1000)))
  (def mine (map |(table/clone $) entries))
  # The fork s-a2 was worked in last, after s-b, whose root is older.
  (put (find |(= "s-a2" ($ "id")) mine) "updated_at" later)
  (put (find |(= "s-a" ($ "id")) mine) "updated_at" yesterday)
  (put (find |(= "s-a1" ($ "id")) mine) "updated_at" yesterday)
  (put (find |(= "s-a1x" ($ "id")) mine) "updated_at" yesterday)
  (put (find |(= "s-b" ($ "id")) mine) "updated_at" today)
  (def ordered [(mine 4) (mine 0) (mine 1) (mine 2) (mine 3)])
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) ordered)))))
  (def model (m/make-model :session-id "s-a2"))
  (frame/update model (msg/window-size 100 30))
  (frame/switch-session model "s-b")
  (check (= "s-a2" (model :previous-session)) "the session left is remembered")
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= "s-a2" ((dialog/picker-highlighted-row d) :value)) (string "Enter goes back: " ((dialog/picker-highlighted-row d) :value)))
  (def ids (filter string? (map |($ :value) (dialog/picker-visible-rows d))))
  (check (= "s-a" (first ids)) (string "the tree worked in last comes first: " (string/format "%j" ids)))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: Ctrl+S from a fork not sent yet seats on the fork, not the parent it would drop"
  (def was commands/api-call)
  (def mine (map |(table/clone $) entries))
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) mine)))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (frame/switch-session model "s-fork")
  (put model :standby-fork @{"id" "s-fork" "parent_id" "s-b" "message_count" 0 "title" "Fork of two"})
  (check (= "s-b" (model :previous-session)) "the parent is the session left")
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= "s-fork" ((dialog/picker-highlighted-row d) :value))
         (string "the seat stays on the fork: " ((dialog/picker-highlighted-row d) :value)))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "snapshots at 56: the running row's title stays whole beside its badge; none counts no (0)"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (set commands/snapshot-names (fn [] @[]))
  (set commands/admin-call (fn [model op args then] (case op "images" (then model "" false))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 56 18))
  (commands/open-snapshots-dialog model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Fresh from files" $) rows) (string/join rows "\n"))
  (check (= "Snapshots" ((dialog/current model) :title)) ((dialog/current model) :title))
  (frame/update model (msg/key :escape))
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "sessions: an empty session left with a draft stays listed, named by it, and Enter brings the draft back"
  (def was commands/api-call)
  (def fresh @{"id" "s-new" "title" :null "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 0})
  (set commands/api-call (fn [model method path body then & _]
                           (when (= method "GET") (then model @[(table/clone fresh) ;(map |(table/clone $) entries)]))))
  (def model (m/make-model :session-id "s-new"))
  (frame/update model (msg/window-size 100 30))
  (editor/insert (model :editor) "draft in new session")
  (frame/switch-session model "s-b")
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (def r (find |(= "s-new" ($ :value)) (d :rows)))
  (check r "the drafted session is listed")
  (check (and r (string/find "Draft: draft in new session" (r :label))) (string "named by its draft: " (and r (r :label))))
  (check (= "s-new" (dialog/picker-highlighted-value d)) "and seated on, the session left")
  (frame/update model (msg/key :enter))
  (check (= "draft in new session" (editor/value (model :editor))) "Enter brings the draft back")
  (set commands/api-call was))

(deftest "sessions: a search finds a folded fork by its title and keeps it under its session"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) entries))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (not (find |(= "s-a1x" ($ :value)) (dialog/picker-visible-rows d))) "folded before the search")
  (each c "deep" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (= "s-a1x" ((dialog/picker-highlighted-row d) :value)) "a fork two levels down found by its title")
  (for _ 0 4 (frame/update model (msg/key :backspace)))
  (each c "try" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (deep= @["s-a" "s-a1" "s-a2"] (map |($ :value) (dialog/picker-visible-rows d))) "matches in tree order, under the session they hang from")
  (check (= "s-a1" ((dialog/picker-highlighted-row d) :value)) "the highlight on the first match, not its parent")
  (for _ 0 3 (frame/update model (msg/key :backspace)))
  (check (not (find |(= "s-a1x" ($ :value)) (dialog/picker-visible-rows d))) "the search cleared folds them again")
  (set commands/api-call was))

(deftest "sessions: a search finds a renamed session by what was asked in it"
  (def was commands/api-call)
  (def es [@{"id" "r" "title" "a very long session name" "prompt" "say kiwi" "prompts" @["say kiwi" "say banana after"]
             "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 4}
           @{"id" "o" "title" "Other" "prompts" @["list numbers"] "parent_id" :null "depth" 0 "updated_at" today
             "working_directory" "/w" "message_count" 2}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "o"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (each c "banana" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (deep= @["r"] (map |($ :value) (dialog/picker-visible-rows d))) "a later prompt finds it")
  (set commands/api-call was))

(deftest "sessions: a long current title is cut beside its badge, not the other rows' counts"
  (def was commands/api-call)
  (def es [@{"id" "long" "title" "A very long session title that keeps going past the sixty-four c" "parent_id" :null "depth" 0
             "updated_at" today "working_directory" "/w" "message_count" 8}
           @{"id" "p" "title" "List numbers 1 to 60" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 2}
           @{"id" "p1" "title" "fork" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 1}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "long"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
  (def other (find |(string/find "List numbers" $) frame))
  (check (and other (string/find "2 msgs" other) (string/find "1 fork" other)) (string "the other row's counts whole: " other))
  (check (find |(and (string/find "current" $) (string/find "…" $)) frame) "the long title cut, its badge kept")
  (set commands/api-call was))

(deftest "sessions at 40 columns: a session's name keeps a dozen columns beside its badge"
  (def was commands/api-call)
  (def es [@{"id" "cur" "title" "plain name for the session" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 8}
           @{"id" "o" "title" "List numbers 1 to 60" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 2}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "cur"))
  (frame/update model (msg/window-size 40 24))
  (commands/open-sessions-dialog model)
  (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "plain name" $) frame) (string "the name readable: " (string/join frame "\n")))
  (check (find |(string/find "List numbers" $) frame) "the other's too")
  (set commands/api-call was))

(deftest "sessions: a fork with no prompt yet is named after the session it came off"
  (def es [@{"id" "p" "title" "List numbers 1 to 60" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "f" "title" :null "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 0}])
  (def rows (commands/session-tree-rows es @{"p" true} nil NOW-MS))
  (def fork (find |(= "f" ($ :value)) rows))
  (check (string/find "Fork of List numbers 1 to 60" (fork :label)) (fork :label))
  (check (= "Fork of List numbers 1 to 60" (fork :shown)) "F2 starts from the name shown")
  (check (nil? ((find |(= "p" ($ :value)) rows) :shown)) "a titled row starts from its title"))

(deftest "rename: a fork not yet named starts from the name its header shows"
  (def model (m/make-model :session-id "f"))
  (frame/update model (msg/window-size 100 30))
  (put model :session-label "Fork of List numbers 1 to 60")
  (commands/put-handlers)
  ((commands/handlers "rename") model "")
  (check (= "Fork of List numbers 1 to 60" ((dialog/current model) :input)) "prefilled")
  (dialog/set-dialog model nil)
  (put model :session-label "fix the build")
  ((commands/handlers "rename") model "")
  (check (= "" ((dialog/current model) :input)) "an unforked session's prompt is not a name"))

(deftest "rename: a name saved empty says it was cleared, not a bare `Named:'"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model @{"title" :null})))
  (def model (m/make-model :session-id "s1"))
  (frame/update model (msg/window-size 100 30))
  (commands/put-handlers)
  ((commands/handlers "rename") model "")
  (frame/update model (msg/key :enter))
  (check (= "Name cleared: the first prompt's line names the session" (get-in model [:composer-status :text])) (get-in model [:composer-status :text]))
  (set commands/api-call was))

(deftest "rename: a name saved empty says it was cleared and names what the session goes by now"
  (def was commands/api-call)
  # The gateway answers a cleared name with the one its first prompt makes.
  (set commands/api-call (fn [model method path body then & _] (then model @{"title" "Run sleep 6 then say done"})))
  (def model (m/make-model :session-id "s1"))
  (frame/update model (msg/window-size 100 30))
  (commands/put-handlers)
  (put model :session-title "Old name")
  ((commands/handlers "rename") model "")
  (check (= "Old name" ((dialog/current model) :input)) "prefilled")
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (frame/update model (msg/key :enter))
  (check (= "Name cleared: now “Run sleep 6 then say done”" (get-in model [:composer-status :text])) (get-in model [:composer-status :text]))
  (set commands/api-call was))

(deftest "sessions: while a search is typed the arrows and Home move its caret; a rename brings the list back whole"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model (map |(table/clone $) entries)) (then model @{"title" (body "title")}))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (each c "tr" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :left))
  (frame/update model (msg/key "Z" :text "Z"))
  (check (= "tZr" (d :search)) (d :search))
  (frame/update model (msg/key :home))
  (frame/update model (msg/key "Y" :text "Y"))
  (check (= "YtZr" (d :search)) "Home goes to the query's start")
  (for _ 0 4 (frame/update model (msg/key :backspace)))
  (frame/update model (msg/key :delete)) (frame/update model (msg/key :delete)) (frame/update model (msg/key :delete)) (frame/update model (msg/key :delete))
  (each c "regex" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (= "s-a2" ((dialog/picker-highlighted-row d) :value)) "found")
  (frame/update model (msg/key :f2))
  (each c " now" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :enter))
  (check (= d (dialog/current model)) "back on the list")
  (check (= "" (d :search)) "its search cleared")
  (check (= "s-a2" ((dialog/picker-highlighted-row d) :value)) "on the row renamed")
  (set commands/api-call was))

(deftest "sessions: a search for fork lands on the fork, not on its parent's fork count; the parent shown for it reads muted"
  (def was commands/api-call)
  (def es [@{"id" "p" "title" "Second renamed" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 2}
           @{"id" "p1" "title" "fork ok" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 3}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "p"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (each c "fork" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (= "p1" ((dialog/picker-highlighted-row d) :value)) ((dialog/picker-highlighted-row d) :value))
  (check (= :muted ((find |(= "p" ($ :value)) (dialog/picker-visible-rows d)) :tone)) "the parent is context")
  (set commands/api-call was))

(deftest "sessions at 60 and 30 columns: whole columns drop, never a '1 …'; a title keeps its room"
  (def was commands/api-call)
  (def es [@{"id" "cur" "title" "Numbered list of the first sixty primes" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 5}
           @{"id" "n" "title" "Create notes.txt with three lines in it" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 6}
           @{"id" "n1" "title" "fork of notes" "parent_id" "n" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 7}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (each [w h] [[60 20] [30 10]]
    (def model (m/make-model :session-id "cur"))
    (frame/update model (msg/window-size w h))
    (commands/open-sessions-dialog model)
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def row (find |(string/find "Create" $) frame))
    (check row (string/join frame "\n"))
    (check (not (string/find "1 …" (string/join frame "\n"))) (string w ": " (string/join frame "\n")))
    (check (string/find (if (= w 60) "Create notes.txt with" "Create notes") row) (string w ": the title keeps its room: " row)))
  (set commands/api-call was))

(deftest "snapshots: newest first by when each was taken, not by name"
  (def dir (images/images-directory))
  (defn make [name saved &opt mtime]
    (os/mkdir dir) (os/mkdir (string dir "/" name))
    (if saved
      (spit (string dir "/" name "/manifest.json")
            (string "{\"format\":1,\"name\":\"" name "\",\"saved\":" saved ",\"bytes\":22528}"))
      (do (spit (string dir "/" name "/organism.jimage") "x")
          # The image file, not its folder: Windows touches no folder.
          (os/touch (string dir "/" name "/organism.jimage") mtime mtime))))
  # Renamed after it was taken: zzz-old sorts first backwards by name, yet is older.
  (make "zzz-old" 1700000000)
  (make "aaa-new" 1700100000)
  # No manifest: its image file's time says when.
  (make "mmm-mid" nil 1700050000)
  (check (deep= @["aaa-new" "mmm-mid" "zzz-old"] (commands/snapshot-names)) (string/format "%q" (commands/snapshot-names)))
  (def details (commands/snapshot-details))
  (check (= 1700100000000 (get-in details ["aaa-new" :saved])) (string/format "%q" details))
  (check (= 22528 (get-in details ["aaa-new" :bytes])) (string/format "%q" details))
  (check (= 1700050000000 (get-in details ["mmm-mid" :saved])) (string/format "%q" details))
  (each n ["zzz-old" "aaa-new" "mmm-mid"]
    (os/rm (string dir "/" n "/" (if (= n "mmm-mid") "organism.jimage" "manifest.json")))
    (os/rmdir (string dir "/" n))))

(deftest "snapshots: each row says when it was taken and how big, a detail that yields"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (def was-details commands/snapshot-details)
  (def taken (os/mktime {:year 2026 :month 11 :month-day 14 :hours 5 :minutes 7 :seconds 0} true))
  (set commands/snapshot-names (fn [] @["a-rather-long-snapshot-name-here" "snap-a"]))
  (set commands/snapshot-details (fn [] @{"a-rather-long-snapshot-name-here" {:saved (* 1000 taken) :bytes 22528}
                                          "snap-a" {:saved (* 1000 (- taken 86400))}}))
  (set commands/admin-call (fn [model op args then] (case op "images" (then model "snap-a  2026  1 MB  <- running now\n" false))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-snapshots-dialog model)
  (def d (dialog/current model))
  (def r (find |(= "a-rather-long-snapshot-name-here" ($ :value)) (d :rows)))
  (check (= "Dec 15 05:07 · 22 KB" (r :detail)) (string/format "%q" (r :detail)))
  (check (r :detail-yields) "the detail yields first")
  (def ra (find |(= "snap-a" ($ :value)) (d :rows)))
  (check (= "Dec 14 05:07" (ra :detail)) (string/format "%q" (ra :detail)))
  (check (= ["current" :success] (ra :badge)) "current still marked")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(and (string/find "a-rather-long-snapshot-name-here" $) (string/find "Dec 15 05:07 · 22 KB" $)) rows) (string/join rows "\n"))
  (frame/update model (msg/key :escape))
  (frame/update model (msg/window-size 44 18))
  (commands/open-snapshots-dialog model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "a-rather-long-snapshot-name-here" $) rows) (string "narrow: the name stays whole\n" (string/join rows "\n")))
  (frame/update model (msg/key :escape))
  (set commands/admin-call was-call)
  (set commands/snapshot-details was-details)
  (set commands/snapshot-names was-names))

(deftest "snapshots: the title's count follows a search, counting snapshots only, as /themes does"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (set commands/snapshot-names (fn [] @["snap-a" "snap-b"]))
  (set commands/admin-call (fn [model op args then] (when (= op "images") (then model "" false))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 80 24))
  (commands/open-snapshots-dialog model)
  (def d (dialog/current model))
  (defn typed [q] (put d :search q) (dialog/forget-visible-memo d) (dialog/shown-title d))
  (check (= "Snapshots (2)" (typed "")) "no search: the count alone")
  (check (= "Snapshots (0 of 2)" (typed "zzz")) (string/format "nothing matches: %q" (typed "zzz")))
  (check (= "Snapshots (1 of 2)" (typed "snap-b")) (string/format "one snapshot matches: %q" (typed "snap-b")))
  (check (= "Snapshots" (typed "fresh")) (string/format "Fresh from files is no snapshot, and no (0 of 2) over it: %q" (typed "fresh")))
  (frame/update model (msg/key :escape))
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "snapshots: a delete comes back to the list, on the next row, and says so"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (def names @["snap-c" "snap-b" "snap-a"])
  (set commands/snapshot-names (fn [] (array ;names)))
  (set commands/admin-call
       (fn [model op args then]
         (case op
           "images" (then model "" false)
           "image-delete" (do (array/remove names (index-of (first args) names))
                            (then model (string "snapshot " (first args) " deleted") false)))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (defn delete [name]
    (dialog/picker-reseat-selection (dialog/current model) name)
    (frame/update model (msg/key :delete))
    (check (= (string "Delete " name "?") ((dialog/current model) :title)) "asked first")
    (frame/update model (msg/key :down))
    (frame/update model (msg/key :enter)))
  (commands/open-snapshots-dialog model)
  (delete "snap-b")
  (def back (dialog/current model))
  (check (and back (= "Snapshots (2)" (back :title))) (string/format "the list again, rebuilt: %q" (and back (back :title))))
  (check (and back (= "snap-a" (dialog/picker-highlighted-value back))) "on the next row")
  (check (= "Snapshot snap-b deleted" (get-in model [:composer-status :text])) (string/format "%q" (model :composer-status)))
  (when back
    (delete "snap-a")
    (def back (dialog/current model))
    (check (and back (= "snap-c" (dialog/picker-highlighted-value back))) "the last one gone: on the one before")
    (check (= "Snapshot snap-a deleted" (get-in model [:composer-status :text])) (string/format "%q" (model :composer-status))))
  (frame/update model (msg/key :escape))
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "sessions at 60, 50 and 40 columns: a cut title ends two columns before the next column; the open one stays marked"
  (def was commands/api-call)
  (def now (* 1000 (os/time)))
  (def es [@{"id" "r" "title" "Investigate the flaky integration test in CI" "parent_id" :null "depth" 0
             "updated_at" (iso (- now 720000)) "working_directory" "/w" "message_count" 6}
           @{"id" "f" "title" "A rather long session title for the fork" "parent_id" "r" "depth" 1
             "updated_at" (iso (- now 360000)) "working_directory" "/w" "message_count" 2}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (each [w h] [[60 20] [50 18] [40 16]]
    (def model (m/make-model :session-id "f"))
    (frame/update model (msg/window-size w h))
    (commands/open-sessions-dialog model)
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def shown (string w ":\n" (string/join frame "\n")))
    (def rows (filter |(or (string/find "Investigate" $) (string/find "A rather" $)) frame))
    (check (= 2 (length rows)) shown)
    (each r rows
      # What follows a cut title (its badge passed over) up to the next column.
      (when-let [at (string/find "…" r)]
        (def after (string/slice r (+ at (length "…"))))
        (def after (if (string/has-prefix? " current" after) (string/slice after (length " current")) after))
        (def gap (- (length after) (length (string/triml after))))
        (check (or (empty? (string/trim after)) (< gap 4)) (string "no blank columns left unused: " shown))))
    (def cur (find |(string/find "A rather" $) rows))
    (check (and cur (string/find "current" cur)) (string "the open one marked: " shown))
    (frame/update model (msg/key :escape)))
  (set commands/api-call was))

(deftest "sessions: a fork not yet sent does not bring its tree up to today"
  (def es [@{"id" "new" "depth" 0 "updated_at" "2026-12-18T08:00:00Z"}
           @{"id" "old" "depth" 0 "updated_at" "2026-12-14T08:00:00Z"}
           @{"id" "f" "depth" 1 "parent_id" "old" "updated_at" "2026-12-19T08:00:00Z" "unsent" true}])
  (def out (commands/newest-trees-first es))
  (check (deep= @["new" "old" "f"] (map |($ "id") out)) (string/format "%q" (map |($ "id") out)))
  (check (= (format/iso-8601-ms "2026-12-14T08:00:00Z") ((out 1) "tree_updated_ms")) "the tree keeps its own day"))

(deftest "snapshots at 40 and 30: the running row's title gives way to no detail of its own"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (set commands/snapshot-names (fn [] @["2026-12-14-0251"]))
  (set commands/admin-call (fn [model op args then] (case op "images" (then model "" false))))
  (each [w whole] [[40 "Fresh from files"] [30 "Fresh from…"]]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size w 14))
    (commands/open-snapshots-dialog model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find (string whole " current") $) rows) (string w ":\n" (string/join rows "\n")))
    (frame/update model (msg/key :escape)))
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "sessions: the This folder tab names each row's turns, not the folder; All names the folders"
  (def was commands/api-call)
  (def here (string/trimr (os/cwd) "/\\"))
  (def es [@{"id" "h1" "title" "say hi" "parent_id" :null "depth" 0 "updated_at" today "working_directory" here "turn_count" 3}
           @{"id" "h2" "title" "say bye" "parent_id" :null "depth" 0 "updated_at" today "working_directory" here "turn_count" 1}
           @{"id" "o1" "title" "elsewhere" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/other" "turn_count" 2}])
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) es)))))
  (def model (m/make-model :session-id "h1"))
  (frame/update model (msg/window-size 120 36))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (frame/compose-frame model)
  (def mine (filter |($ :value) (dialog/picker-visible-rows d)))
  (check (= 2 (length mine)) "this folder's two sessions")
  (each r mine (check (and (string/find "turn" (r :detail)) (not (string/find "/" (r :detail))))
                      (string "This folder: " (r :detail))))
  (frame/update model (msg/key :tab))
  (frame/compose-frame model)
  (def all (filter |($ :value) (dialog/picker-visible-rows d)))
  (check (= 3 (length all)) "every session on All")
  (check (string/find "/other" ((find |(= "o1" ($ :value)) all) :detail)) "All: the folders named")
  (frame/update model (msg/key :escape))
  (set commands/api-call was))

(deftest "sessions: leaving a fork /context touched, still with no prompt, says nothing was kept"
  (def was commands/api-call)
  # /context made the gateway list the fork, with no message of its own.
  (def mine [;(map |(table/clone $) entries)
             @{"id" "s-f" "parent_id" "s-a" "depth" 1 "title" :null "message_count" 0 "updated_at" today "working_directory" "/w"}])
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) mine)))))
  (def fork (m/make-model :session-id "s-f"))
  (put fork :standby-fork @{"id" "s-f" "parent_id" "s-a" "title" nil "message_count" 0 "unsent" true})
  (frame/update fork (msg/window-size 100 30))
  (commands/open-sessions-dialog fork)
  (def d (dialog/current fork))
  (check ((find |(= "s-f" ($ "id")) (commands/with-standby-fork fork mine)) "unsent") "listed empty, it is still unsent")
  (dialog/picker-tab-pick fork 1)
  (dialog/picker-reseat-selection d "s-b")
  (frame/update fork (msg/key :enter))
  (check (= "Left the unsent fork: nothing was kept" (get-in fork [:composer-status :text] "")) (get-in fork [:composer-status :text] ""))
  (set commands/api-call was))

(deftest "sessions: a folder reads the same on every row of it; short of room the forks count goes, not the folder"
  (def long "/tmp/claude-0/s/277907002467/scratchpad/agents/r18c/home/work")
  (def es [@{"id" "p" "title" "say hi" "parent_id" :null "depth" 0 "updated_at" today "working_directory" long}
           @{"id" "p1" "title" "a fork" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" long}
           @{"id" "o" "title" "other" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/tmp/x/tui/home/work"}])
  (each w [22 30 40]
    (def rows (commands/session-tree-rows es @{"p" true} nil NOW-MS w))
    (def [p p1] [(find |(= "p" ($ :value)) rows) (find |(= "p1" ($ :value)) rows)])
    (check (string/has-prefix? (p1 :detail) (p :detail)) (string w ": one folder, one text: " (p :detail) " | " (p1 :detail)))
    (check (string/find "/" (p :detail)) (string w ": the parent keeps its folder: " (p :detail)))
    (when (>= w 30) (check (string/find "1 fork" (p :detail)) (string w ": with room, the forks counted: " (p :detail))))))

(deftest "sessions: a narrow footer keeps esc close before the fold hint"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) entries))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (dialog/picker-reseat-selection d "s-a")
  (def ks (map first ((d :footer-hints) d)))
  (check (< (index-of "esc" ks) (index-of "→" ks)) (string "esc comes before the fold hint: " (string/join ks " ")))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: /resume ID and /new say an unsent fork was left"
  (def was-api commands/api-call)
  (def was-lane commands/lane-call)
  (set commands/api-call (fn [model method path body then & _] (then model @{"id" "s-a" "title" "Build the parser"})))
  (set commands/lane-call (fn [model cmd then] (then model @{"response" @{"session_id" "s-new"}})))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (defn forked [] (def model (m/make-model :session-id "s-f"))
    (put model :standby-fork @{"id" "s-f" "parent_id" "s-a" "title" nil "message_count" 0 "unsent" true})
    (frame/update model (msg/window-size 100 30))
    model)
  (def model (forked))
  ((commands/handlers "sessions") model "s-a")
  (check (= "Left the unsent fork: nothing was kept" (said model)) (string "/resume ID: " (said model)))
  (def model (forked))
  ((commands/handlers "clear") model "")
  (check (= "Left the unsent fork: nothing was kept" (said model)) (string "/new: " (said model)))
  (def plain (m/make-model :session-id "s-b"))
  (frame/update plain (msg/window-size 100 30))
  ((commands/handlers "sessions") plain "s-a")
  (check (= "Opened “Build the parser”" (said plain)) (string "no fork left, the session is named: " (said plain)))
  (set commands/api-call was-api)
  (set commands/lane-call was-lane))

(deftest "sessions: a draft typed in an unsent fork goes to the history when the fork is left"
  (def was-api commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model @{"id" "s-a" "title" "Build the parser"})))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (def model (m/make-model :session-id "s-f"))
  (put model :standby-fork @{"id" "s-f" "parent_id" "s-a" "title" nil "message_count" 0 "unsent" true})
  (frame/update model (msg/window-size 100 30))
  (editor/insert (model :editor) "draft words here")
  ((commands/handlers "sessions") model "s-a")
  (check (= "Left the unsent fork: your draft is kept in history (↑)" (said model)) (said model))
  (check (= "" (editor/value (model :editor))) "the parent's composer holds no draft of the fork's")
  (check (= "draft words here" (first (model :prompt-history))) "the draft is first in the history")
  (check (nil? (get (model :prompt-stashes) "s-f")) "and kept under no fork that is gone")
  (set commands/api-call was-api))

(deftest "sessions: /resume finds a session by its id without s- or in lower case"
  (def was commands/api-call)
  (def asked @[])
  (set commands/api-call (fn [model method path body then & _]
                           (array/push asked path)
                           (then model (case (first (string/split "?" path))
                                         "/api/gateway/sessions/s-MDW6M2YQ" @{"id" "s-MDW6M2YQ" "title" "say kiwi"}
                                         "/api/gateway/sessions" @[]
                                         @{:error "not found"}))))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (each typed ["MDW6M2YQ" "mdw6m2yq" "S-mdw6m2yq"]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size 100 30))
    ((commands/handlers "sessions") model typed)
    (check (= "Opened “say kiwi”" (said model)) (string typed ": " (said model)))
    (check (= "s-MDW6M2YQ" (model :session-id)) (string typed ": switched")))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "nope")
  (check (= "No session named “nope”: /sessions alone lists them" (said model)) (string "an unknown id is refused as typed: " (said model)))
  (set commands/api-call was))

(deftest "sessions: /resume finds a session by the start of its id, when only one id starts so"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (case (first (string/split "?" path))
                                         "/api/gateway/sessions"
                                         @[@{"id" "s-WCP9PN8G"} @{"id" "s-AB12CD34"} @{"id" "s-AB12XY00"}]
                                         "/api/gateway/sessions/s-WCP9PN8G" @{"id" "s-WCP9PN8G" "title" "say grape"}
                                         @{:error "not found"}))))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (each typed ["WCP9" "wcp9" "s-wcp9"]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size 100 30))
    ((commands/handlers "sessions") model typed)
    (check (= "Opened “say grape”" (said model)) (string typed ": " (said model)))
    (check (= "s-WCP9PN8G" (model :session-id)) (string typed ": switched")))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "ab12")
  (check (= "2 session ids start with ab12: type more of the id" (said model)) (string "two match: " (said model)))
  (check (= "s-b" (model :session-id)) "and nothing moves")
  (set commands/api-call was))

(deftest "sessions: over an empty boxed composer a one-line note stays on one row on a narrow window"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) entries)))))
  (each w [20 26 30]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size w 24))
    (commands/open-sessions-dialog model)
    (dialog/picker-reseat-selection (dialog/current model) "s-b")
    (frame/update model (msg/key :enter))
    (check (= "Already in this session" (get-in model [:composer-status :text])) "the note said whole")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def at (find-index |(string/find "Already" $) rows))
    (check (and at (string/find "…" (rows at)) (not (string/find "session" (get rows (inc at) ""))))
           (string/format "%d columns: one row, cut with …: %q" w rows)))
  (set commands/api-call was))

(deftest "sessions: /agents with under 4 characters of an id opens nothing; an untitled session opened is named by id and folder"
  (def was commands/api-call)
  (def asked @[])
  (set commands/api-call (fn [model method path body then & _]
                           (array/push asked path)
                           (then model (case (first (string/split "?" path))
                                         "/api/gateway/sessions" @[@{"id" "s-ZZQ4PN8G"} @{"id" "s-AB12CD34"}]
                                         "/api/gateway/sessions/s-ZZQ4PN8G" @{"id" "s-ZZQ4PN8G" "title" :null "cwd" "/elsewhere/other"}
                                         @{:error "not found"}))))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "zz")
  (check (= "s-b" (model :session-id)) "two letters move nothing")
  (check (= "No session named “zz”: type at least 4 characters of an id, or part of a name; /sessions alone lists them" (said model)) (said model))
  (check (find |(string/has-prefix? "/api/gateway/sessions?" $) asked) "the list is read for a session named so")
  ((commands/handlers "sessions") model "zzq4")
  (check (= "s-ZZQ4PN8G" (model :session-id)) "four characters find it")
  (check (= "Opened s-ZZQ4PN8G (untitled, in /elsewhere/other)" (said model)) (said model))
  (set commands/api-call was))

(deftest "sessions: in the All tab, where the folder takes the turns' column, an unsent fork still says unsent"
  (def es [@{"id" "a" "title" "one" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w/tui/work" "turn_count" 2}
           @{"id" "f" "parent_id" "a" "depth" 1 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w/tui/work"
             "message_count" 0 "unsent" true}
           @{"id" "b" "title" "two" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/v/r23/work" "turn_count" 1}])
  (def rows (commands/session-tree-rows es @{"a" true} nil NOW-MS 60))
  (def unsent (find |(= "f" ($ :value)) rows))
  (check (and unsent (string/find "tui" (unsent :detail)) (string/find "unsent" (unsent :detail)))
         (string "the unsent fork names its folder and says unsent: " (and unsent (unsent :detail))))
  (def a (find |(= "a" ($ :value)) rows))
  (check (and a (string/find "1 fork" (a :detail)) (not (string/find "unsent" (a :detail)))) (string "its parent: " (and a (a :detail)))))

(deftest "sessions: a folded tree under Today reads the age of the fork worked in today, not its 5-day-old root's"
  (def now (* 1000 (os/time)))
  (def es [@{"id" "r" "title" "Run ls then say done" "parent_id" :null "depth" 0 "updated_at" (iso (- now (* 5 86400000))) "working_directory" "/w"}
           @{"id" "r1" "title" "the fork" "parent_id" "r" "depth" 1 "updated_at" (iso (- now 180000)) "working_directory" "/w"}])
  (def sorted (commands/newest-trees-first es))
  (def folded (commands/session-tree-rows sorted @{} nil now 60))
  (check (= (format/day-heading (- now 180000) now) ((first folded) :label)) "the tree sits under its fork's day")
  (def root (find |(= "r" ($ :value)) folded))
  (check (string/has-prefix? "3m ago" (root :detail)) (string "folded, the root reads its tree's age: " (root :detail)))
  (def opened (commands/session-tree-rows sorted @{"r" true} nil now 60))
  (check (string/has-prefix? "5d ago" ((find |(= "r" ($ :value)) opened) :detail)) "opened, the root reads its own age")
  (check (string/has-prefix? "3m ago" ((find |(= "r1" ($ :value)) opened) :detail)) "and the fork its own"))

(deftest "sessions: a short folder column keeps the folder that tells two apart, not their shared end"
  (check (= "…/r24c/…" (commands/short-folder "/tmp/x/r24c/home/work" 11 2)) (commands/short-folder "/tmp/x/r24c/home/work" 11 2))
  (check (= "…/tui/…" (commands/short-folder "/tmp/x/tui/work" 8 1)) (commands/short-folder "/tmp/x/tui/work" 8 1))
  (def es [@{"id" "s-p" "title" "say hi" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/tmp/agents/r24c/home/work"}
           @{"id" "s-q" "title" "run ls" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/tmp/scratchpad/tui/home/work"}])
  (def rows (commands/session-tree-rows es @{} nil NOW-MS 21))
  (def p ((find |(= "s-p" ($ :value)) rows) :detail))
  (def q ((find |(= "s-q" ($ :value)) rows) :detail))
  (check (string/find "r24c" p) (string "the first names r24c: " p))
  (check (string/find "tui" q) (string "the second names tui: " q)))

(deftest "sessions: a wide folder column shows the plain end when it already reaches the folder that tells two apart"
  (def a "/tmp/claude-0/s/277907002467/scratchpad/agents/r26c/home/work")
  (def b "/tmp/claude-0/s/277907002467/scratchpad/tui/home/work")
  (check (= "…/scratchpad/agents/r26c/home/work" (commands/short-folder a 34 2)) (commands/short-folder a 34 2))
  (check (= "…/scratchpad/agents/r26c/home/work" (commands/short-folder a 40 2)) (commands/short-folder a 40 2))
  (check (= "…/scratchpad/tui/home/work" (commands/short-folder b 30 2)) (commands/short-folder b 30 2))
  (check (= "…/r26c/home/work" (commands/short-folder a 20 2)) (commands/short-folder a 20 2))
  (check (= "…/r26c/…/work" (commands/short-folder a 14 2)) (commands/short-folder a 14 2)))

(deftest "sessions: /resume s-N9Q says the 4 characters it wants come after s-"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model (if (string/has-prefix? "/api/gateway/sessions?" path) @[] @{:error "not found"}))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "s-N9Q")
  (check (= "No session named “s-N9Q”: type at least 4 characters of an id after s-; /sessions alone lists them"
            (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text] ""))
  (set commands/api-call was))

(deftest "sessions: a search opens a session's arrow only over a fork it lists"
  (def was commands/api-call)
  (def es [@{"id" "p" "title" "Run sleep 8 then say done" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 2}
           @{"id" "p1" "title" "Fourth" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 3}
           @{"id" "p2" "title" "Side quest" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 3}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "p"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (defn typed [text] (each c text (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c)))))
  (defn root [] (find |(= "p" ($ :value)) (dialog/picker-visible-rows d)))
  (typed "sleep")
  (check (deep= @["p"] (map |($ :value) (dialog/picker-visible-rows d))) "only the session matches")
  (check (string/has-prefix? "▸ " ((root) :label)) (string "no fork listed under it, so folded: " ((root) :label)))
  (check (find |(string/find "▸ Run sleep" $) (map mouse/plain-frame-row (frame/compose-frame model))) "and painted so")
  (for _ 0 5 (frame/update model (msg/key :backspace)))
  (typed "quest")
  (check (string/has-prefix? "▾ " ((root) :label)) (string "its matching fork listed under it: " ((root) :label)))
  (set commands/api-call was))

(deftest "sessions: /resume NAME opens the session listed by that name; two named so are told apart or refused"
  (def was commands/api-call)
  (def es [@{"id" "s-FLOWAAAA" "title" "Flows main"}
           @{"id" "s-FLOWBBBB" "title" "flows main"}
           @{"id" "s-RUNSLEEP" "title" :null "prompt" "Run sleep 8 then say done\nand more"}
           @{"id" "s-HI000000" "title" "Hi"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         (if-let [e (find |(= path (string "/api/gateway/sessions/" ($ "id"))) es)] (table/clone e)
                                           @{:error "not found"})))))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (defn run [here typed]
    (def model (m/make-model :session-id here))
    (frame/update model (msg/window-size 100 30))
    ((commands/handlers "sessions") model typed)
    model)
  (def a (run "s-b" "run sleep 8 then say done"))
  (check (= "s-RUNSLEEP" (a :session-id)) (string "a first prompt names it, case aside: " (said a)))
  (def h (run "s-b" "hi"))
  (check (= "s-HI000000" (h :session-id)) (string "a two-letter name opens: " (said h)))
  (def p (run "s-b" "Run sleep"))
  (check (= "s-RUNSLEEP" (p :session-id)) (string "the one name it begins: " (said p)))
  (def two (run "s-b" "Flows main"))
  (check (= "s-b" (two :session-id)) "two named so: nothing moves")
  # The list opens on All, searched for the name: both rows, to pick one.
  (def d (dialog/current two))
  (check (and d (= :sessions (d :kind))) "two named so: the sessions list opens")
  (check (= "Flows main" (d :search)) (string/format "searched for the name: %j" (d :search)))
  (check (= 1 (d :tab)) "on All, wherever the two began")
  (def ids (filter string? (map |($ :value) (dialog/picker-visible-rows d))))
  (check (deep= @["s-FLOWAAAA" "s-FLOWBBBB"] (sort ids)) (string/format "both rows: %j" ids))
  (def other (run "s-FLOWBBBB" "Flows main"))
  (check (= "s-FLOWAAAA" (other :session-id)) (string "from one of the two, the other: " (said other)))
  (def none (run "s-b" "Nothing like it"))
  (check (= "No session named “Nothing like it”: /sessions alone lists them" (said none)) (said none))
  (set commands/api-call was))


(deftest "sessions: a narrow footer keeps enter open, the row's own action, beside esc close"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) entries)))))
  (each [w h] [[50 7] [40 7] [40 16] [50 16]]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size w h))
    (commands/open-sessions-dialog model)
    (frame/compose-frame model)
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (def keys (find |(string/find "esc  close" $) rows))
    (check (and keys (string/find "enter  open" keys)) (string/format "%dx%d: %q" w h rows))
    (frame/update model (msg/key :escape)))
  (set commands/api-call was))

(deftest "sessions: Tab keeps the highlighted session when the other tab lists it, else seats on the open one"
  (def was commands/api-call)
  (def here (string/trimr (os/cwd) "/\\"))
  (def es [@{"id" "o1" "title" "elsewhere newest" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/other"}
           @{"id" "h1" "title" "Flows main" "parent_id" :null "depth" 0 "updated_at" yesterday "working_directory" here}
           @{"id" "h1f" "title" "Fig fork" "parent_id" "h1" "depth" 1 "updated_at" yesterday "working_directory" here}
           @{"id" "h2" "title" "older here" "parent_id" :null "depth" 0 "updated_at" yesterday "working_directory" here}])
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) es)))))
  (def model (m/make-model :session-id "h1f"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= 0 (d :tab)) "opens on This folder")
  (dialog/picker-reseat-selection d "h1f")
  (frame/update model (msg/key :tab))
  (check (= 1 (d :tab)) "Tab: All")
  (check (= "h1f" (dialog/picker-highlighted-value d)) (string "the open fork still highlighted: " (dialog/picker-highlighted-value d)))
  (dialog/picker-reseat-selection d "h2")
  (frame/update model (msg/key :tab))
  (check (= "h2" (dialog/picker-highlighted-value d)) "back on This folder, on the same session")
  (frame/update model (msg/key :tab))
  (dialog/picker-reseat-selection d "o1")
  (frame/update model (msg/key :tab))
  (check (= "h1f" (dialog/picker-highlighted-value d)) (string/format "a session This folder does not list: the open one %q %q" (dialog/picker-highlighted-value d) (map |($ :value) (dialog/picker-visible-rows d))))
  (frame/update model (msg/key :escape))
  (set commands/api-call was))

(deftest "sessions: F2 on a session named only by its first prompt opens an empty field; a given name is pre-filled"
  (def was commands/api-call)
  (def here (string/trimr (os/cwd) "/\\"))
  # A short first prompt names its session: the gateway lists it as the title.
  (def es [@{"id" "p1" "title" "say fig in one word" "prompt" "say fig  in one word" "parent_id" :null "depth" 0 "updated_at" today "working_directory" here}
           @{"id" "n1" "title" "hi again" "prompt" "say hi" "parent_id" :null "depth" 0 "updated_at" yesterday "working_directory" here}])
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) es)))))
  (def model (m/make-model :session-id "x"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (dialog/picker-reseat-selection d "p1")
  (frame/update model (msg/key :f2))
  (check (= "" ((dialog/current model) :input)) (string "the prompt is no name to type onto: " ((dialog/current model) :input)))
  (frame/update model (msg/key :escape))
  (dialog/picker-reseat-selection d "n1")
  (frame/update model (msg/key :f2))
  (check (= "hi again" ((dialog/current model) :input)) "a name given is pre-filled")
  (frame/update model (msg/key :escape))
  (frame/update model (msg/key :escape))
  (set commands/api-call was))

(deftest "sessions: an unknown name is told the verb alone lists them, never to type the command just typed"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) @[] @{:error "not found"}))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (each verb ["sessions" "resume"]
    (commands/execute-slash-command model (string "/" verb " zzzq"))
    (def said (get-in model [:composer-status :text] ""))
    (check (= (string "No session named “zzzq”: /" verb " alone lists them") said) (string verb ": " said))
    (editor/reset (model :editor)))
  (set commands/api-call was))

(deftest "sessions: /resume WORDS finds a name that holds them, and several open the list searched for them"
  (def was commands/api-call)
  (def es [@{"id" "s-QUICKFOX" "title" "the quick brown fox jumps over the lazy dog" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "s-SLEEP4AA" "title" "Run sleep 4 then count files" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "s-SLEEP8BB" "title" "Run sleep 8 then say ok" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         (or (when-let [e (find |(= path (string "/api/gateway/sessions/" ($ "id"))) es)] (table/clone e))
                                             @{:error "not found"})))))
  (defn said [model] (get-in model [:composer-status :text] ""))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "quick brown")
  (check (= "s-QUICKFOX" (model :session-id)) (string "words inside a name find it: " (said model)))
  (each words ["Run sleep" "then"]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size 100 30))
    ((commands/handlers "sessions") model words)
    (check (= "s-b" (model :session-id)) "several move nothing")
    (def d (dialog/current model))
    (check (and d (= "Sessions" (d :title)) (= words (d :search))) (string words ": the list opens searched for them: " (said model))))
  (set commands/api-call was))

(deftest "sessions: at 30 columns the tab strip shows both tabs and their counts, closed up, not one cut to …"
  (def was commands/api-call)
  (def many (seq [i :range [0 23]] @{"id" (string "s-" i) "title" (string "t" i) "parent_id" :null "depth" 0
                                      "updated_at" today "working_directory" (if (< i 3) (os/cwd) "/elsewhere")}))
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) many))))
  (def model (m/make-model :session-id "s-0"))
  (frame/update model (msg/window-size 30 12))
  (commands/open-sessions-dialog model)
  (each _ [0 1]
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def strip (or (find |(string/find "All" $) rows) ""))
    (check (and (string/find "This folder" strip) (string/find "All 23" strip) (not (string/find "…" strip)))
           (string/format "tab %d: %q" ((dialog/current model) :tab) strip))
    (frame/update model (msg/key :tab)))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: scrolling down never shows a day's first session without its heading"
  (def was commands/api-call)
  (def day 86400000)
  (def many @[@{"id" "s-now" "title" "say hi in three words" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}])
  (each i (range 1 22)
    (array/push many @{"id" (string "s-" i) "title" (string "older " i) "parent_id" :null "depth" 0
                       "updated_at" (iso (- NOW-MS (* day (+ 2 (div i 4))))) "working_directory" "/w"}))
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) many))))
  (def model (m/make-model :session-id "s-now"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (while (not= 1 (d :tab)) (frame/update model (msg/key :tab)))
  (var scrolled false)
  (each _ (range 24)
    (frame/update model (msg/key :down))
    (frame/compose-frame model)
    (def rows (dialog/picker-visible-rows d))
    (def off (or (d :view-offset) 0))
    (when (pos? off) (set scrolled true))
    (check (not (and (pos? off) (get (rows (dec off)) :heading) (not (get (rows off) :heading))))
           (string/format "offset %d: %q under no heading" off (get (rows off) :label))))
  (check scrolled "the list scrolled")
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: a folded session holding the one open now says so on its row"
  (def badge (fn [rows id] ((find |(= id ($ :value)) rows) :badge)))
  # Folded at the top: its row is the only mark of where the open fork is.
  (def top (commands/session-tree-rows entries @{} "s-a1x" NOW-MS))
  (check (deep= ["current inside" :success] (badge top "s-a")) (string/format "%q" (badge top "s-a")))
  # Opened one level: the fork still folded over it carries the mark, not its parent.
  (def one (commands/session-tree-rows entries @{"s-a" true} "s-a1x" NOW-MS))
  (check (nil? (badge one "s-a")) "an open parent shows the fork's own row instead")
  (check (deep= ["current inside" :success] (badge one "s-a1")) (string/format "%q" (badge one "s-a1")))
  (check (nil? (badge one "s-a2")) "a sibling holds nothing")
  # One that holds another session than the open one is not marked.
  (check (nil? (badge (commands/session-tree-rows entries @{} "s-b" NOW-MS) "s-a")) "nothing inside"))

(deftest "sessions: deep in a day's sessions its heading stays pinned over the list's top row"
  (def was commands/api-call)
  (def day 86400000)
  (def many @[@{"id" "s-now" "title" "say hi in three words" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}])
  (each i (range 1 22)
    (array/push many @{"id" (string "s-" i) "title" (string "older " i) "parent_id" :null "depth" 0
                       "updated_at" (iso (- NOW-MS (* day (+ 2 (div i 8))))) "working_directory" "/w"}))
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) many))))
  (def model (m/make-model :session-id "s-now"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (while (not= 1 (d :tab)) (frame/update model (msg/key :tab)))
  (def headings (seq [r :in (dialog/picker-visible-rows d) :when (r :heading)] (r :label)))
  (var deep false)
  (defn check-view [what]
    (def frame-rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def [y] (dialog/dialog-body-band model d))
    (def top (string/trim (frame-rows y)))
    (def rows (dialog/picker-visible-rows d))
    (def off (or (d :view-offset) 0))
    (when (and (pos? off) (not (get (rows off) :heading)) (not (get (rows (dec off)) :heading))) (set deep true))
    (check (find |(string/has-prefix? $ top) headings) (string/format "%s, offset %d: the list opens on %q" what off top))
    (def sel ((rows (d :selection)) :label))
    (check (find |(string/find sel $) (array/slice frame-rows (inc y))) (string/format "%s: the selected %q shows" what sel)))
  (each i (range 20) (frame/update model (msg/key :down)) (check-view (string "down " i)))
  # The pinned heading takes no pointer: the row under it is not picked.
  (def before (d :selection))
  (check deep "by now deep inside a day")
  (check (not (dialog/dialog-apply-hover model (first (dialog/dialog-body-band model d)))) "the heading row is no session")
  (check (= before (d :selection)) "the selection stays")
  (each i (range 4) (frame/update model (msg/key :down)) (check-view (string "down " (+ 20 i))))
  (each i (range 24) (frame/update model (msg/key :up)) (check-view (string "up " i)))
  (check deep "the view went deep inside a day")
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: This folder is the open session's folder, the one the footer names, not the shell's"
  (def model (m/make-model :session-id "s-x"))
  (frame/update model (msg/window-size 100 30))
  (put model :session-cwd "/elsewhere/work/")
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= "/elsewhere/work" ((first (d :tabs)) :value)) (string "This folder: " ((first (d :tabs)) :value))))

(import /nodecode/tui/paint)

(deftest "sessions: leaving an unsent fork for its untitled parent names the header by the parent's own prompt"

  (def was commands/api-call)
  (def mine (map |(merge (table/clone $) (if (= "s-a1" ($ "id")) @{"title" :null "prompt" "say the word yellow"} @{})) entries))
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) mine)))))
  (def fork (m/make-model :session-id "s-f"))
  (put fork :standby-fork @{"id" "s-f" "parent_id" "s-a1" "title" nil "message_count" 0 "unsent" true})
  (put fork :session-label "Fork of say the word yellow")
  (frame/update fork (msg/window-size 100 30))
  (commands/open-sessions-dialog fork)
  (def d (dialog/current fork))
  (dialog/picker-tab-pick fork 1)
  (frame/update fork (msg/key :right))
  (dialog/picker-reseat-selection d "s-a1")
  (frame/update fork (msg/key :enter))
  (check (= "Left the unsent fork: nothing was kept" (get-in fork [:composer-status :text] "")) (get-in fork [:composer-status :text] ""))
  (check (= "say the word yellow" (paint/session-display-title fork nil)) (string "the header: " (paint/session-display-title fork nil)))
  (set commands/api-call was))

(deftest "snapshots: Enter on the one running keeps the list open on it, saying so, and its footer offers no switch"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (def calls @[])
  (set commands/snapshot-names (fn [] @["snap-b" "snap-a"]))
  (set commands/admin-call
       (fn [model op args then]
         (array/push calls [op ;args])
         (when (= op "images") (then model "snap-a  2026  1 MB  <- running now\nsnap-b  2026  1 MB\n" false))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-snapshots-dialog model)
  (def d (dialog/current model))
  (check (= "snap-a" ((dialog/picker-highlighted-row d) :value)) "on the one running")
  (check (not (index-of "enter" (map first ((d :footer-hints) d)))) "no enter switch on it")
  (frame/update model (msg/key :enter))
  (check (= d (dialog/current model)) "Enter keeps the list open")
  (check (= "snap-a" ((dialog/picker-highlighted-row d) :value)) "on the same row")
  (check (= "Already running from snapshot snap-a" (get-in model [:composer-status :text])) (string/format "%j" (model :composer-status)))
  (check (not (find |(= "image-switch" (first $)) calls)) "nothing sent")
  (dialog/picker-reseat-selection d "snap-b")
  (check (index-of "enter" (map first ((d :footer-hints) d))) "another row offers enter switch")
  (dialog/picker-reseat-selection d "fresh")
  (check (deep= @["enter" "esc"] (map first ((d :footer-hints) d))) (string/format "fresh: %j" ((d :footer-hints) d)))
  (frame/update model (msg/key :escape))
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "sessions: at any width the folder column never gives two folders one name, and keeps one form on every row"
  (def es [@{"id" "s-p" "title" "Blue parent" "parent_id" :null "depth" 0 "updated_at" today
             "working_directory" "/tmp/c/s/27/scratchpad/agents/r44c/home/work"}
           @{"id" "s-q" "title" "Run ls then say done" "parent_id" :null "depth" 0 "updated_at" today
             "working_directory" "/tmp/c/s/27/scratchpad/tui/home/work"}
           @{"id" "s-r" "title" "Yellow fork" "parent_id" :null "depth" 0 "updated_at" today
             "working_directory" "/tmp/c/s/27/scratchpad/tui/home/work"}])
  (loop [w :range [14 60]]
    (def rows (commands/session-tree-rows es @{} nil NOW-MS w))
    (defn folder [id] (string/trim (string/slice ((find |(= id ($ :value)) rows) :detail) 8)))
    (def p (folder "s-p"))
    (def q (folder "s-q"))
    (check (or (empty? p) (not= p q)) (string/format "%d: the two folders read apart: %q %q" w p q))
    (check (= q (folder "s-r")) (string w ": one folder reads the same on each of its rows"))
    (check (not (and (string/has-suffix? "/…" p) (string/has-suffix? "/…/work" q)))
           (string/format "%d: one form on every row: %q %q" w p q))
    (check (not (and (string/has-suffix? "/…" q) (string/has-suffix? "/…/work" p)))
           (string/format "%d: one form on every row: %q %q" w p q))))

(deftest "sessions: a wider window never drops the folder, from one row or from all"
  # Two folders with one shared end, the forked session's the longer:
  # the forks count's room gives way before a folder names nothing.
  (def es [@{"id" "a" "title" "Say the word blue" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z"
             "working_directory" "/tmp/agents/r45c/home/work"}
           @{"id" "a1" "title" "fork" "parent_id" "a" "depth" 1 "updated_at" "2026-12-14T08:00:00Z"
             "working_directory" "/tmp/agents/r45c/home/work"}
           @{"id" "b" "title" "Run ls" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z"
             "working_directory" "/tmp/tui/home/work"}])
  (var shown-at nil)
  (for width 14 50
    (def rows (filter |($ :value) (commands/session-tree-rows es @{} nil NOW-MS width)))
    (def named (map |(truthy? (string/find "/" ($ :detail))) rows))
    (check (or (all truthy? named) (not (some truthy? named)))
           (string "every row or none at " width ": " (string/join (map |($ :detail) rows) " | ")))
    (if (all truthy? named)
      (unless shown-at (set shown-at width))
      (check (nil? shown-at) (string "shown from " shown-at ", gone at " width))))
  (check shown-at "the folder shows once there is room"))

(deftest "sessions: → on the last row in view brings the forks it opens into view"
  (def was commands/api-call)
  (def many @[;(seq [i :range [0 14]]
                 @{"id" (string "s-" i) "title" (string "plain " i) "parent_id" :null "depth" 0
                   "updated_at" today "working_directory" "/w"})
              @{"id" "s-p" "title" "Printf demo" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
              @{"id" "s-pf" "title" "Run sleep then say done" "parent_id" "s-p" "depth" 1 "updated_at" today "working_directory" "/w"}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) many))))
  (def model (m/make-model :session-id "s-0"))
  (frame/update model (msg/window-size 80 20))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (dialog/picker-reseat-selection d "s-p")
  (check (string/find "Printf demo" (screen)) "the session in view")
  (check (not (string/find "Run sleep" (screen))) "on the last row, its fork below the view")
  (frame/update model (msg/key :right))
  (check (string/find "Run sleep then say done" (screen)) "its fork comes into view")
  (check (= "s-p" ((dialog/picker-highlighted-row d) :value)) "the session still highlighted")
  (check (string/find "Printf demo" (screen)) "and still in view")
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: a search that folds the session holding the open fork badges it current inside"
  (def was commands/api-call)
  (def es [@{"id" "p" "title" "Say the word blue" "prompts" ["Run sleep 6 then say done"] "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 2}
           @{"id" "p1" "title" "Teal again" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 3}
           @{"id" "q" "title" "Other" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 2}
           @{"id" "q1" "title" "Run sleep 6 again" "parent_id" "q" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 3}])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "p1"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (each c "sleep 6" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (defn row [id] (find |(= id ($ :value)) (dialog/picker-visible-rows d)))
  (check (string/has-prefix? "▸ " ((row "p") :label)) ((row "p") :label))
  (check (deep= ["current inside" :success] ((row "p") :badge)) (string/format "the open fork's place said: %j" ((row "p") :badge)))
  (check (find |(string/find "current inside" $) (map mouse/plain-frame-row (frame/compose-frame model))) "and painted so")
  (check (nil? ((row "q") :badge)) "a session open over its matching fork, not holding the open one, has none")
  (set commands/api-call was))

(deftest "sessions: → on the last row in view under a day's heading still brings its fork into view"
  (def was commands/api-call)
  (defn day [n i] (iso (- NOW-MS (* n 86400000) (* i 60000))))
  (def many @[@{"id" "s-0" "title" "plain 0" "parent_id" :null "depth" 0 "updated_at" (day 0 0) "working_directory" "/w" "message_count" 2}
              ;(seq [i :range [1 10]]
                 @{"id" (string "s-" i) "title" (string "plain " i) "parent_id" :null "depth" 0 "message_count" 2
                   "updated_at" (day 1 i) "working_directory" "/w"})
              @{"id" "s-p" "title" "Printf demo" "parent_id" :null "depth" 0 "updated_at" (day 6 0) "working_directory" "/w" "message_count" 2}
              @{"id" "s-pf" "title" "Run sleep 6 then say done" "parent_id" "s-p" "depth" 1 "updated_at" (day 6 0) "working_directory" "/w" "message_count" 2}
              ;(seq [i :range [0 3]]
                 @{"id" (string "o-" i) "title" (string "old " i) "parent_id" :null "depth" 0 "message_count" 2
                   "updated_at" (day 8 i) "working_directory" "/w"})])
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) many))))
  (def model (m/make-model))
  (frame/update model (msg/window-size 80 24))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (frame/update model (msg/key :tab))
  (each c "printf" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :escape))
  (check (= "s-p" ((dialog/picker-highlighted-row d) :value)) "the search left on the session")
  (check (not (string/find "Run sleep" (screen))) (string "its fork below the view: " (screen)))
  (frame/update model (msg/key :right))
  (check (string/find "Run sleep 6 then say done" (screen)) (string "its fork comes into view: " (screen)))
  (check (string/find "Printf demo" (screen)) "and the session stays in view")
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: where one folder reads …/one/…/last, the others read so too, not their shared end in full"
  (def es [@{"id" "s-p" "title" "Say the word blue" "parent_id" :null "depth" 0 "updated_at" today
             "working_directory" "/tmp/claude-0/s/27/scratchpad/agents/r46c/home/work"}
           @{"id" "s-q" "title" "Run ls then say done" "parent_id" :null "depth" 0 "updated_at" today
             "working_directory" "/tmp/claude-0/s/27/scratchpad/tui/home/work"}])
  (var seen false)
  (loop [w :range [14 70]]
    (def rows (commands/session-tree-rows es @{} nil NOW-MS w))
    (defn folder [id] (string/trim (string/slice ((find |(= id ($ :value)) rows) :detail) 8)))
    (def p (folder "s-p"))
    (def q (folder "s-q"))
    (when (string/find "/…/" p)
      (set seen true)
      (check (= "…/tui/…/work" q) (string/format "%d: one form on every row: %q %q" w p q))))
  (check seen "the …/one/…/last form is met at some width"))

(deftest "sessions: while a search is typed each tab counts what it finds, so This folder finding none points at All"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) entries)))))
  (def model (m/make-model :session-id "s-b"))
  (put model :session-cwd "/v")
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (defn counts [] (map |($ :count) (d :tabs)))
  (check (= 0 (d :tab)) "on This folder")
  (check (deep= @[1 5] (counts)) (string/format "the totals: %j" (counts)))
  (each c "try" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (empty? (dialog/picker-visible-rows d)) "this folder has no match")
  (check (deep= @[0 2] (counts)) (string/format "the matches: %j" (counts)))
  (for _ 0 3 (frame/update model (msg/key :backspace)))
  (check (deep= @[1 5] (counts)) (string/format "the totals again: %j" (counts)))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: Ctrl+S after a move from another folder opens on All, on the session left"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) entries)))))
  (def model (m/make-model :session-id "s-a"))
  (put model :session-cwd "/w")
  (frame/update model (msg/window-size 100 30))
  (frame/switch-session model "s-b")
  (put model :session-cwd "/v")
  (check (= "s-a" (model :previous-session)) "the session left is remembered")
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= 1 (d :tab)) "All: the session left began in another folder")
  (check (= "s-a" (get (dialog/picker-highlighted-row d) :value))
         (string "Enter goes back: " (get (dialog/picker-highlighted-row d) :value)))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: Enter on a fork with no prompt of its own names it as its row does"
  # A fork rewound to the start: no title, no prompt on its head's chain.
  (def listed (map |(table/clone $) [@{"id" "s-p" "title" "say hi" "parent_id" :null "depth" 0
                                       "updated_at" today "working_directory" "/w"}
                                     @{"id" "s-pf" "title" :null "prompt" :null "parent_id" "s-p" "depth" 1
                                       "updated_at" today "working_directory" "/w" "turn_count" 0}]))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model listed))))
  (def model (m/make-model :session-id "s-p"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (frame/update model (msg/key :right))
  (dialog/picker-reseat-selection d "s-pf")
  (frame/update model (msg/key :enter))
  (def said (get-in model [:composer-status :text] ""))
  (check (= "Opened “Fork of say hi”" said) (string "the status names the fork: " said))
  (check (= "Fork of say hi" (paint/session-display-title model nil))
         (string "the header names the fork: " (paint/session-display-title model nil)))
  (set commands/api-call was))

(deftest "sessions: Enter on a fork listed by its draft names it as the fork, not by the draft"
  # Rewound to the start, the fork holds the prompt put back as a draft.
  (def listed (map |(table/clone $) [@{"id" "s-p" "title" "say hi" "parent_id" :null "depth" 0
                                       "updated_at" today "working_directory" "/w"}
                                     @{"id" "s-pf" "title" :null "prompt" :null "parent_id" "s-p" "depth" 1
                                       "updated_at" today "working_directory" "/w" "turn_count" 0}]))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model listed))))
  (def model (m/make-model :session-id "s-p"))
  (frame/update model (msg/window-size 100 30))
  (put (model :prompt-stashes) "s-pf" @{:text "say hi" :row 0 :col 6 :pastes @[] :images @[]})
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (frame/update model (msg/key :right))
  (def r (find |(= "s-pf" ($ :value)) (d :rows)))
  (check (and r (string/find "Draft: say hi" (r :label))) (string "the row reads its draft: " (and r (r :label))))
  (dialog/picker-reseat-selection d "s-pf")
  (frame/update model (msg/key :enter))
  (check (= "say hi" (editor/value (model :editor))) "the draft comes back")
  (check (= "Fork of say hi" (paint/session-display-title model nil))
         (string "the header names the fork: " (paint/session-display-title model nil)))
  (set commands/api-call was))

(deftest "sessions: a fork named after a long-named session starts F2 from that whole name"
  (def long "Greeting experiments with a rather long session name that runs")
  (def es [@{"id" "p" "title" long "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "f" "title" :null "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 0}])
  (def fork (find |(= "f" ($ :value)) (commands/session-tree-rows es @{"p" true} nil NOW-MS)))
  (check (= (string "Fork of " long) (fork :shown)) (string "not cut at 64 characters: " (fork :shown))))

(deftest "sessions: a folded current session with a long name keeps its turns and forks count at every width"
  (def was commands/api-call)
  (def at (iso (- (* 1000 (os/time)) 60000)))
  (def es [@{"id" "p" "title" "Greeting experiments with a rather long session name that runs" "parent_id" :null "depth" 0
             "turn_count" 4 "updated_at" at "working_directory" "/w"}
           @{"id" "f" "title" "Forked try" "parent_id" "p" "depth" 1 "turn_count" 1 "updated_at" at "working_directory" "/w"}
           @{"id" "o" "title" "short one" "parent_id" :null "depth" 0 "turn_count" 2 "updated_at" at "working_directory" "/w"}])
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model (map |(table/clone $) es)))))
  (for w 90 121
    (def model (m/make-model :session-id "p"))
    (frame/update model (msg/window-size w 30))
    (commands/open-sessions-dialog model)
    (def row (or (find |(string/find "Greeting" $) (map lay/plain-frame-row (frame/compose-frame model))) ""))
    (check (and (string/find "4 turns" row) (string/find "1 fork" row)) (string w ": the details whole: " row))
    (frame/update model (msg/key :escape)))
  (set commands/api-call was))

(deftest "snapshots: the rename field says what a name holds and offers ctrl+u; Enter on the unchanged name says so in place"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (def calls @[])
  (set commands/snapshot-names (fn [] @["snap-b" "snap-a"]))
  (set commands/admin-call
       (fn [model op args then]
         (array/push calls [op ;args])
         (case op
           "images" (then model "snap-a  2026  1 MB  <- running now\nsnap-b  2026  1 MB\n" false)
           (then model "" false))))
  (defer (do (set commands/admin-call was-call) (set commands/snapshot-names was-names))
    (def model (m/make-model :session-id "s-b-same"))
    (frame/update model (msg/window-size 80 24))
    (commands/open-snapshots-dialog model)
    (dialog/picker-reseat-selection (dialog/current model) "snap-b")
    (frame/update model (msg/key :f2))
    (def f (dialog/current model))
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "Letters, digits, . _ and -, at most 64 characters" screen) (string "the field says what a name holds:\n" screen))
    (check (peg/find '(* "ctrl+u" :s+ "clear") screen) (string "and offers ctrl+u:\n" screen))
    (frame/update model (msg/key :enter))
    (check (= f (dialog/current model)) "the field stays: nothing to rename")
    (check (= "That is its name already: type a new one" (f :input-context)) (f :input-context))
    (check (not (find |(= "image-rename" (first $)) calls)) "nothing sent")
    (frame/update model (msg/key :escape))
    (frame/update model (msg/key :escape))))

(deftest "sessions: a slip of a listed session's name says which it likely meant"
  (def was commands/api-call)
  (def es @[@{"id" "s-SAYHI000" "title" "say hi"} @{"id" "s-OTHER000" "title" "Flows main"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         @{:error "not found"}))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "say hii")
  (def said (get-in model [:composer-status :text] ""))
  (check (= "No session named “say hii”: did you mean “say hi”? /sessions alone lists them" said) said)
  (check (= "s-b" (model :session-id)) "nothing moves")
  (set commands/api-call was))

(deftest "sessions: switching into a session that holds a draft says which opened and that the draft is back"
  (def listed (map |(table/clone $) [@{"id" "s-p" "title" "say hi" "parent_id" :null "depth" 0
                                       "updated_at" today "working_directory" "/w"}
                                     @{"id" "s-f" "title" "Forked try" "parent_id" "s-p" "depth" 1
                                       "updated_at" today "working_directory" "/w" "turn_count" 1}]))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model listed))))
  (def model (m/make-model :session-id "s-p"))
  (frame/update model (msg/window-size 100 30))
  (put (model :prompt-stashes) "s-f" @{:text "fork draft" :row 0 :col 10 :pastes @[] :images @[]})
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (frame/update model (msg/key :right))
  (dialog/picker-reseat-selection d "s-f")
  (frame/update model (msg/key :enter))
  (check (= "fork draft" (editor/value (model :editor))) "the draft comes back")
  (def said (get-in model [:composer-status :text] ""))
  (check (= "Opened “Forked try” · draft restored" said) (string "both said on one row: " said))
  (def lines (get (composer/composer-status-lines model 100) 0))
  (check (and lines (string/find "Opened “Forked try”" (string/join lines " ")))
         (string/format "shown under the draft: %j" lines))
  (set commands/api-call was))

(deftest "rename: Enter on an unnamed fork's unchanged `Fork of …' saves nothing, from /rename and from F2"
  (def long "Greeting experiments with a rather long session name that runs")
  (def posted @[])
  (def es [@{"id" "p" "title" long "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           # The gateway's null members decode to nothing.
           @{"id" "f" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "turn_count" 0}])
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model (map |(table/clone $) es))
                             (do (array/push posted body) (then model @{"title" (body "title")})))))
  (def model (m/make-model :session-id "f"))
  (frame/update model (msg/window-size 100 30))
  (put model :session-label (string "Fork of " long))
  (commands/put-handlers)
  ((commands/handlers "rename") model "")
  (check (= (string "Fork of " long) ((dialog/current model) :input)) (string "prefilled whole: " ((dialog/current model) :input)))
  (def note (string/join (map lay/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "left empty, it is named after its parent" note) note)
  (frame/update model (msg/key :enter))
  (check (empty? posted) (string/format "nothing saved: %j" posted))
  (def said (get-in model [:composer-status :text] ""))
  (check (string/has-prefix? "Name unchanged" said) (string "said so: " said))
  (check (nil? (model :session-title)) "the name stays derived")
  # F2 on its row in Ctrl+S: the same.
  (def other (m/make-model :session-id "p"))
  (frame/update other (msg/window-size 100 30))
  (commands/open-sessions-dialog other)
  (def d (dialog/current other))
  (frame/update other (msg/key :right))
  (dialog/picker-reseat-selection d "f")
  (frame/update other (msg/key :f2))
  (check (= (string "Fork of " long) ((dialog/current other) :input)) ((dialog/current other) :input))
  (frame/update other (msg/key :enter))
  (check (empty? posted) (string/format "nothing saved from F2: %j" posted))
  (check (= d (dialog/current other)) "back on the list")
  (frame/update other (msg/key :escape))
  (set commands/api-call was))

(deftest "sessions: /resume NAME finds an unnamed fork by the `Fork of …' name its row shows"
  (def was commands/api-call)
  (def long "Greeting experiments with a rather long session name that runs")
  (def es [@{"id" "s-PARENT00" "title" long}
           @{"id" "s-62KNHC97" "parent_id" "s-PARENT00" "depth" 1}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         (if-let [e (find |(= path (string "/api/gateway/sessions/" ($ "id"))) es)]
                                           (merge e {"title" (or (e "title") (string "Fork of " long))})
                                           @{:error "not found"})))))
  (def model (m/make-model :session-id "s-PARENT00"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "Fork of Greeting")
  (check (= "s-62KNHC97" (model :session-id)) (string "found by its listed name: " (get-in model [:composer-status :text] "")))
  (set commands/api-call was))

(deftest "sessions: Enter on a fork row listed by its draft says the fork opened and its draft came back"
  # Rewound to the start, the fork holds the prompt put back as a draft.
  (def listed (map |(table/clone $) [@{"id" "s-p" "title" "say hi" "parent_id" :null "depth" 0
                                       "updated_at" today "working_directory" "/w"}
                                     @{"id" "s-pf" "parent_id" "s-p" "depth" 1
                                       "updated_at" today "working_directory" "/w" "turn_count" 0}]))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model listed))))
  (def model (m/make-model :session-id "s-p"))
  (frame/update model (msg/window-size 100 30))
  (put (model :prompt-stashes) "s-pf" @{:text "say hi" :row 0 :col 6 :pastes @[] :images @[]})
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (frame/update model (msg/key :right))
  (dialog/picker-reseat-selection d "s-pf")
  (frame/update model (msg/key :enter))
  (def said (get-in model [:composer-status :text] ""))
  (check (= "Opened “Fork of say hi” · draft restored" said) (string "the fork and its draft named: " said))
  (check (composer/composer-status-lines model 100) "shown under the draft")
  (set commands/api-call was))

(deftest "sessions: /resume NAME counts only the sessions the list shows: a dropped unsent fork is no second match"
  (def was commands/api-call)
  (def long "Greeting experiments with a rather long session name that runs")
  (def es [@{"id" "s-PARENT00" "title" long "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "s-KEPTFORK" "parent_id" "s-PARENT00" "depth" 1 "message_count" 3 "updated_at" today "working_directory" "/w"}
           # Left unsent: nothing was said in it, so the list never shows it.
           @{"id" "s-DROPPED0" "parent_id" "s-PARENT00" "depth" 1 "message_count" 0 "updated_at" today "working_directory" "/w"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         (if-let [e (find |(= path (string "/api/gateway/sessions/" ($ "id"))) es)]
                                           (merge e {"title" (or (e "title") (string "Fork of " long))})
                                           @{:error "not found"})))))
  (def model (m/make-model :session-id "s-PARENT00"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "Fork of")
  (check (nil? (dialog/current model)) "no list opened for one listed match")
  (check (= "s-KEPTFORK" (model :session-id)) (string "the one listed fork opened: " (get-in model [:composer-status :text] "")))
  (set commands/api-call was))

(deftest "sessions: /sessions with a letter found only inside a name opens the list searched for it, not the session"
  (def was commands/api-call)
  (def es [@{"id" "s-EXPLAIN1" "title" "Write a markdown explainer of Python generators" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "s-OTHER222" "title" "say hi" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         (or (when-let [e (find |(= path (string "/api/gateway/sessions/" ($ "id"))) es)] (table/clone e))
                                             @{:error "not found"})))))
  (each typed ["x" "plain" "a"]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size 100 30))
    ((commands/handlers "sessions") model typed)
    (check (= "s-b" (model :session-id)) (string typed ": no switch"))
    (def d (dialog/current model))
    (check (and d (= "Sessions" (d :title)) (= typed (d :search))) (string typed ": the list opens searched for it")))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "markdown explainer")
  (check (= "s-EXPLAIN1" (model :session-id)) "whole words of the name still open it")
  (set commands/api-call was))

(deftest "rename: a named fork with no prompt of its own on its path says an empty field names it after its parent, from /rename and from F2"
  (def posted @[])
  (def es [@{"id" "p" "title" "Say the word blue" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "f" "title" "Blue branch" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "turn_count" 3}
           @{"id" "g" "title" "Green twig" "prompt" "say green" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "turn_count" 2}])
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model (map |(table/clone $) es))
                             (do (array/push posted body) (then model @{"title" (if (empty? (body "title")) "Fork of Say the word blue" (body "title"))})))))
  (defn screen [model] (string/join (map lay/plain-frame-row (frame/compose-frame model)) "\n"))
  # /rename in the fork, its head back at the fork point: its own turns wait on a branch.
  (def model (m/make-model :session-id "f"))
  (frame/update model (msg/window-size 100 30))
  (put model :session-title "Blue branch")
  (ig/ingest-fork-point (model :state) :title "Say the word blue" :turns 1 :parent "p")
  (commands/put-handlers)
  ((commands/handlers "rename") model "")
  (check (= "Blue branch" ((dialog/current model) :input)) ((dialog/current model) :input))
  (def note (screen model))
  (check (string/find "left empty, it is named after its parent" note) note)
  # Its parent's name typed whole clears the name, rather than freezing it.
  (dialog/set-dialog model nil)
  ((commands/handlers "rename") model "")
  (def d0 (dialog/current model))
  ((d0 :on-input) model "Fork of Say the word blue")
  (check (deep= @[{"title" ""}] (map freeze posted)) (string/format "cleared: %j" posted))
  (array/clear posted)
  # F2 on its row in Ctrl+S: the same hint.
  (def other (m/make-model :session-id "p"))
  (frame/update other (msg/window-size 100 30))
  (commands/open-sessions-dialog other)
  (def d (dialog/current other))
  (frame/update other (msg/key :right))
  (dialog/picker-reseat-selection d "f")
  (frame/update other (msg/key :f2))
  (check (= "Blue branch" ((dialog/current other) :input)) ((dialog/current other) :input))
  (def f2-note (screen other))
  (check (string/find "left empty, it is named after its parent" f2-note) f2-note)
  (frame/update other (msg/key :escape))
  # A named fork with a prompt of its own: that prompt names it.
  (dialog/picker-reseat-selection d "g")
  (frame/update other (msg/key :f2))
  (def g-note (screen other))
  (check (string/find "left empty, the first prompt's line names it" g-note) g-note)
  (frame/update other (msg/key :escape))
  (set commands/api-call was))

(deftest "snapshots: Delete with a search typed and the caret at its end asks to delete the row, as the footer's del says"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (set commands/snapshot-names (fn [] @["snap-b" "snap-a"]))
  (set commands/admin-call (fn [model op args then] (when (= op "images") (then model "snap-a  2026  1 MB\nsnap-b  2026  1 MB\n" false))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-snapshots-dialog model)
  (def d (dialog/current model))
  (each c "snap-b" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (= "snap-b" ((dialog/picker-highlighted-row d) :value)) "the one row the search leaves is chosen")
  # The caret inside the query: Delete edits it.
  (frame/update model (msg/key :left))
  (frame/update model (msg/key :delete))
  (check (= d (dialog/current model)) "Delete inside the query edits it")
  (check (= "snap-" (d :search)) (d :search))
  (frame/update model (msg/key "b" :text "b"))
  (frame/update model (msg/key :delete))
  (def q (dialog/current model))
  (check (and q (= "Delete snap-b?" (q :title))) (string/format "Delete at the end asks: %j" (and q (q :title))))
  (dialog/set-dialog model nil)
  (put model :return-to nil)
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "sessions: the session opened is named afresh after a resize, cut at a word"
  (def long "Parent session about colours and waiting, with a deliberately long name")
  (def listed (map |(table/clone $) [;entries @{"id" "s-m" "title" long "parent_id" :null "depth" 0
                                                 "updated_at" today "working_directory" "/w"}]))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (when (= method "GET") (then model listed))))
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (dialog/picker-reseat-selection (dialog/current model) "s-m")
  (frame/update model (msg/key :enter))
  (frame/update model (msg/window-size 30 10))
  (def row (string/trim (string/join (or (first (composer/composer-status-lines model 30)) @[]) "\n")))
  (check (and (string/has-prefix? "Opened “" row) (string/has-suffix? "…”" row)) (string "cut at a word with its closing quote: " row))
  (check (not (string/find "read" row)) (string "nothing left to click for: " row))
  (set commands/api-call was))

(deftest "sessions at 30 columns: a folded row gives up its current inside badge before its title is a bare …"
  (def was commands/api-call)
  (def es @[@{"id" "p" "title" "Sleepy parent" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "message_count" 2}
            @{"id" "p1" "title" "Say hi to fork" "parent_id" "p" "depth" 1 "updated_at" today "working_directory" "/w" "message_count" 3}])
  # Enough sessions that the list scrolls: its bar takes a column of the row.
  (each i (range 15)
    (array/push es @{"id" (string "z" i) "title" (string "Filler session number " i) "parent_id" :null "depth" 0
                     "updated_at" yesterday "working_directory" (string "/f/" i) "message_count" 4}))
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "p1"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (defn screen [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn parent-row [] (find |(peg/find ~(* "▸" (+ " S" "…")) $) (screen)))
  # Fold the parent: its row is the only mark of where the open fork is.
  (while (not= "p" (get (dialog/picker-highlighted-row d) :value)) (frame/update model (msg/key :up)))
  (frame/update model (msg/key :left))
  (each [w h] [[40 14] [30 10]]
    (frame/update model (msg/window-size w h))
    (def r (parent-row))
    (check r (string/format "%dx%d: the folded row is painted:\n%s" w h (string/join (screen) "\n")))
    (when r
      (check (not (peg/find ~(* "▸" (any " ") "…") r)) (string/format "%dx%d: the title is no bare …: %q" w h r))
      (check (string/find "▸ S" r) (string/format "%dx%d: the title shows: %q" w h r))))
  (set commands/api-call was)
  (frame/update model (msg/key :escape)))

(deftest "sessions: /resume with one or two letters a name begins opens the list searched for them; three open the session"
  (def was commands/api-call)
  (def es [@{"id" "s-ASKCOLR1" "title" "Ask color preference: red or blue" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}
           @{"id" "s-OTHER333" "title" "say hi" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         (or (when-let [e (find |(= path (string "/api/gateway/sessions/" ($ "id"))) es)] (table/clone e))
                                             @{:error "not found"})))))
  (each typed ["a" "as"]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size 100 24))
    ((commands/handlers "sessions") model typed)
    (check (= "s-b" (model :session-id)) (string typed ": no switch on a slip"))
    (def d (dialog/current model))
    (check (and d (= "Sessions" (d :title)) (= typed (d :search))) (string typed ": the list opens searched for it")))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 24))
  ((commands/handlers "sessions") model "ask")
  (check (= "s-ASKCOLR1" (model :session-id)) "three letters a name begins open it")
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 24))
  ((commands/handlers "sessions") model "say hi")
  (check (= "s-OTHER333" (model :session-id)) "a name typed whole opens it")
  (set commands/api-call was))

(deftest "sessions: a fork of a fork with no prompt of its own goes by the whole Fork of Fork of name, listed, searched and resumed"
  # Both forks' own prompts were undone: neither has a title or a prompt.
  (defn listed [] (map |(table/clone $) [@{"id" "s-p" "title" "Long run" "parent_id" :null "depth" 0
                                           "updated_at" today "working_directory" "/w" "turn_count" 3}
                                         @{"id" "s-f1" "title" :null "prompt" :null "parent_id" "s-p" "depth" 1
                                           "updated_at" today "working_directory" "/w" "turn_count" 3}
                                         @{"id" "s-f2" "title" :null "prompt" :null "parent_id" "s-f1" "depth" 2
                                           "updated_at" today "working_directory" "/w" "turn_count" 3}]))
  (def row (find |(= "s-f2" ($ :value)) (commands/session-tree-rows (listed) @{"s-p" true "s-f1" true} nil NOW-MS)))
  (check (= "Fork of Fork of Long run" (row :name) (row :shown)) (string/format "the row and F2's name: %j %j" (row :name) (row :shown)))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (cond (string/find "?limit=" path) (then model (listed))
                                 (= path "/api/gateway/sessions/s-f1") (then model @{"title" "Fork of Long run"})
                                 (= path "/api/gateway/sessions/s-f2") (then model @{"title" "Fork of Fork of Long run"})
                                 (then model @{:error "session does not exist"}))))
  (commands/put-handlers)
  (def model (m/make-model :session-id "s-p"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (each c "fork of fork" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (find |(= "s-f2" ($ :value)) (dialog/picker-visible-rows d)) "its name finds it")
  (dialog/set-dialog model nil)
  ((commands/handlers "sessions") model "Fork of Fork of Long run")
  (check (= "s-f2" (m/session-id model)) (string "/resume with its name opens it, not its parent: " (m/session-id model)))
  (set commands/api-call was))

(deftest "sessions: a slip of a session's name says the name in the case the list shows it"
  (def was commands/api-call)
  (def es @[@{"id" "s-FINCASE0" "title" "Fin"} @{"id" "s-OTHER000" "title" "Flows main"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es)
                                         @{:error "not found"}))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  ((commands/handlers "sessions") model "Finn")
  (def said (get-in model [:composer-status :text] ""))
  (check (= "No session named “Finn”: did you mean “Fin”? /sessions alone lists them" said) said)
  (set commands/api-call was))

(deftest "sessions: a session with a turn running says so in the age's place, and a folded one for a fork it hides"
  (defn detail [rows id] ((find |(= id ($ :value)) rows) :detail))
  (def running @{"s-a1x" true})
  (def folded (commands/session-tree-rows entries @{} "s-b" NOW-MS 60 running))
  (check (string/has-prefix? "running   " (detail folded "s-a")) (detail folded "s-a"))
  (check (not (string/find "running" (detail folded "s-b"))) (detail folded "s-b"))
  # Opened, the row that runs says it, and the ones above it are aged again.
  (def opened (commands/session-tree-rows entries @{"s-a" true "s-a1" true} "s-b" NOW-MS 60 running))
  (check (string/has-prefix? "running   " (detail opened "s-a1x")) (detail opened "s-a1x"))
  (each id ["s-a" "s-a1" "s-a2"]
    (check (not (string/find "running" (detail opened id))) (string id ": " (detail opened id))))
  # The columns after it stand where an idle row's do, and it is kept narrow.
  (check (= (string/find "/w" (detail opened "s-a1x")) (string/find "/w" (detail opened "s-a2")))
         (string/format "%q over %q" (detail opened "s-a1x") (detail opened "s-a2")))
  (check (= "running" (detail (commands/session-tree-rows entries @{} "s-b" NOW-MS 8 running) "s-a"))))

(deftest "sessions: the open list says when a turn starts or ends in another session, the highlight kept"
  (def was commands/api-call)
  (var turns 4)
  (set commands/api-call
       (fn [model method path body then & _]
         (when (= method "GET")
           (then model @[@{"id" "s-other" "title" "Run sleep" "parent_id" :null "depth" 0 "updated_at" (iso (* 1000 (os/time)))
                           "working_directory" (os/cwd) "message_count" 2 "turn_count" turns}
                         @{"id" "s-third" "title" "say one" "parent_id" :null "depth" 0 "updated_at" (iso (* 1000 (- (os/time) 60)))
                           "working_directory" (os/cwd) "message_count" 2 "turn_count" 3}]))))
  (def model (m/make-model :session-id "s-here"))
  (frame/update model (msg/window-size 120 36))
  (defn activity [& ids]
    (frame/fold-frame model @{"payload" @{"type" "organism.activity" "sessions" (map |@{"id" $ "started_at" "x"} ids)}}))
  (defn line [] (find |(string/find "Run sleep" $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (activity "s-other")
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (string/find "running" (line)) (string "running as it opens: " (line)))
  (check (string/find "4 turns" (line)) (line))
  (dialog/picker-reseat-selection d "s-third")
  # Its turn ends: the age and the turns it has now come back.
  (set turns 5)
  (activity)
  (frame/update model (msg/tick))
  (check (= d (dialog/current model)) "the same list")
  (check (and (not (string/find "running" (line))) (string/find "just now" (line)) (string/find "5 turns" (line))) (line))
  (check (= "s-third" (dialog/picker-highlighted-value d)) "the highlight stays on its session")
  (activity "s-other")
  (frame/update model (msg/tick))
  (check (string/find "running" (line)) (string "and running again: " (line)))
  (frame/update model (msg/key :escape))
  (set commands/api-call was))

(deftest "snapshots: one this build cannot boot says so on its row, offers no switch, and Enter keeps the list on it with the reason"
  (def was-call commands/admin-call)
  (each n ["2026-12-14-0251" "cut-short"]
    (freeze/write-image (images/image-path n) "bytes")
    (spit (images/manifest-path n)
          (json/encode {"format" freeze/format-version "name" n "bytes" 22528 "saved" 1700000000 "saved_at" "2023-11-14"
                        "build" "0.9.1-janet.26.g6be486727" "stamp" "0000000000000000"})))
  (spit (images/image-path "cut-short") "x")
  (set commands/admin-call
       (fn [model op args then]
         (case op
           "images" (then model (images/saved-images-text) false)
           "image-switch" (if-let [why (images/saved-image-refusal (first args))] (then model why true)
                            (then model "running" false)))))
  (each [w h] [[80 24] [40 16] [30 10]]
    (def model (m/make-model :session-id "s-b"))
    (frame/update model (msg/window-size w h))
    (commands/open-snapshots-dialog model)
    (def d (dialog/current model))
    (each [name word why] [["2026-12-14-0251" "other build" "Only 0.9.1-janet.26.g6be486727 boots snapshot 2026-12-14-0251"] ["cut-short" "incomplete" "is incomplete"]]
      (dialog/picker-reseat-selection d name)
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      # At 30 columns the name, a date, has the row to itself.
      (check (find |(and (string/find name $) (or (= w 30) (string/find word $))) rows)
             (string w ": its row says " word "\n" (string/join rows "\n")))
      (check (deep= @["f2" "del" "esc"] (map first ((d :footer-hints) d))) (string/format "no enter: %j" ((d :footer-hints) d)))
      (frame/update model (msg/key :enter))
      (check (= d (dialog/current model)) (string w ": the list stays"))
      (check (= name (dialog/picker-highlighted-value d)) "on the same row")
      (check (string/find why (get-in model [:composer-status :text] "")) (string/format "%j" (model :composer-status)))
      (def said (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
      (check (string/find (if (= name "cut-short") "Snapshot cut-short is" "Only 0.9.1-janet") said)
             (string w ": the reason shows in the panel\n" said))
      (unless (= w 30)
        (check (string/find why (string/join (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)) " "))
               (string w ": and reads to its end\n" said)))
      (frame/update model (msg/key :down)))
    (frame/update model (msg/key :escape))
    (check (nil? (composer/active-status model)) "the reason goes with the list"))
  (set commands/admin-call was-call)
  # Another build of the version this home runs is told apart by those words.
  (spit (images/manifest-path "2026-12-14-0251")
        (json/encode {"format" freeze/format-version "name" "2026-12-14-0251" "build" organism/version "stamp" "0000000000000000"}))
  (check (= (string "only another build of " organism/version " boots snapshot 2026-12-14-0251") (images/saved-image-refusal "2026-12-14-0251"))
         (string/format "%j" (images/saved-image-refusal "2026-12-14-0251")))
  (each n ["2026-12-14-0251" "cut-short"] (images/delete-saved-image n)))

(deftest "snapshots: while a switch waits its row says so, and Enter on the one running asks to stay"
  (def was-call commands/admin-call)
  (def was-names commands/snapshot-names)
  (def calls @[])
  (set commands/snapshot-names (fn [] @["snap-b" "snap-a"]))
  (set commands/admin-call
       (fn [model op args then]
         (array/push calls [op ;args])
         (case op
           "images" (then model "snap-a  2026  1 MB  <- switching to it once no turn is running\nsnap-b  2026  1 MB\n" false)
           "image-switch" (then model "staying on fresh from files: the switch to snapshot snap-a is called off" false))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-snapshots-dialog model)
  (def d (dialog/current model))
  (check (= "fresh" ((dialog/picker-highlighted-row d) :value)) "on the one running")
  (check (deep= ["enter" "stay"] (first ((d :footer-hints) d))) (string/format "%j" ((d :footer-hints) d)))
  (check (= "waiting" (get-in (find |(= "snap-a" ($ :value)) (d :rows)) [:badge 0])) "the row it goes to is marked")
  (frame/update model (msg/key :enter))
  (check (find |(deep= ["image-switch" "fresh"] $) calls) (string/format "%j" calls))
  (check (= "Staying on fresh from files: the switch to snapshot snap-a is called off" (get-in model [:composer-status :text])) (string/format "%j" (model :composer-status)))
  (set commands/admin-call was-call)
  (set commands/snapshot-names was-names))

(deftest "sessions: a session rewound to its start says so, where an empty one counts no turns"
  (def es [@{"id" "a" "title" "one" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w"
             "turn_count" 0 "rewound_to_start" true}
           @{"id" "b" "title" "two" "parent_id" :null "depth" 0 "updated_at" "2026-12-14T08:00:00Z" "working_directory" "/w"
             "turn_count" 0 "rewound_to_start" false}])
  (def rows (filter |($ :value) (commands/session-tree-rows es @{} nil NOW-MS 40)))
  (check (string/find "at its start" ((first rows) :detail)) ((first rows) :detail))
  (check (not (string/find "0 turns" ((first rows) :detail))) "no count of none for turns it still holds")
  (check (string/find "0 turns" ((last rows) :detail)) ((last rows) :detail)))

(deftest "sessions: on All a row counts its turns beside its folder, and short of room still says at its start"
  (def es [@{"id" "a" "title" "Colour fork" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/tmp/x/r75c/home/work"
             "turn_count" 3}
           @{"id" "b" "title" "Colour fork" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/tmp/x/r75c/home/work"
             "turn_count" 0 "rewound_to_start" true}
           @{"id" "c" "title" "Colour fork" "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "turn_count" 12}])
  (defn details [w]
    (def rows (commands/session-tree-rows es @{} nil NOW-MS w))
    (map (fn [id] ((find |(= id ($ :value)) rows) :detail)) ["a" "b" "c"]))
  (def [a b c] (details 60))
  (check (and (string/find "home/work" a) (string/find "3 turns" a)) a)
  (check (and (string/find "home/work" b) (string/find "at its start" b)) b)
  (check (and (string/find "/w" c) (string/find "12 turns" c)) c)
  (check (= (string/find "3 turns" a) (string/find "at its start" b) (string/find "12 turns" c)) "in one column")
  (def [a b] (details 34))
  (check (and (string/find "work" a) (not (string/find "turns" a))) (string "the turns go before the folder: " a))
  (check (string/find "at its start" b) (string "at its start stays: " b))
  (for w 10 80
    (each d (details w) (check (<= (text/display-width d) w) (string/format "%d columns: %q" w d)))))

(deftest "sessions: a search over 300 sessions in as many folders keeps up with the typing, and finds and counts what it did"
  (def was commands/api-call)
  (def words ["fix" "login" "table" "parser" "build" "theme" "cache" "search" "tests" "docs"])
  (def es (seq [i :range [0 300]]
            @{"id" (string "s-" i) "title" (if (= 7 i) "Renamed" :null) "parent_id" (if (= 12 i) "s-11" :null) "depth" (if (= 12 i) 1 0)
              "prompt" (string (words (% i 10)) " " (words (% (div i 10) 10)) " " i) "prompts" @[(string "asked once of " i) "Fix LOGIN table"]
              "updated_at" today "working_directory" (string "/w/proj" i "/sub/x") "message_count" 2}))
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (def model (m/make-model :session-id "s-0"))
  (frame/update model (msg/window-size 100 30))
  (commands/open-sessions-dialog model)
  (def d (dialog/current model))
  (check (= 1 (d :tab)) "on All: the open session began in another folder")
  (defn typed [text] (each c text (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c)))))
  (defn found [] (map |($ :value) (dialog/picker-visible-rows d)))
  (defn counts [] (map |($ :count) (d :tabs)))
  # The best of three: another program's load is not this list's.
  (def took (min ;(seq [_ :range [0 3]]
                    (def began (os/clock :monotonic))
                    (typed "fix login table")
                    (frame/compose-frame model)
                    (def t (- (os/clock :monotonic) began))
                    (check (= 300 (length (found))) "every session was asked so once")
                    (frame/update model (msg/key :escape))
                    t)))
  (check (< took 0.5) (string "15 keys took " took " s"))
  (each [text rows all] [["renamed" ["s-7"] 1] ["once of 7" ["s-7" "s-70" "s-71" "s-72" "s-73" "s-74" "s-75" "s-76" "s-77" "s-78" "s-79"] 11]
                         ["PROJ299/" ["s-299"] 1] ["once of 12" ["s-11" "s-12" "s-120" "s-121" "s-122" "s-123" "s-124" "s-125" "s-126" "s-127" "s-128" "s-129"] 11]
                         ["zzz" [] 0]]
    (typed text)
    (check (deep= rows (tuple ;(found))) (string/format "%s: %q" text (found)))
    (check (= all (last (counts))) (string/format "%s counts %q" text (counts)))
    (frame/update model (msg/key :escape)))
  (set commands/api-call was))

(deftest "a session on its way says Opening over an empty place, never the landing, and Opened once it shows"
  (def at "2026-12-20T10:00:00Z")
  (defn replay [sid turns paras]
    (def frames
      (mapcat (fn [i]
                (seq [[k type payload] :pairs
                      [["turn.started" {}]
                       ["turn.input_committed" {"content" (string "prompt " i) "role" "user" "disposition" "started" "prompt_id" (string "p" i)}]
                       ["turn.assistant_message_completed"
                        {"message" (string/join (seq [p :range [0 paras]] (string "Paragraph " i "." p " says **a thing** with `code`, at a length that wraps where the window is a narrow one.")) "\n\n")}]
                       ["turn.completed" {"message-count" 2 "elapsed-ms" 1000}]]
                      :let [[type payload] type]]
                  {"session_id" sid "event" {"type" type "payload" payload
                                             "metadata" {"turn_id" (string "t" i) "occurred_at" at "log_position" (+ k (* 10 i) 1) "event_id" (string sid i k)}}}))
              (range turns)))
    @{:type :gateway-frame
      :frame @{"session_id" sid "payload" @{"type" "session_stream_resumed" "session_id" sid "accumulated_frames" frames
                                            "replay_chunk_index" 0 "replay_chunk_final" true}}})
  (defn shell [sid]
    (def model (m/make-model :session-id sid :client @{:session-id sid :closed true}))
    (frame/update model (msg/window-size 100 30))
    model)
  (defn shown [model] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn text [model] (string/join (shown model) "\n"))
  (defn tick [model] (frame/update model (msg/tick)))
  (defn settle [model] (tick model) (while (model :rewrap) (tick model)) (frame/compose-frame model) model)
  (defn plains [model] (get-in model [:band :plains]))
  (defn opened [sid turns paras] (def model (shell sid)) (frame/update model (replay sid turns paras)) (settle model))
  (commands/put-handlers)
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model @{"title" "Mid start"})))
  (def model (opened "s-from" 1 3))
  (defer (set commands/api-call was)
    ((commands/handlers "sessions") model "s-LONG0001"))
  # The gateway is slow: nothing says the session is empty.
  (each _ (range 3)
    (tick model)
    (def screen (text model))
    (check (string/find "Opening “Mid start”…" screen) screen)
    (check (not (string/find "Opened" screen)) screen)
    (check (not (or (string/find "/profile" screen) (string/find "Paragraph" screen))) (string "no landing, nor the session left: " screen)))
  (frame/update model (replay "s-LONG0001" 8 60))
  (var ticks 0)
  (while (not (frame/drawn? model))
    (tick model) (++ ticks)
    (unless (frame/drawn? model) (check (string/find "Opening “Mid start”…" (text model)) (text model))))
  (def screen (text model))
  (check (and (string/find "Opened “Mid start”" screen) (string/find "Paragraph 7.59" screen) (not (string/find "Opening" screen))) screen)
  # One nothing was said in is the landing, once its replay says so.
  (settle model)
  (frame/switch-session model "s-NEW00001")
  (check (not (string/find "/profile" (text model))) (text model))
  (frame/update model (replay "s-NEW00001" 0 0))
  (settle model)
  (check (string/find "/profile" (text model)) (text model)))

(deftest "sessions: words standing apart in a name find it in the list as /resume does, and an id finds its session"
  (def was commands/api-call)
  (def es (map (fn [[id title]] @{"id" id "title" title "parent_id" :null "depth" 0 "updated_at" today "working_directory" "/w" "prompts" ["what was asked of the quince"]})
               [["s-WORDS001" "tests fix login build 63"] ["s-WORDS002" "fix index build login 96"] ["s-WORDS003" "build login theme fix 264"] ["s-WORDS004" "fix the login"]]))
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) (map |(table/clone $) es) @{:error "not found"}))))
  (defer (set commands/api-call was)
    (defn shell []
      (def model (m/make-model :session-id "s-b"))
      (frame/update model (msg/window-size 100 30))
      model)
    (defn found [model] (sort (map |($ :value) (dialog/picker-visible-rows (dialog/current model)))))
    (def model (shell))
    ((commands/handlers "sessions") model "fix build login")
    (check (dialog/current model) "several go by the words: the list opens")
    (check (deep= @["s-WORDS001" "s-WORDS002" "s-WORDS003"] (found model)) (string/format "on them: %q" (found model)))
    (check (= 3 (last (map |($ :count) ((dialog/current model) :tabs)))) "and All counts them")
    (def model (shell))
    (commands/open-sessions-dialog model)
    (frame/update model (msg/key :tab))
    (each [text want] [["fix build login" 3] ["login 96 fix" 1] ["quince" 4] ["quince fix" 0] ["words003" 1] ["s-words003" 1] ["wor" 0]]
      (each c text (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
      (check (= want (length (found model))) (string/format "%s: %q" text (found model)))
      (check (= want (last (map |($ :count) ((dialog/current model) :tabs)))) (string text " is counted so"))
      (frame/update model (msg/key :escape)))))

(deftest "a session on its way has no count of the lines above over its empty place"
  (def model (m/make-model :session-id "s-from" :client @{:session-id "s-from" :closed true}))
  (each [w h] [[100 30] [60 16] [100 10] [30 8]]
    (frame/update model (msg/window-size w h))
    (frame/switch-session model (string "s-to" w))
    (for _ 0 2 (frame/update model (msg/tick)))
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (not (string/find "above" screen)) (string w "x" h ": " screen))))

(deftest "an event that cannot be folded, or drawn, is left out with one plain line: the turn goes on and ends, and the session opens again"
  (def raised @[])
  (defn shell []
    (def model (m/make-model :session-id "s-odd" :client @{:session-id "s-odd" :closed true}))
    (put model :program @{:errors (fn [where err fiber] (array/push raised err)) :running true})
    (frame/update model (msg/window-size 100 30))
    model)
  (defn drawn [model]
    (frame/update model (msg/tick))
    (while (model :rewrap) (frame/update model (msg/tick)))
    (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defn gateway [model payload]
    (frame/update model @{:type :gateway-frame :frame @{"session_id" "s-odd" "payload" (merge {"session_id" "s-odd"} payload)}}))
  (var pos 0)
  (defn event [turn type payload]
    {"session_id" "s-odd" "event" {"type" type "payload" payload
                                   "metadata" {"turn_id" turn "occurred_at" "2026-12-20T10:00:00Z" "log_position" (++ pos) "event_id" (string "e" pos)}}})
  (def events
    [(event "t1" "turn.started" {})
     (event "t1" "turn.input_committed" {"content" "look about" "role" "user" "disposition" "started" "prompt_id" "p1"})
     (event "t1" "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(slurp \\\"a.txt\\\")\"}"})
     (event "t1" "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "fine"})
     (event "t1" "test.odd" {}) (event "t1" "test.odd" {})
     (event "t1" "turn.assistant_message_completed" {"message" "The answer stands."})
     (event "t1" "turn.completed" {"message-count" 2 "elapsed-ms" 1000})])
  (defn whole [said model]
    (def screen (drawn model))
    (each words ["look about" "eval" "2 steps could not be shown" "The answer stands."]
      (check (string/find words screen) (string said ", no " words ": " screen)))
    (check (= 1 (length (string/find-all "could not be shown" screen))) (string said ", one line: " screen))
    (check (not (or (string/find "waiting on" screen) (string/find "Opening" screen) (model :turn-in-flight))) (string said ": " screen)))
  (put ig/event-folds "test.odd" (fn [& _] (error "odd event")))
  # No words can be made of a call: neither the running turn's, nor its line's as it is laid out.
  (def heads activity/activity-head-rows)
  (set activity/activity-head-rows (fn [] (error "no words for it")))
  (defer (do (put ig/event-folds "test.odd" nil) (set activity/activity-head-rows heads))
    (def live (shell))
    (gateway live {"type" "session_stream_resumed" "accumulated_frames" [] "replay_chunk_index" 0 "replay_chunk_final" true})
    (each e events
      (gateway live {"type" "session_stream_event" "frame" e})
      (when (= "turn.tool_result" (get-in e ["event" "type"]))
        (gateway live {"type" "item_delta" "turn_id" "t1" "delta" {"type" "tool_call" "index" 1 "name" "eval" "arguments" "{\"form\":\"(slurp 1)\"}"}})))
    (whole "live" live)
    (def told (length raised))
    (drawn live)
    (check (= told (length raised)) "and not again each time it is drawn")
    (each why ["odd event" "no words for it"] (check (index-of why raised) (string "the log has why: " why)))
    (def again (shell))
    (put (again :state) :opening true)
    (gateway again {"type" "session_stream_resumed" "accumulated_frames" events "replay_chunk_index" 0 "replay_chunk_final" true})
    (whole "replayed" again))
  (put lay/scope :detail :developer)
  (def odd (ig/make-row {:kind :reasoning :turn-id "t1" :text "hm" :thought-ms "x" :hydrated true}))
  (check (find |(string/find "One step could not be shown" $) ((lay/row-display-block odd :width 60) :plain-lines)) "a row that cannot be drawn at all is the line")
  (put lay/scope :detail :standard))

(deftest "sessions: a list that could not be read says so under any search, and Enter asks again"
  (def was commands/api-call)
  (var away true)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if away @{:error "not connected: try again once reconnected"} (map |(table/clone $) entries)))))
  (def model (m/make-model :session-id "s-b"))
  (frame/update model (msg/window-size 100 30))
  (defn typed [text] (each c text (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c)))))
  (defn drawn [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defer (set commands/api-call was)
    (commands/open-sessions-dialog model)
    (typed "try the")
    (def screen (drawn))
    (each words ["Could not read the sessions: not connected" "enter  try again"] (check (string/find words screen) screen))
    (check (not (string/find "Nothing matches" screen)) screen)
    (def answering commands/api-call)
    (set commands/api-call (fn [& _]))
    (frame/update model (msg/key :enter))
    (frame/update model (msg/key :enter))
    (check (and (model :dialog) (= "s-b" (model :session-id))) "Enter twice asks twice, and opens nothing")
    (set commands/api-call answering)
    (set away false)
    (frame/update model (msg/key :enter))
    (def found (drawn))
    (check (and (string/find "try the peg" found) (not (string/find "Could not read" found))) found)))

(deftest "sessions: a search the gateway was away for is asked again once it is back, without a key"
  (def was commands/api-call)
  (var away false)
  (def old @{"id" "s-old" "title" "an older parser" "parent_id" :null "depth" 0 "updated_at" yesterday "working_directory" "/w"})
  (set commands/api-call (fn [model method path body then & _]
                           (then model (cond away @{:error "not connected: try again once reconnected"}
                                         (string/find "search=" path) @{"sessions" [old] "total" 1}
                                         (string/find "sessions?" path) @{"sessions" (map |(table/clone $) entries) "total" 640}
                                         @{}))))
  (def model (m/make-model :session-id "s-b" :client @{:session-id "s-b" :closed true}))
  (frame/update model (msg/window-size 100 30))
  (defn drawn [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defer (set commands/api-call was)
    (commands/open-sessions-dialog model)
    (frame/update model @{:type :gateway-lost})
    (set away true)
    (each c "parser" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
    (check (string/find "The older sessions could not be searched: not connected" (drawn)) (drawn))
    (set away false)
    (frame/update model @{:type :gateway-reattached})
    (check (string/find "an older parser" (drawn)) (drawn))
    (check (not (string/find "could not be searched" (drawn))) (drawn))))

(deftest "sessions: Enter pressed before the list is read opens the one session its search finds once it is; any other says it is still read"
  (def was commands/api-call)
  (def held @[])
  (set commands/api-call (fn [model method path body then & _]
                           (if (string/find "sessions?" path) (array/push held |(then model $)) (then model @{}))))
  (defn shell []
    (def model (m/make-model :session-id "s-b" :client @{:session-id "s-b" :closed true}))
    (frame/update model (msg/window-size 100 30))
    (frame/update model (msg/key "s" :mod msg/mod-ctrl))
    model)
  (defn typed [model text] (each c text (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c)))))
  (defn drawn [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defn answer [value] (def then (last held)) (array/clear held) (then value))
  (defn listed [&opt total] @{"sessions" (map |(table/clone $) entries) "total" total})
  (def chord (frame/chord-handlers :sessions-dialog))
  (put frame/chord-handlers :sessions-dialog commands/open-sessions-dialog)
  (defer (do (set commands/api-call was) (put frame/chord-handlers :sessions-dialog chord))
    (def model (shell))
    (frame/update model (msg/key :tab))
    (typed model "try the peg")
    (frame/update model (msg/key :enter))
    (check (string/find "Still reading the sessions" (drawn model)) (drawn model))
    (answer (listed 5))
    (check (and (nil? (model :dialog)) (= "s-a1" (model :session-id))) (string "the match opens: " (model :session-id)))
    # Two answer: the list stands on them, and is no longer said to be read.
    (def model (shell))
    (typed model "try")
    (frame/update model (msg/key :enter))
    (answer (listed 5))
    (check (and (model :dialog) (= "s-b" (model :session-id))) (drawn model))
    (check (not (string/find "Still reading" (drawn model))) (drawn model))
    # Older ones may answer too: they are asked for first.
    (def model (shell))
    (typed model "try the peg")
    (frame/update model (msg/key :enter))
    (answer (listed 640))
    (check (model :dialog) "not opened on what the list alone holds")
    (answer @{"sessions" [] "total" 1})
    (check (= "s-a1" (model :session-id)) (string "the one of all: " (model :session-id)))
    # Typed on since, or no search at all: nothing opens by itself.
    (def model (shell))
    (typed model "try the")
    (frame/update model (msg/key :enter))
    (typed model " peg")
    (answer (listed 5))
    (check (model :dialog) "typed on")
    (def model (shell))
    (frame/update model (msg/key :f2))
    (check (string/find "Still reading the sessions" (drawn model)) (drawn model))
    (frame/update model (msg/key :enter))
    (answer (listed 5))
    (check (model :dialog) "no search")))

(deftest "sessions: in a line of 26 forks each row keeps the start of its name, at 100, 60 and 40 columns"
  (def was commands/api-call)
  (def es (seq [i :range [0 27]]
            @{"id" (string "s-d" i) "title" (string "deep " i " of a long line") "parent_id" (if (= 0 i) :null (string "s-d" (dec i))) "depth" i
              "updated_at" today "working_directory" "/w" "turn_count" i}))
  (set commands/api-call (fn [model method path body then & _] (then model (map |(table/clone $) es))))
  (defer (set commands/api-call was)
    (def model (m/make-model :session-id "s-d26"))
    (each [w h] [[100 40] [60 20] [40 14] [100 40]]
      (frame/update model (msg/window-size w h))
      (commands/open-sessions-dialog model)
      (frame/compose-frame model)
      (def d (dialog/current model))
      (each query ["" "deep"]
        (put d :search query)
        (dialog/forget-visible-memo d)
        (def seen @{})
        (loop [i :range [0 27 2]]
          (dialog/picker-reseat-selection d (string "s-d" i))
          (each line (map mouse/plain-frame-row (frame/compose-frame model))
            (check (not (string/has-prefix? "…" (string/trim line " ›▾▸⋯0123456789"))) (string w " columns: " line))
            (loop [n :range [0 27] :when (peg/find ~(* ,(string "deep " n) (not :d)) line)] (put seen n line))))
        (check (= 27 (length seen)) (string/format "%d columns, %q: %d rows named" w query (length seen)))
        # Past the last indent there is room for, a row says how deep it is.
        (check (string/find (if (= w 100) "  ▾ deep 9 of" "⋯9 ▾ deep 9 of") (seen 9)) (string w " columns: " (seen 9)))))))

(finish)
