# test-tui-home-commands.janet -- the slash commands about this home and
# this shell (tui/home-commands.janet, tui/execs.janet, tui/gc-report.janet)
# over a stubbed control surface: the catalog entries, /fork, /context and
# its part views, the /btw pane, /evict's argument forms, /doctor, /backup's job, the
# /profile roster, /web, /import, /gc, and the pending-exec band and
# /execs; the organism's /context answer over a real store; and a
# pseudo-terminal run where a backgrounded eval shows on the band, /execs
# opens it live and Ctrl+X stops it.  Cases follow upstream
# test/tui/slash-test.lisp, bare-sheets-test.lisp and
# test/gateway/background-test.lisp where the Janet port carries the claim.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/tui/paint)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/store)
(import /nodecode/context)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/composer)
(import /nodecode/ui/text)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/editor)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/mouse)
(import /nodecode/tui/slash)
(import /nodecode/tui/commands)
(import /nodecode/tui/home-commands :as home)
(import /nodecode/tui/execs :as tui-execs)
(import /nodecode/tui/gc-report)
(import /nodecode/tui/transcript/ingest :as ig)
(import /test/mock)
(import /nodecode/gateway)
(import /nodecode/api)
(import /nodecode/backup)
(import /nodecode/profiles)
(import /nodecode/organism)

(def home-dir (scratch-home "tui-home-commands"))
(os/setenv "HOME" home-dir)
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)

(def sent @[])
(defn frame-model [&opt w h]
  (def model (m/make-model :session-id "s-home"
                           :client @{:session-id "s-home" :conn @{:send (fn [f] (array/push sent f))}}))
  (frame/update model (msg/window-size (or w 100) (or h 30)))
  model)
(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn type-string [model text] (each c text (press model (string/from-bytes c))))
(defn run-line [model line] (press model "/") (type-string model (string/slice line 1)) (press model :enter))
(defn status-said [model] (get-in model [:composer-status :text] ""))
(defn labels [model] (map |($ :label) (or (get (dialog/current model) :rows) [])))

(def calls @[])
(var answers @{})
(defn stub [] (array/clear calls)
  (set home/api-call (fn [model method path body then]
                       (array/push calls [method path body])
                       (then model (let [a (answers [method path])] (if (function? a) (a body) (or a @{}))))))
  )
(stub)

# ------------------------------------------------------------ the catalog

(deftest "catalog: the nine commands are offered, /profiles an alias"
  (each n ["execs" "fork" "context" "doctor" "backup" "profile" "web" "import" "gc"]
    (check (slash/find-builtin n) n)
    (check (commands/handlers n) (string n " has a handler")))
  (check (= "profile" ((slash/find-command "profiles") :name))))

# ------------------------------------------------------------ /fork

(deftest "/fork mints a session at the head of this one and switches to it"
  (stub)
  (var switched nil)
  (set home/switch-to (fn [model sid] (set switched sid)))
  (set answers @{["POST" "/api/gateway/sessions"] (fn [body] @{"session_id" (body "session_id")})})
  (def model (frame-model))
  (run-line model "/fork")
  (check (= "Nothing to fork yet: the session has no prompt" (status-said model)) "an empty session forks nothing")
  (check (empty? calls) "and asks nothing")
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/fork")
  (def [method path body] (last calls))
  (check (= "s-home" (body "parent")) "the fork names this session its parent")
  (check (nil? (body "cwd")) "and no folder: it works where its parent does")
  (check (= switched (body "session_id")) "the shell switches to it")
  (check (string/has-prefix? "Forked from " (status-said model)) (status-said model))
  (check (not (string/find "s-home" (status-said model))) "never by its id")
  # Till a prompt is sent the gateway lists it not; the sessions list
  # shows it from here, under its parent, while it is the one open.
  (put-in model [:client :session-id] switched)
  (def listed (commands/with-standby-fork model @[@{"id" "s-new" "depth" 0} @{"id" "s-home" "title" "Home" "depth" 0}
                                                  @{"id" "s-old" "depth" 0}]))
  (check (= switched ((listed 2) "id")) "the fresh fork is listed, right under its parent")
  (check (= 1 ((listed 2) "depth")) "a level deeper")
  (check (= "s-home" ((listed 2) "parent_id")) "its parent named")
  (check (find |(= switched ($ "id")) (commands/listable-sessions listed switched)) "and kept, though nothing was said in it")
  (check (= 1 (length (commands/with-standby-fork model @[@{"id" switched}]))) "once the gateway lists it, it is not doubled")
  (put-in model [:client :session-id] "s-other")
  (check (= 1 (length (commands/with-standby-fork model @[@{"id" "s-home"}]))) "left, it is not shown")
  (put-in model [:client :session-id] "s-home")
  (put model :session-title "Printf demo")
  (run-line model "/fork")
  (check (= "Forked from “Printf demo”: send a prompt to keep it" (status-said model)) "a named one by its name")
  # The switch starts the fork with no title of its own (the stub here does not).
  (put model :session-title nil)
  (check (= "Fork of Printf demo" (paint/session-display-title model nil)) (string "the header names the fork for its parent: " (paint/session-display-title model nil)))
  (editor/insert (model :editor) "Now reply with just: fork ok")
  (frame/submit model)
  (check (= "Now reply with just: fork ok" (paint/session-display-title model nil)) (string "its first prompt names it: " (paint/session-display-title model nil)))
  (run-line model "/fork now")
  (check (string/find "takes no argument" (status-said model))))

# ------------------------------------------------------------ /context

(def context-data
  @{"total" 50000 "estimated" false "window" 200000 "grade" "default" "summary" "mock/m1 · default window · evicts at 80% (160k)"
    "summary_tone" "muted" "rounds" 3 "evictions" 1
    "parts" @[@{"key" "prompt" "label" "standing prompt" "tone" "context-prompt" "tokens" 8000 "items" @[@{"text" "standing prompt" "tokens" 8000}]}
              @{"key" "tools" "label" "tools" "tone" "context-tools" "tokens" 2000 "items" @[@{"text" "eval" "tokens" 2000}]}
              @{"key" "history" "label" "history" "tone" "thought" "tokens" 40000
                "items" @[@{"text" "first ask" "tokens" 10000} @{"text" "second ask" "tokens" 30000}]}]
    "units" @[@{"turn_id" "t-1" "number" 1 "tokens" 10000 "prompt" "first ask" "terminal" true}
              @{"turn_id" "t-2" "number" 2 "tokens" 30000 "prompt" "second ask" "terminal" true}]})

(deftest "/context: the model named once, the window's line under the gauge without it"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] @{"text" "context" "context" (merge context-data {"window_line" "default window · evicts at 80% (160k)"})})})
  (def model (frame-model))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "medium"})
  (run-line model "/context")
  (def lines (map |(string/join (map (fn [sg] (sg :text)) $)) ((dialog/current model) :summary-rows)))
  (check (= 1 (count |(string/find "mock/m1" $) lines)) (string/join lines "\n"))
  (check (find |(and (string/has-prefix? "evicts at 80% (160k)" $) (string/has-suffix? " · default window" $)) lines)
         (string "the window's line leads with where eviction starts, its grade last: " (string/join lines "\n"))))

(deftest "/context: a summary row too wide drops whole parts, never half a sentence"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] @{"text" "context" "context" (merge context-data {"window_line" "default window · evicts at 80% (160k)"})})})
  (def model (frame-model 44 14))
  (put model :target @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "medium"})
  (run-line model "/context")
  (def rows (map string (frame/compose-frame model)))
  (def text (string/join rows "\n"))
  (def summary (take-while |(not (string/find "██" $)) (drop-while |(not (string/find "Model" $)) rows)))
  # A row that lost parts says so at its end, and no part is cut through.
  (check (and (pos? (length summary))
              (all |(or (not (string/find "…" $)) (string/has-suffix? " …" (string/trimr $))) summary)
              (find |(string/has-suffix? " …" (string/trimr $)) summary)) text)
  (check (string/find "evicts at 80% (160k)" text) "where eviction starts stays")
  (check (deep= @["a" " · b" " …"] (map |($ :text) (dialog/fit-summary-segs [{:text "a"} {:text " · b · c"}] 7))) "a part cut off a segment's tail, marked")
  (check (deep= @["a"] (map |($ :text) (dialog/fit-summary-segs [{:text "a"} {:text " · b"}] 2))) "a segment of one part goes whole")
  (check (deep= @["learned window · evicts at 85% (850k)" " …"] (map |($ :text) (dialog/fit-summary-segs [{:text "learned window · evicts at 85% (850k), down to 50%"}] 40))) "a part's , clause goes before the part")
  (check (deep= @["abc · de"] (map |($ :text) (dialog/fit-summary-segs [{:text "abc · de"}] 8))) "a row that fits is untouched")
  (press model :escape))

(deftest "/context: a part says what it is, and Esc comes back to its row"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (def model (frame-model))
  (run-line model "/context")
  (def list (dialog/current model))
  (press model :down) (press model :enter)
  (def d (dialog/current model))
  (check (= "Context / tools" (d :title)))
  (check (string/find "each tool's schema" (string/join (map |($ :text) (first (d :summary-rows)))))
         "the part's line under its title")
  (press model :escape)
  (def back (dialog/current model))
  (check (= "Context" (back :title)) "Esc goes back")
  (check (= list back) "to the list itself, at once: no second read a quick Esc would beat")
  (check (= "tools" ((dialog/picker-highlighted-row back) :value)) "on the row it opened from")
  (press model :escape)
  (run-line model "/context")
  (check (= "prompt" ((dialog/picker-highlighted-row (dialog/current model)) :value)) "a fresh /context starts at the top"))

(deftest "/context: over time opens as a step, and Esc comes back to its row"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] (if (= "/context time" (body "line"))
                              @{"text" "round 1  5.2k\nround 2  6.0k"}
                              @{"text" "context" "context" context-data}))})
  (def model (frame-model))
  (run-line model "/context")
  (press model :end) (press model :enter)
  (def d (dialog/current model))
  (check (= "Context / over time" (d :title)) "a step of its own, not a line in the composer")
  (check (= 2 (length (d :rows))) "a row for each round")
  (press model :escape)
  (def back (dialog/current model))
  (check (= "Context" (back :title)) "Esc goes back")
  (check (= :time ((dialog/picker-highlighted-row back) :value)) "on the over time row")
  (press model :escape)
  # Esc Esc in one read from a step closes /context, as two presses would.
  (run-line model "/context")
  (press model :down) (press model :enter)
  (check (= "Context / tools" ((dialog/current model) :title)))
  (frame/update model (msg/key :escape :mod msg/mod-alt))
  (check (nil? (dialog/current model)) "closed, not back on the list"))

(deftest "/evict: Through a turn you pick, then Esc, is back on /evict's list, on its row"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] (case (body "line")
                              "/context" @{"text" "context" "context" context-data}
                              "/context history" @{"text" "history" "context" context-data "part" "history"}))})
  (def model (frame-model))
  (run-line model "/evict")
  (def ev (dialog/current model))
  (check (= "Evict context" (ev :title)))
  (press model :end) (press model :enter)
  (check (= "Context / history" ((dialog/current model) :title)) "the turns to pick from")
  (press model :escape)
  (check (= ev (dialog/current model)) (string "Esc is back on /evict, not " ((dialog/current model) :title)))
  (check (= :through (dialog/picker-highlighted-value ev)) "on the row it came from")
  (press model :escape)
  (check (nil? (dialog/current model)) "and a second Esc closes it"))

(deftest "/context: the parts as rows, history opens to its turns, Enter evicts through one"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] (case (body "line")
                              "/context" @{"text" "context" "context" context-data}
                              "/context history" @{"text" "history" "context" context-data "part" "history"}
                              "/context time" @{"text" "3 rounds · peak 60k · now 50k · 1 eviction"}))
                 ["POST" "/api/gateway/sessions/s-home/evict"] @{"evicted_turn_count" 1}})
  (def model (frame-model))
  (run-line model "/context")
  (def d (dialog/current model))
  (check (= "Context" (d :title)))
  (check (= "50k / 200k tokens · 25.0% used" (string/join (map |($ :text) (first (d :summary-rows)))))
         "the occupancy leads the header, the gauge under it")
  (check (deep= @["standing prompt" "tools · 1" "history · 2 turns" "free" "over time"] (labels model)) (labels model))
  (check (= ["POST" "/api/gateway/slash" {"line" "/context" "session_id" "s-home"}] (first calls)) "the organism answers it")
  (press model :down) (press model :down) (press model :enter)
  (check (= "Context / history" ((dialog/current model) :title)) "history opens to its turns")
  (check (deep= @["first ask" "second ask"] (labels model)))
  (check (string/find "−10k" ((first ((dialog/current model) :rows)) :suffix)) "the first turn says what it frees")
  (check (string/find "kept: newest" ((last ((dialog/current model) :rows)) :suffix)) "the newest stays")
  (press model :enter)
  (check (deep= ["POST" "/api/gateway/sessions/s-home/evict" {"through" "t-1"}] (last calls)) "Enter evicts through it")
  (check (= "Evicted 1 turn from the context" (status-said model)))
  (run-line model "/context history")
  (check (= "Context / history" ((dialog/current model) :title)) "/context history opens the view at once")
  (press model :end)
  (press model :enter)
  (check (= "Context / history" ((dialog/current model) :title)) "Enter on the kept turn keeps the list")
  (check (string/find "newest is never evicted" (status-said model)) (status-said model))
  (press model :escape)
  (check (= "Context" ((dialog/current model) :title)) "Esc goes back to the parts")
  (dialog/picker-reseat-selection (dialog/current model) :free)
  (check (= :free (dialog/picker-highlighted-value (dialog/current model))) "on the free row")
  (check (not (string/find "enter" (((dialog/current model) :hint-for) (dialog/current model)))) "Enter is not offered there")
  (press model :enter)
  (check (= "Context" ((dialog/current model) :title)) "and Enter there keeps the list")
  (press model :escape)
  (check (nil? (dialog/current model)) "one Esc closes it"))

(deftest "/evict: a percent, `through TURN', and what it does not offer"
  (stub)
  (set answers @{["POST" "/api/gateway/sessions/s-home/evict"] @{"evicted_turn_count" 2}})
  (def model (frame-model))
  (run-line model "/evict 40%")
  (check (deep= ["POST" "/api/gateway/sessions/s-home/evict" {"percent" 40}] (last calls)))
  (run-line model "/evict through t-9")
  (check (deep= ["POST" "/api/gateway/sessions/s-home/evict" {"through" "t-9"}] (last calls)))
  (def n (length calls))
  (run-line model "/evict 0")
  (check (= n (length calls)) "0 is no percent")
  (check (string/find "No amount named “0”" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (run-line model "/evict all")
  (check (deep= ["POST" "/api/gateway/sessions/s-home/evict" {"percent" 100}] (last calls)) "the dialog's own word")
  (run-line model "/evict")
  (check (index-of "Through a turn you pick" (labels model)) "the dialog offers a turn picked from /context")
  (press model :escape))

(deftest "organism: /context's answer over a real store"
  (def st (store/open (util/path-join home-dir "ctx.jsonl")))
  (def sid "s-ctx")
  (store/append st sid "session.created" @{"cwd" home-dir})
  (each [t ask] [["t-a" "first"] ["t-b" "second"]]
    (store/append st sid "turn.started" @{"input" ask} :turn-id t)
    (store/append st sid "turn.input_committed" @{"role" "user" "content" [@{"type" "text" "text" (string/repeat "x" 4000)}]} :turn-id t)
    (store/append st sid "turn.completed" @{} :turn-id t))
  (def a (context/context-answer st sid "" :system (string/repeat "s" 400) :tools [{"name" "eval" "description" "d"}] :about "mock/m1"))
  (def data (a "context"))
  (check (data "estimated") "no round yet: the record's estimate")
  (check (string/find "occupancy: ~" (a "text")) (a "text"))
  (check (string/find "evictable: 1 turns" (a "text")) "every turn but the newest may go")
  (check (deep= @["first" "second"] (map |($ "prompt") (data "units"))))
  (store/append st sid "turn.usage" @{"input-tokens" 9000 "cached-input-tokens" 1000 "voided" false} :turn-id "t-b")
  (def b ((context/context-answer st sid "" :system "s" :tools []) "context"))
  (check (= 10000 (b "total")) "a measured round is the occupancy")
  (check (not (b "estimated")))
  (store/append st sid "context.evicted" @{"turns" ["t-a"] "reason" "asked"})
  (def c ((context/context-answer st sid "" :system "s" :tools []) "context"))
  (check (c "estimated") "a round measured before the newest eviction gives way to the estimate")
  (check (= 1 (length (c "units"))) "the evicted turn is out")
  (check (= "history" ((context/context-answer st sid "history" :system "s" :tools []) "part")))
  (check (string/find "1 round" ((context/context-answer st sid "time") "text")))
  (store/append st sid "turn.usage" @{"input-tokens" 4000 "cached-input-tokens" 0 "voided" false} :turn-id "t-b")
  (def lines (string/split "\n" ((context/context-answer st sid "time") "text")))
  (check (= 4 (length lines)) (string "a summary, a blank, then a row per round: " (string/join lines " | ")))
  (check (and (string/find "10k" (lines 2)) (string/find "▇" (lines 2))) (lines 2))
  (check (string/find "◆" (lines 3)) (string "the round after the eviction marked: " (lines 3)))
  (check (string/find "no part by that name" ((context/context-answer st sid "nonsense") "text")))
  (store/close st))

# ------------------------------------------------------------ /btw

(deftest "/btw: the pane asks off the loop, shows the answer, follows up with the thread, Esc closes"
  (stub)
  (def held @[])
  (def opts @[])
  (set home/api-call (fn [model method path body then & o]
                       (array/push calls [method path body]) (array/push held then) (array/push opts (struct ;o))))
  (def model (frame-model 100 30))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (run-line model "/btw what did we change?")
  (check (and ((last opts) :detached) (> ((last opts) :seconds) 30))
         "the call runs on its own fiber organism-side and waits past the lane's 30 seconds")
  (def d (dialog/current model))
  (check (= "/btw" (d :title)) "a docked pane titled /btw")
  (check (not (dialog/sheet? d)))
  (check (deep= ["POST" "/api/gateway/btw" {"session_id" "s-home" "question" "what did we change?" "history" @[]}] (last calls))
         "the organism is asked, no history yet")
  (check (empty? sent) "no prompt went down the lane: no turn starts")
  (check (string/find "› what did we change?" (screen)) "the question shows")
  (check (string/find "thinking…" (screen)) "pending while the call runs")
  (check (peg/find ~(* "enter" :s+ "follow up" :s+ "esc" :s+ "close") (screen)) "the footer's keys")
  ((last held) model @{"text" "We renamed **two** files."})
  (check (not (string/find "thinking…" (screen))) "the answer replaces the pending line")
  (check (string/find "We renamed two files." (screen)) "Markdown drawn, its markers hidden")
  (press model :enter)
  (check (= d (dialog/current model)) "Enter on an empty line keeps the pane")
  (check (= 1 (length calls)))
  (type-string model "and why?")
  (check (deep= @["› what did we change?"] (filter |(string/has-prefix? "›" $)
                                                    (map |(string/trim (string/join (map (fn [s] (s :text)) ((($ :paint) false 80) 0))))
                                                         ((dialog/current model) :rows))))
         "the typed line never filters the thread")
  (press model :enter)
  (check (deep= ["POST" "/api/gateway/btw" {"session_id" "s-home" "question" "and why?"
                                            "history" @[{"question" "what did we change?" "answer" "We renamed **two** files."}]}]
                (last calls))
         "a follow-up carries the exchange so far")
  (check (string/find "› and why?" (screen)))
  (check (string/find "We renamed two files." (screen)) "the earlier exchange stays in the pane")
  ((last held) model @{:error "no model is configured for side work"})
  (check (string/find "no model is configured" (screen)) "a failure shows in the pane")
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc closes")
  (run-line model "/btw")
  (check (string/find "Usage: /btw" (status-said model)) "a question is needed")
  (check (nil? (dialog/current model))))

(deftest "/btw: a follow-up after an answer taller than the pane shows its own answer"
  (stub)
  (def held @[])
  (set home/api-call (fn [model method path body then & _] (array/push calls [method path body]) (array/push held then)))
  (def model (frame-model 100 30))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (run-line model "/btw first?")
  ((last held) model @{"text" (string/join (seq [i :range [0 30]] (string "Paragraph " i " of the first answer.")) "\n\n")})
  (check (string/find "› first?" (screen)) "a first answer shows from its question")
  (type-string model "second?")
  (press model :enter)
  (check (string/find "› second?" (screen)) "the follow-up's question shows while it is pending")
  (check (string/find "thinking…" (screen)))
  ((last held) model @{"text" "THE SECOND ANSWER"})
  (check (string/find "› second?" (screen)) "the newest question stays in view")
  (check (string/find "THE SECOND ANSWER" (screen)) "and its answer with it")
  (for i 0 6 (type-string model (string "q" i)) (press model :enter) ((last held) model @{"text" (string "a" i)}))
  (check (deep= @[{"question" "q1" "answer" "a1"} {"question" "q2" "answer" "a2"}
                  {"question" "q3" "answer" "a3"} {"question" "q4" "answer" "a4"}]
                (get-in (last calls) [2 "history"]))
         "a follow-up sends only the newest exchanges back"))

(deftest "/btw: the thread wraps at the width the pane paints at, a resize re-wraps it"
  (stub)
  (def held @[])
  (set home/api-call (fn [model method path body then & _] (array/push calls [method path body]) (array/push held then)))
  (def model (frame-model 100 30))
  (defn screen [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (run-line model "/btw why?")
  (def words (string/join (seq [i :range [0 24]] (string "word" i)) " "))
  ((last held) model @{"text" words})
  (defn answer-rows []
    (filter |(string/find "word" $) (screen)))
  (def wide (answer-rows))
  (def d (dialog/current model))
  (check (= 2 (length wide)) (string "two rows at 100 columns: " (length wide)))
  (frame/update model (msg/window-size 60 30))
  (def narrow (answer-rows))
  (check (= 4 (length narrow)) (string "four rows at 60 columns: " (length narrow)))
  (check (all |(not (string/find "…" $)) narrow) "re-wrapped, not cut")
  (check (string/find "word23" (string/join narrow " ")) "the last word still shows")
  (check (= (d :btw-width) (do (screen) (d :btw-width))) "a frame at the same width wraps nothing again")
  (frame/update model (msg/window-size 100 30))
  (check (deep= wide (answer-rows)) "back at 100 columns: the first wrap again"))

# ------------------------------------------------------------ /doctor, /backup

(deftest "/doctor shows the facts, remedies on the problems"
  (stub)
  (set answers @{["POST" "/api/gateway/doctor"]
                 @{"facts" @[@{"label" "default model" "detail" "mock/m1" "tone" "ok"}
                             @{"label" "git" "detail" "missing" "tone" "warn" "remedy" "install git"}]}})
  (def model (frame-model))
  (run-line model "/doctor")
  (def text (string (home/doctor-text ((answers ["POST" "/api/gateway/doctor"]) "facts"))))
  (check (= "default model  mock/m1\ngit            missing — install git" text) text)
  (check (string/find "install git" (string/format "%j" (model :composer-status))) "the answer lands"))

(defn real-routes
  "The organism's own routes, in process, as the shell's api-call answers:
  the decoded body, or :error with the refusal's message."
  []
  (array/clear calls)
  (set home/api-call
       (fn [model method path body then]
         (array/push calls [method path body])
         (def q (string/find "?" path))
         (def r (gateway/dispatch @{:method method :path (if q (string/slice path 0 q) path)
                                    :query (if q (tabseq [kv :in (string/split "&" (string/slice path (inc q)))
                                                          :let [[k v] (string/split "=" kv)]] k v) @{})
                                    :headers @{} :body (if body (json/encode body) "")} true))
         (def b (let [b (r :body)] (if (bytes? b) (try (json/decode b) ([_] b)) b)))
         (then model (if (and (dictionary? b) (b "error"))
                       @{:error (or (get-in b ["error" "message"]) (string/format "%j" (b "error")))}
                       b)))))

(deftest "/backup starts the organism's job and says where it went once done"
  (spit (util/path-join (paths/home) "AGENTS.md") "rules\n")
  (real-routes)
  (set home/backup-poll-seconds 0.05)
  (def model (frame-model))
  (run-line model "/backup")
  (check (= ["POST" "/api/gateway/backups" {}] (first calls)) "it asks the organism's route")
  (check (< 1 (length calls)) "it reads the job until it is done")
  (def said (status-said model))
  (check (string/has-prefix? "Backed up (" said) said)
  (check (string/find "keep it where you keep passwords:\n" said) said)
  # From ~ when the backups sit under the account's home: short enough to fit.
  (def h (string/trimr (util/home-dir) "/"))
  (def dir (backup/backups-dir))
  (def shown (if (string/has-prefix? (string h "/") dir) (string "~" (string/slice dir (length h))) dir))
  (check (string/has-prefix? "~/" shown) (string "the scratch home is under ~: " dir))
  (check (string/has-prefix? (string shown "/nodecode-") (last (string/split "\n" said))) "the path on a line of its own")
  (def made (backup/backups))
  (check (= 1 (length made)) "one archive kept")
  (check (string/find ((first made) "name") said) "the name it says is the one kept")
  # A job already running is the route's refusal, said as it is.
  (put backup/job :state :running)
  (put backup/job :verb :backup)
  (run-line model "/backup")
  (check (= "backup: a backup is running; one at a time" (status-said model)) (status-said model))
  (put backup/job :state :done)
  (stub))

# ------------------------------------------------------------ /profile

(deftest "/profile: the roster, a new profile, boot by default, export, delete"
  (def model (frame-model))
  (run-line model "/profile")
  # The test's home is outside the roster: it leads, marked current.
  (def here (paths/profile-name))
  (check (deep= @[here "default" "New profile" "New empty profile" "New fork" "Bring a profile in" "Install a distribution"] (labels model)))
  (check (string/find "running here · not in the roster" ((first ((dialog/current model) :rows)) :detail)))
  (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
  (type-string model "work") (press model :enter)
  (check (util/dir? (paths/profile-home "work")) "the field makes the home")
  (check (string/find "created work at" (status-said model)) (status-said model))
  (check (= "settings" (get (profiles/read-manifest (paths/profile-home "work")) "clone")) "a settings clone")
  (check (deep= @[here "default" "work" "New profile" "New empty profile" "New fork" "Bring a profile in" "Install a distribution"] (labels model))
         "the roster comes back with it")
  (check (= "work" (dialog/picker-highlighted-value (dialog/current model))) "seated on the new row")
  (press model :right)
  (check (deep= @["Run it here, now" "Boot it by default" "Export its home…" "Export it whole…"
                  "New profile from it…" "Delete its whole home"] (labels model)) (string/format "%j" (labels model)))
  (press model :left)
  (check (= "work" (dialog/picker-highlighted-value (dialog/current model))) "← comes back to the roster, on its row")
  (check (string/find "→ more" (((dialog/current model) :hint-for) (dialog/current model))) "a home's row offers → more")
  (dialog/picker-reseat-selection (dialog/current model) :new)
  (check (not (string/find "→" (((dialog/current model) :hint-for) (dialog/current model)))) "a row it does nothing on does not")
  (dialog/picker-reseat-selection (dialog/current model) "work")
  (press model :right)
  (press model :down) (press model :enter)
  (check (= "work" (paths/sticky-profile)) "it boots by default now")
  (check (string/find "work boots by default" (status-said model)))
  (press model :right)
  (check (index-of "Stop booting it by default" (labels model)))
  # Export its home: the field takes a path, the archive lands there.
  (dialog/picker-reseat-selection (dialog/current model) :export)
  (press model :enter)
  (def archive (util/path-join home-dir "work.tar.gz"))
  (type-string model archive) (press model :enter)
  (check (util/file? archive) "the archive is written")
  (check (= (string "exported work to " archive) (status-said model)) (status-said model))
  # Bring it back in as another profile, from the roster's own row.
  (os/rename (paths/profile-home "work") (string (paths/profile-home "work") "-moved"))
  (press model :escape)
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :import)
  (press model :enter)
  (check (= "Archive" ((dialog/current model) :input-label)))
  (type-string model archive) (press model :enter)
  (check (string/find "imported work from" (status-said model)) (status-said model))
  (check (util/dir? (paths/profile-home "work")))
  (util/rm-rf (string (paths/profile-home "work") "-moved"))
  # New fork from it: a clone of that home.
  (dialog/picker-reseat-selection (dialog/current model) "work")
  (press model :right)
  (dialog/picker-reseat-selection (dialog/current model) :from)
  (press model :enter)
  (check (= " New from work" ((dialog/current model) :context)))
  (type-string model "lab") (press model :enter)
  (check (= "work" (get (profiles/read-manifest (paths/profile-home "lab")) "source")))
  # Delete asks first; the default is refused before anything is asked.
  (dialog/picker-reseat-selection (dialog/current model) "lab")
  (press model :delete)
  (check (= "Delete profile" ((dialog/current model) :title)) "Delete asks first")
  (press model :down) (press model :enter)
  (check (not (util/dir? (paths/profile-home "lab"))) "the home is gone")
  (check (= "deleted lab" (status-said model)))
  (dialog/picker-reseat-selection (dialog/current model) "default")
  (def d-hint (((dialog/current model) :hint-for) (dialog/current model)))
  (check (not (string/find "delete" d-hint)) (string "the default's row offers no Delete: " d-hint))
  (press model :delete)
  (check (string/find "profile: the default profile is" (status-said model)) (status-said model))
  # Enter on a home relaunches this shell there once the loop ends.
  (press model :enter)
  (check (= "switching to default: this shell comes back in that home" (status-said model)) (status-said model))
  (check (= "default" home/relaunch-profile))
  (set home/relaunch-profile nil)
  (check (deep= ["/bin/nodecode" "-p" "work" "--x"] (profiles/switch-plan "work" ["/bin/nodecode" "-p" "old" "--x"]))
         "the plan drops the profile flag it carried")
  (press model :escape)
  (run-line model "/profile delete work")
  (check (= "Delete profile" ((dialog/current model) :title)) "a delete without --yes is asked")
  (press model :escape) (press model :escape)
  (run-line model "/profile use default")
  (check (nil? (paths/sticky-profile)) "the default boots again")
  (run-line model "/profile create bad!name")
  (check (string/find "not a profile name" (status-said model))))

# ------------------------------------------------------------ /web, /import, /gc

(deftest "/web: the link with its token, or why there is none"
  (check (string/find "not running" ((home/web-text nil) 0)))
  (check ((home/web-text nil) 1) "an error"))

(deftest "/import: the homes found and a folder, then the preview, then Import"
  (def ops @[])
  (set home/admin-call (fn [model op args then] (array/push ops [op args]) (then model "would land: 2 skills" false)))
  (def model (frame-model))
  (run-line model "/import")
  (check (= "A folder…" (last (labels model))))
  (press model :up) (press model :enter)
  (type-string model "/tmp/elsewhere") (press model :enter)
  (check (deep= ["import" [{"source" "/tmp/elsewhere"} false]] (first ops)) "the preview reads the folder")
  (check (deep= @["Import" "Not now"] (labels model)))
  (check (= false (dialog/picker-highlighted-value (dialog/current model))) "Not now is where it opens")
  (press model :up)
  (press model :enter)
  (check (deep= ["import" [{"source" "/tmp/elsewhere"} true]] (last ops)) "Import lands it"))

(deftest "/gc: the dialog, the counters and a fresh window"
  (def f (gc-report/timed (fn [x] :work) (fn [x] (+ x 1))))
  (gc-report/reset)
  (f 1) (f 2)
  (gccollect)
  (f 3)
  (check (= 3 (gc-report/stats :spans)))
  (check (<= 1 (gc-report/stats :collections)) "the forced collection is seen")
  (def text (gc-report/gc-text "show"))
  (check (string/has-prefix? "ui spans: 3" text) text)
  (check (string/find "work: 3 spans" text))
  (check (= "gc attribution window reset" (gc-report/gc-text "reset")))
  (check (= 0 (gc-report/stats :spans)))
  (def model (frame-model))
  (run-line model "/gc")
  (check (deep= @["Show the counters" "Restart the window"] (labels model)))
  (press model :enter)
  (check (string/find "ui spans" (string/format "%j" (model :composer-status))))
  (run-line model "/gc bogus")
  (check (string/find "offers no such choice" (status-said model))))

(deftest "an api call sends its body as JSON text too, its nulls kept"
  (array/clear sent)
  (def model (frame-model))
  (put (model :client) :awaiting @{})
  (commands/api-call model "POST" "/api/gateway/auxiliary-model" {"model" :null} (fn [&] nil) :seconds 0.05)
  (def args (get-in (last sent) ["command" "args"]))
  (check (= "{\"model\":null}" (get args 3)) (string/format "%j" (last sent))))

# ------------------------------------------------------------ the band, /execs

(defn frame-of [id status chunk offset &opt extra]
  @{"type" "session_background_process_updated" "session_id" "s-home"
    "process" (merge @{"shell_session_id" id "tool_call_id" (string "call-" id) "command" (string "(work " id ")")
                       "status" status "output_b64" (util/base64-encode chunk) "offset" offset}
                     (or extra {}))})

(defn fold [model payload] (frame/fold-frame model @{"payload" payload}))

(deftest "band: a running eval's output lands on its card, spliced by offset"
  (def model (frame-model))
  (def card @{:kind :tool-call :tool-call-id "call-7" :tool-name "eval" :text "" :text-rev 0 :tool-status "running"})
  (array/push (get-in model [:state :tail-rows]) card)
  (fold model (frame-of 7 "running" "one\ntwo\n" 0))
  (fold model (frame-of 7 "running" "two\nthree\n" 4))
  (check (= "one\ntwo\nthree" (card :text)) "an overlapping chunk is not doubled")
  (def row (tui-execs/find-band-row (model :state) 7))
  (check (= 3 ((tui-execs/row-output-lines row) 2)) "three lines written")
  (fold model (frame-of 7 "running" (string/repeat "line\n" 2000) 14))
  (def [lines omitted] (tui-execs/row-output-lines row))
  (check (pos? omitted) "past the kept bounds, the omission is counted")
  (check (find |(string/has-prefix? "⋮ +" $) lines) "and said in a line of its own")
  (fold model (frame-of 7 "exited" "" 10014 {"exit_code" 130 "stopped" {"by" "operator"}}))
  (check (nil? (tui-execs/find-band-row (model :state) 7)) "an ended exec leaves the band")
  (check (= 7 ((first ((model :state) :ended-band-rows)) :id)) "and is listed among those that ended"))

(deftest "band: an eval's end leaves its settled result on the card"
  # A failed eval prints nothing: its error rides the tool result, which
  # the process's empty output must not overwrite.
  (def model (frame-model))
  (def card @{:kind :tool-call :tool-call-id "call-8" :tool-name "eval" :text "ERROR in form 1 of 1: boom"
              :text-rev 1 :tool-status "error"})
  (array/push (get-in model [:state :tail-rows]) card)
  (fold model (frame-of 8 "exited" "" 0 {"exit_code" 1}))
  (check (= "ERROR in form 1 of 1: boom" (card :text)) "the error stands")
  (check (= 1 (card :text-rev)) "the card untouched")
  (def bg @{:kind :tool-call :tool-call-id "call-9" :tool-name "eval" :text "" :text-rev 0 :tool-status "background"})
  (array/push (get-in model [:state :tail-rows]) bg)
  (fold model (frame-of 9 "running" "tick\n" 0))
  (check (= "tick" (bg :text)) "a backgrounded call's card still follows its output"))

(deftest "/execs: an exec's command reads as its call's card does, its strings filled in"
  (def model (frame-model))
  (def card @{:kind :tool-call :tool-call-id "call-21" :tool-name "eval" :text "" :text-rev 0 :tool-status "running"
              :tool-args (json/encode {"code" "(write-file \"notes.txt\" ($ \"t\"))" "strings" {"t" "hi"}})})
  (array/push (get-in model [:state :tail-rows]) card)
  (fold model (frame-of 21 "running" "" 0 {"command" "(write-file \"notes.txt\" ($ \"t\"))"}))
  (run-line model "/execs")
  (def d (dialog/current model))
  (def header (string/join (map |($ :text) (first (d :summary-rows)))))
  (check (string/find "\"hi\"" header) header)
  (check (not (string/find "($" header)) "no placeholder left")
  (press model :escape)
  (fold model (frame-of 21 "exited" "" 0 {"exit_code" 0})))

(deftest "/execs: one opens its view, live; Ctrl+X interrupts; more open a picker"
  (array/clear sent)
  (def model (frame-model))
  (check (= "No exec has run in this window yet" (do (run-line model "/execs") (status-said model))))
  (fold model (frame-of 1 "running" "tick 1\n" 0))
  (run-line model "/execs")
  (def d (dialog/current model))
  (check (= "Exec 1" (d :title)))
  (check (deep= @["tick 1"] (labels model)))
  (check (string/find "running · 1 line" (d :context)) (d :context))
  (fold model (frame-of 1 "running" "tick 2\n" 7))
  ((d :on-tick) model d)
  (check (deep= @["tick 1" "tick 2"] (labels model)) "the view follows the output live")
  (frame/update model (msg/key "x" :mod msg/mod-ctrl))
  (def cmd (get (last sent) "command"))
  (check (and cmd (= "interrupt_exec" (cmd "type")) (= 1 (cmd "exec_id")) (= "s-home" (cmd "session_id"))) "Ctrl+X asks the gateway")
  (fold model (frame-of 1 "exited" "" 14 {"exit_code" 1 "error" "boom"}))
  ((d :on-tick) model d)
  (check (= " failed " (d :context)) "once ended, how it ended")
  (check (= "error: boom" (last (labels model))) "a failed exec ends on its report")
  (check (nil? (d :on-delete)) "the interrupt gesture is gone")
  (press model :escape)
  (fold model (frame-of 2 "running" "busy\n" 0))
  (run-line model "/execs")
  (check (= "Execs (2)" ((dialog/current model) :title)) "more than one: a picker")
  (check (deep= @["(work 2)" "(work 1)"] (labels model)) "running ones on top")
  (check (string/find "exec 1 · failed" ((last ((dialog/current model) :rows)) :detail)))
  (press model :enter)
  (check (= "Exec 2" ((dialog/current model) :title)) "Enter opens one")
  (check (find |(deep= ["esc" "back"] $) ((dialog/current model) :footer-hints)) "its footer says Esc goes back")
  (press model :escape)
  (check (= "Execs (2)" ((dialog/current model) :title)) "Esc comes back to the list")
  (press model :down)
  (press model :enter)
  (press model :escape)
  (check (= 1 (dialog/picker-highlighted-value (dialog/current model))) "on the row it opened")
  (press model :escape)
  (check (nil? (dialog/current model)) "and Esc there closes")
  # An exec that ends while the list is open reads so at the next tick.
  (run-line model "/execs")
  (def l (dialog/current model))
  (fold model (frame-of 2 "exited" "" 5 {"exit_code" 0}))
  ((l :on-tick) model l)
  (check (not (find |(string/find "running" ($ :detail)) (l :rows))) (string/format "%j" (map |($ :detail) (l :rows))))
  (press model :escape))

(deftest "the status line counts an eval while it runs"
  (def model (frame-model))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "▸ 0 execs" (screen)) "none yet")
  (fold model (frame-of 12 "running" "tick\n" 0))
  (check (string/find "▸ 1 exec " (screen)) "one running, at once")
  (fold model (frame-of 12 "exited" "" 5 {"exit_code" 0}))
  (check (string/find "▸ 0 execs" (screen)) "none once it ended"))

(deftest "/execs: an exec that printed nothing shows what its call answered"
  (def model (frame-model))
  (def card @{:kind :tool-call :tool-call-id "call-11" :tool-name "eval" :text "a.txt\nb.txt\n" :text-rev 1 :tool-status "success"})
  (array/push (get-in model [:state :tail-rows]) card)
  (fold model (frame-of 11 "exited" "" 0 {"exit_code" 0}))
  (run-line model "/execs")
  (check (= "Exec 11" ((dialog/current model) :title)))
  (check (deep= @["a.txt" "b.txt"] (labels model)) "the result, not (no output yet)")
  (press model :escape))

(deftest "/execs: an ended exec whose call answered an empty string says it wrote nothing"
  (def model (frame-model))
  (def card @{:kind :tool-call :tool-call-id "call-13" :tool-name "eval" :text "\"\"" :text-rev 1 :tool-status "success"})
  (array/push (get-in model [:state :tail-rows]) card)
  (fold model (frame-of 13 "exited" "" 0 {"exit_code" 0}))
  (run-line model "/execs")
  (check (deep= @["(no output)"] (labels model)) (string/format "%j" (labels model)))
  (press model :escape))

# ------------------------------------------------------------ e2e

(def driver-tail ``
res = {}
res['footer'] = wait_for('sessions', 40)
os.write(fd, b'\x0f')
pump(0.3)
os.write(fd, b'go')
pump(0.3)
os.write(fd, b'\r')
res['band'] = wait_for('tick', 30)
os.write(fd, b'/execs')
pump(0.5)
os.write(fd, b'\r')
res['view'] = wait_for('Exec 1', 15) and wait_for('running', 5)
res['after_execs'] = scr.text()
os.write(fd, b'\x18')
res['stopped'] = wait_for('stopped', 20)
res['screen1'] = scr.text()
os.write(fd, b'\x1b')
pump(0.5)
os.write(fd, b'/gc\r')
res['gc'] = wait_for('Show the counters', 10)
os.write(fd, b'\r')
res['gc_show'] = wait_for('ui spans', 10)
pump(0.5)
os.write(fd, b'/context\r')
res['context'] = wait_for('standing prompt', 15)
res['screen'] = scr.text()
os.write(fd, b'\x1b')
pump(0.3)
os.write(fd, b'\x11')
pump(3)
done = False
for _ in range(50):
    p, status = os.waitpid(pid, os.WNOHANG)
    if p: done = True; break
    time.sleep(0.1)
if not done: os.kill(pid, 9)
res['exited'] = done
print(json.dumps(res))
``)

(deftest "e2e: a backgrounded eval on the band, /execs live, Ctrl+X stops it, /gc and /context"
  (cond
    (not-on-windows "the pseudo-terminal end to end"
                    "python3's pty module drives a POSIX pseudo-terminal; Windows' console is ConPTY, which it cannot drive")
    nil
    (not (util/which "python3"))
    (check false "python3 drives the pseudo-terminal")
    (let [tui-home (util/path-join home-dir "pty")
          _ (util/mkdirp tui-home)
          mk (mock/start @[{:tools [{:name "eval" :input {"form" "(for i 1 1000 (print \"tick \" i) (flush) (ev/sleep 0.2))"
                                                          "yield_time_ms" 300}}]}
                           {:text "it runs on"} {:text "it stopped"}])
          script (util/path-join home-dir "drive.py")
          src (slurp "test/test-tui.janet")
          start (string/find "import pty" src)
          stop (string/find "res = {}" src)]
      (mock-config tui-home (mk :url))
      (spit script (string (string/slice src start stop) driver-tail))
      (def r (util/run ["python3" script ;(bin)]
                       :env (merge (os/environ) {"NODECODE_HOME" tui-home "NODECODE_MODELS_CATALOG_URL" ""
                                                 "TERM" "xterm-256color" "NODECODE_LINE_SHELL" "0"})))
      (def res (try (json/decode (last (filter |(string/has-prefix? "{" $) (util/lines (r :out))))) ([_] nil)))
      (unless res (eprint (r :out) (r :err)))
      (check (and res (res "footer")) "the frame paints")
      (check (and res (res "band")) "the running eval's output shows on its card")
      (check (and res (res "view")) "/execs opens the exec, running")
      (check (and res (res "stopped")) "Ctrl+X stops it")
      (check (and res (res "gc_show")) "/gc shows the counters")
      (check (and res (res "context")) "/context shows the parts")
      (check (and res (res "exited")) "ctrl+q leaves")
      (when (and res (not (and (res "stopped") (res "context")))) (eprint (res "after_execs") "\n----\n" (res "screen1") "\n----\n" (res "screen")))
      (try (os/execute [;(bin) "gateway" "stop"] :pe (merge (os/environ) {"NODECODE_HOME" tui-home})) ([_] nil))
      ((mk :close)))))

# ------------------------------------------------------------ /export

(deftest "/context's header: the occupancy, the gauge with the eviction tick, the room, the cache"
  (def model (frame-model 80 24))
  (put (model :state) :session-usage @{:input 4000 :cached 36000 :cost-known true :cost 0.4213})
  (def data @{"total" 40000 "window" 100000 "estimated" false "trigger_ratio" 0.85
              "summary" "mock m1 · listed window · evicts at 85% (85k), down to 50%" "summary_tone" "muted"})
  (def rows (map |(string/join (map (fn [s] (s :text)) $)) (home/context-summary-rows model data)))
  (check (= "40k / 100k tokens · 40.0% used" (rows 0)) (rows 0))
  (check (string/has-prefix? (string (string/repeat "━" 22) "─") (rows 1)) (rows 1))
  (check (= 1 (length (string/find-all "┃" (rows 1)))) "one tick, at the eviction line")
  (check (= 56 (theme/text-display-width (rows 1))) "56 columns at most")
  (check (string/has-suffix? " · 45k to go" (rows 2)) (rows 2))
  (check (= "cache hit 90.0% · read 36k · fresh 4k · $0.42 this session" (rows 3)) (rows 3))
  (put data "total" 90000)
  (def past (home/context-summary-rows model data))
  (check (not (string/find "to go" (string/join (map |($ :text) (past 2))))) "past the line: no room to go")
  (check (= :danger ((first (past 1)) :tone)) "and the gauge in danger")
  (put data "window" nil)
  (def unknown (map |(string/join (map (fn [s] (s :text)) $)) (home/context-summary-rows model data)))
  (check (= "90k tokens · window unknown" (unknown 0)) "no window: no gauge")
  (check (= 3 (length unknown)) "the count, the summary, the bill")
  (put data "rounds" 14) (put data "evictions" 2)
  (check (= "2 evictions over 14 rounds · /context time traces them"
            (string/join (map |($ :text) (last (home/context-summary-rows model data)))))
         "the evictions so far")
  (put model :target @{"provider" "anthropic" "model" "opus" "effort" "high"})
  (put data "window" 200000)
  (def head (home/context-summary-rows model data))
  (check (= "Model anthropic/opus · thinking high · 200k window" (string/join (map |($ :text) (head 0))))
         "the model line leads, prime's, once the target is known")
  (put model :target @{"provider" "anthropic" "model" "opus" "effort" "off"})
  (check (= "Model anthropic/opus · 200k window" (string/join (map |($ :text) ((home/context-summary-rows model data) 0))))
         "thinking off: no thinking part")
  (put model :target @{"provider" "mock" "model" "m1"})
  (put data "window" nil)
  (check (= "Model mock/m1" (string/join (map |($ :text) ((home/context-summary-rows model data) 0))))
         "each part only when known"))

(deftest "/export: the session as Markdown, in a file where this shell runs"
  (check (slash/find-builtin "export") "offered")
  (check (= (util/path-join (os/cwd) "s.md") (commands/markdown-export-path "" "s.md")) "here by default")
  (check (= (util/path-join home-dir "out/s.md") (commands/markdown-export-path "~/out/" "s.md")) "a folder, ~/ the home's")
  (check (= (util/path-join home-dir "x.md") (commands/markdown-export-path (util/path-join home-dir "x.md") "s.md")) "a file")
  (check (= (util/path-join home-dir "notes.md") (commands/markdown-export-path (util/path-join home-dir "notes") "s.md")) "a bare name is Markdown")
  (check (= (util/path-join home-dir "x.md") (commands/markdown-export-path (string home-dir "/out/../x.md") "s.md")) "said without its ..")
  (def asked @[])
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (def buf @"")
                              (while (and (not (string/find "\r\n\r\n" buf)) (net/read conn 4096 buf)))
                              (array/push asked (first (string/split "\r\n" buf)))
                              (def body "# the session\n")
                              (net/write conn (string "HTTP/1.1 200 OK\r\nContent-Type: text/markdown\r\n"
                                                      "Content-Disposition: attachment; filename=\"s-home.md\"\r\n"
                                                      "Content-Length: " (length body) "\r\nConnection: close\r\n\r\n" body))))))
  (def port (in (net/localname server) 1))
  (def model (frame-model))
  (run-line model "/export")
  (check (= "Nothing to export yet: the session has no prompt" (status-said model)) "an empty session")
  (put model :dialog nil)
  (put (model :client) :port port)
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def out (util/path-join home-dir "exports/"))
  (run-line model (string "/export " out))
  (check (= "GET /api/gateway/sessions/s-home/export?format=markdown HTTP/1.1" (last asked)) (string/format "%j" asked))
  (check (= (commands/export-notice model (string out "s-home.md")) (status-said model)) (status-said model))
  (check (string/has-suffix? "/exports/s-home.md" (status-said model)) "its file's name whole")
  (check (= "# the session\n" (util/slurp-or (string out "s-home.md"))) "the file the gateway named")
  # Somewhere else: its field's Esc goes back to the two choices.
  (run-line model "/export")
  (def choices (dialog/current model))
  (press model :down) (press model :enter)
  (check (= "Path" ((dialog/current model) :input-label)) "the path field")
  (check (string/find "esc back" ((dialog/current model) :hint)))
  (press model :escape)
  (check (= choices (dialog/current model)) "Esc: back on the choices")
  (press model :escape)
  (:close server))


(deftest "/profile: a home that is a git checkout offers Pull its distribution"
  (def plain (util/path-join home-dir "plain-home"))
  (def dist (util/path-join home-dir "dist-home"))
  (util/mkdirp plain)
  (util/mkdirp (util/path-join dist ".git"))
  (defn labels-of [r] (map first (home/profile-actions r)))
  (check (not (index-of "Pull its distribution" (labels-of @{:name "p" :home plain}))) "a plain home: none")
  (check (index-of "Pull its distribution" (labels-of @{:name "d" :home dist})) "a checkout: offered")
  (check (= :install (last (last home/roster-acts))) "the roster's Install a distribution"))

(deftest "/context with a part by no name keeps the line and says how to list them"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] @{"text" "context: no part by that name; /context alone shows them all"}})
  (def model (frame-model))
  (run-line model "/context x")
  (check (= "/context x" (string/trim (editor/value (model :editor)))) (editor/value (model :editor)))
  (check (= "No part named “x”: /context alone lists them" (status-said model)) (status-said model)))

(deftest "/context's meter fills a cell at any use, as the footer's does"
  (def model (frame-model))
  (def rows (home/context-summary-rows model (merge context-data {"total" 3000 "window" 1000000})))
  (def gauge (find |(some (fn [sg] (string/find "─" (sg :text))) $) rows))
  (check (and gauge (some |(string/find "━" ($ :text)) gauge)) "a used cell shows at 0.3%"))

(deftest "/gateway's channels row opens /settings; /evict counts its turns right"
  (stub)
  (def model (frame-model))
  (commands/open-gateway-dialog model)
  (press model :end)
  (press model :enter)
  (check (and (dialog/current model) (string/find "Settings" (string ((dialog/current model) :title))))
         (string "the channels' states: " (get (dialog/current model) :title)))
  (def st (dialog/current model))
  (def on ((st :items) (st :sel)))
  (check (and (indexed? (on :act)) (= :channel ((on :act) 0))) (string "it opens on a channel's row, not " (on :label)))
  (press model :escape) (press model :escape)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/evict"] @{"evicted_turn_count" 1}})
  (run-line model "/evict")
  (press model :enter)
  (check (= "Evicted 1 turn from the context" (status-said model)) (status-said model))
  (set answers @{["POST" "/api/gateway/sessions/s-home/evict"] @{:error "the context holds no turn to drop"}})
  (run-line model "/evict")
  (press model :enter)
  (check (= "The context holds no turn to drop" (status-said model)) (status-said model))
  (set commands/api-call was))

(deftest "/import: the preview answers the reading, so its status goes"
  (def model (frame-model))
  (def was home/admin-call)
  (var later nil)
  (set home/admin-call (fn [model op args then] (set later [then model])))
  (home/import-preview model "claude-code" "Claude Code")
  (check (string/find "reading Claude Code" (status-said model)) "reading, said")
  (def long-path (string "[skills] would import ~/.claude/skills/" (string/repeat "deep/" 30) "SKILL.md"))
  ((later 0) (later 1) (string "[providers] would import 1\n" long-path) false)
  (check (string/find "SKILL.md" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
         "a long preview line wraps whole on screen, never cut")
  (check (= "" (status-said model)) (string "the preview took its place: " (status-said model)))
  (check (= "Import" ((dialog/current model) :title)))
  (press model :escape)
  (set home/admin-call was))

(deftest "/status says ↑↓ scrolls once its rows overflow, and not before"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (var cells "")
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" cells}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (defn footer [model]
    (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def model (frame-model 100 30))
  (commands/open-status-dialog model)
  (check (not (string/find "scroll" (footer model))) "every row shows: no scroll hint")
  (press model :escape)
  (set cells (string/join (seq [i :range [0 40]] (string "cell" i " on")) "\n"))
  (def model (frame-model 100 30))
  (commands/open-status-dialog model)
  (check (string/find "↑↓  scroll" (footer model)) (footer model))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin))

(deftest "/rename past 64 characters cuts at a word and says so"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model))
  (run-line model "/rename A plain ascii session title that keeps going and going well past the edge")
  (def sent (get-in (last calls) [2 "title"]))
  (check (= "A plain ascii session title that keeps going and going well past" sent) sent)
  (check (string/find "cut to 64 characters" (status-said model)) (status-said model))
  (check (<= (text/display-width (status-said model)) (composer/status-width model)) (string "on one status row: " (status-said model)))
  (run-line model "/rename Short one")
  (check (= "Named: Short one" (status-said model)) "a title that fits says nothing of a cut")
  (check (deep= ["あいうえ" true] (commands/title-within "あいうえお" 4)) "characters, never bytes")
  (set commands/api-call was))

(deftest "/cancel with no turn running says so in a sentence; with one, it stops it"
  (def model (frame-model))
  (run-line model "/cancel")
  (check (= "No turn is running" (status-said model)) (status-said model))
  (put model :turn-in-flight "t-1")
  (def [_ cmd] (commands/execute-slash-command model "/cancel"))
  (check (function? cmd) "a turn in flight: the stop is sent")
  (check (model :stopping) "and the shell says it is stopping")
  (put model :turn-in-flight nil)
  (put model :stopping nil))

(deftest "a rename's status is cut once, to the room the status row has"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 70 22))
  (run-line model (string "/rename " (string/repeat "ABCDEFGHIJ" 6) "FF"))
  (def said (status-said model))
  (check (string/has-suffix? "…" said) said)
  (check (not (string/find " …" said)) (string "one cut, no second ' …': " said))
  (check (<= (length said) (+ 2 (m/composer-text-width 70))) said)
  (set commands/api-call was))

(deftest "/status lists a cell by name and version, then what it is and its state, in lower case"
  (def rows (commands/cell-status-rows "channel-kit 0.1.0 peripheral LOADED\nnotes 2.0 organ FAILED\n"))
  (check (= "channel-kit 0.1.0" ((rows 0) :label)))
  (check (= "peripheral · loaded" ((rows 0) :detail)) ((rows 0) :detail))
  (check (= :danger ((rows 1) :tone)) "a failed cell stands out"))

(deftest "/backup: a path too long for the row keeps the file's whole name"
  (def text (home/backup-done-text {"folder" "/srv/data/very/deep/folder/of/many/names/backups"
                                    "job" {"text" "nodecode-nchome-20261214-221500.tar.gz · 1.2 MB"}} 50))
  (def path (last (string/split "\n" text)))
  (check (string/has-suffix? "/backups/nodecode-nchome-20261214-221500.tar.gz" path) path)
  (check (string/find "…" path) "the folders before give way")
  (check (<= (length path) 52) path))

(deftest "/context: the gauge follows the panel's width through a resize, never cut"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (def model (frame-model 120 36))
  (run-line model "/context")
  (defn gauge-row []
    (frame/compose-frame model)
    (find |(string/find "┃" $) (map |(string/join (map (fn [sg] (sg :text)) $)) ((dialog/current model) :summary-rows))))
  (def wide (text/display-width (gauge-row)))
  (frame/update model (msg/window-size 50 16))
  (def narrow (gauge-row))
  (check (< (text/display-width narrow) wide) "narrower once the window is")
  (check (<= (text/display-width narrow) (dialog/docked-panel-room 50)) "within the row's room")
  (check (not (string/find "…" narrow)) "never cut")
  (frame/update model (msg/window-size 120 36))
  (check (= wide (text/display-width (gauge-row))) "back to its width")
  (press model :escape))

(deftest "/export's notice: from this folder ./, else ~, cut to one row, the file's name whole"
  (def model (frame-model 60 20))
  (check (= "Exported to ./notes/s.md" (commands/export-notice model (string (os/cwd) "/notes/s.md"))))
  (def long (commands/export-notice model "/srv/a/very/deep/folder/structure/of/many/names/create-hello-py-that-prints-hi.md"))
  (check (string/has-suffix? "/create-hello-py-that-prints-hi.md" long) long)
  (check (<= (text/display-width long) (composer/status-width model)) long))

(finish)
