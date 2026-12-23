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
(import /nodecode/mailbox)
(import /nodecode/tui/composer)
(import /nodecode/ui/text)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/prompt-stash)
(import /nodecode/tui/editor)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/mouse)
(import /nodecode/tui/slash)
(import /nodecode/tui/commands)
(import /nodecode/tui/channel-setup)
(import /nodecode/tui/home-commands :as home)
(import /nodecode/verbs)
(import /nodecode/usage)
(import /nodecode/tui/execs :as tui-execs)
(import /nodecode/tui/gc-report)
(import /nodecode/tui/format)
(import /nodecode/tui/transcript/ingest :as ig)
(import /test/mock)
(import /nodecode/gateway)
(import /nodecode/api)
(import /nodecode/backup)
(import /nodecode/profiles)
(import /nodecode/config)
(import /nodecode/verbs)
(import /nodecode/organism)
(import /nodecode/import/worlds)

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
(defn status-shown "The composer status as painted over an empty composer." [model]
  (def width (+ (length composer/status-lead) (composer/status-width model)))
  (string/join (or (first (composer/composer-status-lines model width)) @[]) "\n"))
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
  (set home/switch-to (fn [model sid] (set switched sid) (prompt-stash/end-move model)))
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
  (array/clear calls)
  (run-line model "/fork")
  (check (= "Nothing to fork yet: this fork is kept once you send a prompt" (status-said model))
         "a fork not yet sent has nothing to fork")
  (check (empty? calls) "and the gateway is not asked")
  # Its first prompt keeps it: from then on it forks as any session.
  (type-string model "keep me")
  (press model :enter)
  (check (nil? (model :standby-fork)) "the first prompt keeps the fork")
  (def kept switched)
  (run-line model "/fork")
  (check (= "A turn is running: Esc stops it, then /fork" (status-said model)) "not before the turn it asks for has begun and ended")
  # (No gateway here answers it.)
  (put model :pending-command-id nil)
  (run-line model "/fork")
  (check (= kept (get (get (last calls) 2) "parent")) (string "and a kept fork forks: " (status-said model) (string/format " %j" (last calls))))
  (set switched kept)
  (put model :standby-fork @{"id" switched "parent_id" "s-home" "message_count" 0})
  (put-in model [:client :session-id] "s-other")
  (check (= 1 (length (commands/with-standby-fork model @[@{"id" "s-home"}]))) "left, it is not shown")
  (put-in model [:client :session-id] "s-home")
  (put model :session-title "Printf demo")
  (run-line model "/fork")
  (check (= "Forked from “Printf demo”: send a prompt to keep it" (status-said model)) "a named one by its name")
  # The switch opens the fork, with no title of its own (the stub here does not).
  (put-in model [:client :session-id] switched)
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
  # A row that lost parts keeps whole ones, unmarked as a list row's
  # dropped parts are (/status), and no part is cut through.
  (check (and (pos? (length summary)) (not (find |(string/find "…" $) summary))) text)
  (check (string/find "evicts at 80% (160k)" text) "where eviction starts stays")
  (check (deep= @["a" " · b"] (map |($ :text) (dialog/fit-summary-segs [{:text "a"} {:text " · b · c"}] 7))) "a part cut off a segment's tail, unmarked")
  (check (deep= @["a"] (map |($ :text) (dialog/fit-summary-segs [{:text "a"} {:text " · b"}] 2))) "a segment of one part goes whole")
  (check (deep= @["learned window · evicts at 85% (850k)"] (map |($ :text) (dialog/fit-summary-segs [{:text "learned window · evicts at 85% (850k), down to 50%"}] 40))) "a part's , clause goes before the part")
  (check (deep= @["abc · de"] (map |($ :text) (dialog/fit-summary-segs [{:text "abc · de"}] 8))) "a row that fits is untouched")
  (press model :escape))

(deftest "/context at 56 and 40 columns: what is left before eviction and the session's cost outlast the other facts"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] @{"text" "context" "context" (merge context-data {"window_line" "learned window · evicts at 85% (170k), down to 50%"})})})
  (each [w h] [[56 18] [40 16]]
    (def model (frame-model w h))
    (put (model :state) :session-usage @{:input 4 :cached 3700 :cost-known true :cost 0.006})
    (run-line model "/context")
    (def text (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (when (= w 56) (check (string/find "to go" text) (string w ": " text)))
    (check (string/find "$0.006 this session" text) (string w ": " text))
    (press model :escape)))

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
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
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
  # The history the title counts, after: never a share of the whole window
  # beside the title's share of the history, which read as growth.
  (check (string/has-suffix? "→ 30k" ((first ((dialog/current model) :rows)) :suffix)) ((first ((dialog/current model) :rows)) :suffix))
  (check (string/find "kept: newest" ((last ((dialog/current model) :rows)) :suffix)) "the newest stays")
  (press model :enter)
  (check (find |(deep= ["POST" "/api/gateway/sessions/s-home/evict" {"through" "t-1"}] $) calls) "Enter evicts through it")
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

(deftest "/context: history with no turns offers no Enter, and Enter there says so in place"
  (stub)
  (def empty-data (merge context-data {"units" @[] "total" 10000
                                       "parts" @[;(array/slice (context-data "parts") 0 2)
                                                 @{"key" "history" "label" "history" "tone" "thought" "tokens" 0 "items" @[]}]}))
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] (case (body "line")
                              "/context" @{"text" "context" "context" empty-data}
                              "/context history" @{"text" "history" "context" empty-data "part" "history"}))})
  (def model (frame-model))
  (run-line model "/context")
  (def d (dialog/current model))
  (dialog/picker-reseat-selection d "history")
  (check (= "history · 0 turns" ((dialog/picker-highlighted-row d) :label)) ((dialog/picker-highlighted-row d) :label))
  (check (not (string/find "enter" ((d :hint-for) d))) ((d :hint-for) d))
  (press model :enter)
  (check (= d (dialog/current model)) "the list stays: no empty view opens")
  (check (= "No turns yet" (status-said model)) (status-said model))
  (dialog/picker-reseat-selection d "tools")
  (check (string/find "enter open" ((d :hint-for) d)) "a part with entries still offers Enter"))

(deftest "/evict: a percent, `through TURN', and what it does not offer"
  (stub)
  (set answers @{["POST" "/api/gateway/sessions/s-home/evict"] @{"evicted_turn_count" 2}})
  (def model (frame-model))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/evict 40%")
  (check (find |(deep= ["POST" "/api/gateway/sessions/s-home/evict" {"percent" 40}] $) calls))
  (run-line model "/evict through t-9")
  (check (find |(deep= ["POST" "/api/gateway/sessions/s-home/evict" {"through" "t-9"}] $) calls))
  (def n (length calls))
  (run-line model "/evict 0")
  (check (= n (length calls)) "0 is no percent")
  (check (string/find "No amount named “0”" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (run-line model "/evict all")
  (check (find |(deep= ["POST" "/api/gateway/sessions/s-home/evict" {"percent" 100}] $) calls) "the dialog's own word")
  (run-line model "/evict")
  (check (index-of "Through a turn you pick" (labels model)) "the dialog offers a turn picked from /context")
  (press model :escape)
  (editor/reset (model :editor))
  (put answers ["POST" "/api/gateway/sessions/s-home/evict"] @{:error "No turn t9 here: the context holds t1 to t3"})
  (run-line model "/evict through t9")
  (check (= "/evict through t9" (string/trim (editor/value (model :editor)))) "a refusal keeps the line to fix")
  (check (string/find "No turn t9 here" (status-said model)) (status-said model)))

(deftest "/evict in a session with no prompt says so before any menu, as /export and /fork do"
  (stub)
  (def model (frame-model))
  (run-line model "/evict")
  (check (nil? (dialog/current model)) "no menu opens")
  (check (= "Nothing to evict yet: the session has no prompt" (status-said model)) (status-said model))
  (run-line model "/evict half")
  (check (= "Nothing to evict yet: the session has no prompt" (status-said model)) "a typed amount too")
  (check (empty? calls) "and the gateway is not asked"))

(deftest "/evict while a turn runs says so in the TUI's words, the line kept, and the gateway is not asked"
  (stub)
  (set answers @{["POST" "/api/gateway/sessions/s-home/evict"] @{:error "a turn is in flight; cancel or await it first"}})
  (def model (frame-model))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (put model :turn-in-flight "t1")
  (run-line model "/evict half")
  (check (= "A turn is running: Esc stops it, then /evict half" (status-said model)) (status-said model))
  (check (= "/evict half" (string/trim (editor/value (model :editor)))) "the line kept to send again")
  (editor/reset (model :editor))
  (run-line model "/evict")
  (check (nil? (dialog/current model)) "no menu opens")
  (check (= "A turn is running: Esc stops it, then /evict" (status-said model)) (status-said model))
  (check (= "/evict" (string/trim (editor/value (model :editor)))) "the bare command is kept too")
  (editor/reset (model :editor))
  (run-line model "/compact")
  (check (= "A turn is running: Esc stops it, then /compact" (status-said model)) (status-said model))
  (check (= "/compact" (string/trim (editor/value (model :editor)))) "by the name it was typed by")
  (check (empty? calls) "the gateway is not asked")
  (put model :turn-in-flight nil))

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
    # A session with a turn: /btw asks over its turns (a fork shows its parent's).
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (run-line model "/btw what did we change?")
  (check (> ((last opts) :seconds) 30) "the call waits past the lane's 30 seconds")
  (def d (dialog/current model))
  (check (= "/btw" (d :title)) "a docked pane titled /btw")
  (check (not (dialog/sheet? d)))
  (check (deep= ["POST" "/api/gateway/btw" {"session_id" "s-home" "question" "what did we change?" "ask" (d :ask) "history" @[]}] (last calls))
         "the organism is asked, no history yet")
  (check (empty? sent) "no prompt went down the lane: no turn starts")
  (check (string/find "› what did we change?" (screen)) "the question shows")
  (check (string/find "thinking…" (screen)) "pending while the call runs")
  (check (not (string/find "follow up" (screen))) "no follow-up is offered yet")
  ((last held) model @{"text" "We renamed **two** files."})
  (check (peg/find ~(* "enter" :s+ "follow up" :s+ "esc" :s+ "close") (screen)) "the footer's keys")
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
  (check (deep= ["POST" "/api/gateway/btw" {"session_id" "s-home" "question" "and why?" "ask" ((dialog/current model) :ask)
                                            "history" @[{"question" "what did we change?" "answer" "We renamed **two** files."}]}]
                (last calls))
         "a follow-up carries the exchange so far")
  (check (string/find "› and why?" (screen)))
  (check (string/find "We renamed two files." (screen)) "the earlier exchange stays in the pane")
  ((last held) model @{:error "no model is configured for side work"})
  (check (string/find "no model is configured" (screen)) "a failure shows in the pane")
  (check (= "and why?" ((dialog/current model) :search)) "its words in the field again")
  (press model :escape)
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc closes")
  (run-line model "/btw")
  (check (= "/btw takes a QUESTION: /btw what did we decide?" (status-said model)) (status-said model))
  (check (= "/btw " (editor/value (model :editor))) "the line stays, to type the question")
  (history/replace-composer-text model "")
  (check (nil? (dialog/current model))))

(deftest "/btw: a follow-up after an answer taller than the pane shows its own answer"
  (stub)
  (def held @[])
  (set home/api-call (fn [model method path body then & _] (array/push calls [method path body]) (array/push held then)))
  (def model (frame-model 100 30))
    # A session with a turn: /btw asks over its turns (a fork shows its parent's).
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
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
    # A session with a turn: /btw asks over its turns (a fork shows its parent's).
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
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

(deftest "/btw: a question wider than the pane wraps under its ›, not cut to one row"
  (stub)
  (def held @[])
  (set home/api-call (fn [model method path body then & _] (array/push calls [method path body]) (array/push held then)))
  (def model (frame-model 40 16))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (defn screen [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (def question "in one sentence of about twenty words, what did the second turn of this session try to do?")
  (run-line model (string "/btw " question))
  ((last held) model @{"text" "It ran sleep 5."})
  (def rows (screen))
  (def at (find-index |(string/find "› in one sentence" $) rows))
  (check at (string/join rows "\n"))
  (def asked (seq [r :in (array/slice rows at) :until (string/find "It ran sleep" r)] (string/trim (string/replace "›" "" r))))
  (check (all |(not (string/find "…" $)) asked) (string/format "%q" asked))
  (check (= question (string/join (filter |(not (empty? $)) asked) " ")) (string/format "the whole question: %q" asked)))

# ------------------------------------------------------------ /doctor, /backup

(deftest "/btw: an answer that came back empty says so rather than nothing"
  (def texts (fn [answer]
               (string/join (seq [r :in (home/btw-rows @[@{"question" "is it blue" "answer" answer}] 60)]
                              (string/join (map |($ :text) (((r :paint) false 60) 0)))) "\n")))
  (check (string/find "The model sent an empty reply: ask again" (texts " \n")) (texts " \n"))
  (check (not (string/find "empty reply" (texts "Yes."))) (texts "Yes.")))

(deftest "/doctor shows the facts, remedies on the problems"
  (stub)
  (set answers @{["POST" "/api/gateway/doctor"]
                 @{"facts" @[@{"label" "default model" "detail" "mock/m1" "tone" "ok"}
                             @{"label" "git" "detail" "missing" "tone" "warn" "remedy" "install git"}]}})
  (def model (frame-model))
  (run-line model "/doctor")
  (def text (string (format/report-text ((answers ["POST" "/api/gateway/doctor"]) "facts"))))
  (check (= "default model  mock/m1\ngit            missing — install git" text) text)
  (check (= "Doctor" (get (dialog/current model) :title)) "the report opens")
  (check (find |(= "missing — install git" ($ :label)) ((dialog/current model) :rows)) "the remedy on the problem's row")
  (press model :escape))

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
  (def saids @[])
  (def routed home/api-call)
  (set home/api-call (fn [model & args] (array/push saids (status-said model)) (routed model ;args)))
  (run-line model "/backup")
  (check (= "Backing up this home…" (first saids)) (string/format "said as the job is asked for: %j" (first saids)))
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
  (check (= "Could not back up this home: a backup is running; one at a time" (status-said model)) (status-said model))
  (put backup/job :state :done)
  (stub))

# ------------------------------------------------------------ /profile

(defn with-home
  "Run F with this shell in a home named `home' deep under the scratch
  home, as a NODECODE_HOME outside the roster is; the scratch home after."
  [f]
  (def was (paths/home))
  (def h (util/path-join was "scratch" "agents" "run" "home"))
  (util/mkdirp h)
  (paths/set-home! h)
  (defer (paths/set-home! was) (f)))

(deftest "/profile: a home's state leads its row and its folder comes last, so a narrow row keeps the state"
  (with-home (fn [] (each w [120 56]
    (def model (frame-model w 20))
    (run-line model "/profile")
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    # The gestures' long labels do not widen the column: the states stay whole at 56.
    (check (string/find "running here · not listed" screen) screen)
    (check (string/find "boots by default" screen) screen)
    (check (not (string/find "·…" screen)) screen)
    (press model :escape)))))

(deftest "/profile: a long home folder is shortened from its middle, its last folder kept"
  (with-home (fn []
    (def model (frame-model 70 20))
    (run-line model "/profile")
    (def line (find |(string/find "running here" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (check (peg/match ~(* (thru "…/") (thru "run/home")) line) line)
    (press model :escape))))

(deftest "/profile: the roster, a new profile, boot by default, export, delete"
  (def model (frame-model))
  (run-line model "/profile")
  # The test's home is outside the roster: it leads, marked current.
  (def here (paths/profile-name))
  (check (deep= @[here "default" "New profile" "New empty profile" "New fork" "Bring a profile in" "Install a distribution"] (labels model)))
  (check (= "running here · not listed" ((first ((dialog/current model) :rows)) :detail)))
  (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
  (type-string model "work") (press model :enter)
  (check (util/dir? (paths/profile-home "work")) "the field makes the home")
  (check (string/find "Created work at" (status-said model)) (status-said model))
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
  (check (= "Exported work to ~/work.tar.gz" (status-said model)) (status-said model))
  # Bring it back in as another profile, from the roster's own row.
  (os/rename (paths/profile-home "work") (string (paths/profile-home "work") "-moved"))
  (press model :escape)
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :import)
  (press model :enter)
  (check (= "Archive" ((dialog/current model) :input-label)))
  (type-string model archive) (press model :enter)
  (check (string/find "Imported work from" (status-said model)) (status-said model))
  (check (string/has-suffix? "; /profile switch work runs it here" (status-said model)) (string "the shell's own verb runs it: " (status-said model)))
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
  (check (= "Deleted lab" (status-said model)))
  (dialog/picker-reseat-selection (dialog/current model) "default")
  (def d-hint (((dialog/current model) :hint-for) (dialog/current model)))
  (check (not (string/find "delete" d-hint)) (string "the default's row offers no Delete: " d-hint))
  (press model :delete)
  (check (string/find "profile: the default profile is" (status-said model)) (status-said model))
  # Enter on a home asks first; yes relaunches this shell there once the loop ends.
  (press model :enter)
  (press model :down) (press model :enter)
  (check (= "Switching to default: this shell comes back in that home" (status-said model)) (status-said model))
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
  (set home/admin-call (fn [model op args then] (array/push ops [op args]) (then model "would land: 2 skills\nsummary: 2 to import · 0 skipped · 0 conflicts · 0 errors" false)))
  (def model (frame-model))
  (run-line model "/import")
  (check (= "A folder…" (last (labels model))))
  (press model :up) (press model :enter)
  (type-string model "/tmp/elsewhere") (press model :enter)
  (check (and (= "import" (get-in ops [0 0])) (= "/tmp/elsewhere" (get-in ops [0 1 0 "source"])) (= false (get-in ops [0 1 1])))
         "the preview reads the folder")
  (check (deep= @["Import" "Not now"] (labels model)))
  (check (= false (dialog/picker-highlighted-value (dialog/current model))) "Not now is where it opens")
  (press model :up)
  (press model :enter)
  (check (and (= "/tmp/elsewhere" (get-in (last ops) [1 0 "source"])) (= true (get-in (last ops) [1 1]))) "Import lands it"))

(deftest "/import's folder field says its refusals under itself, keeps the path, and leaves nothing behind"
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then] (then model "no home at /nonexist/zz" true)))
  (defn screen [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (each [w h] [[100 30] [60 20]]
    (def model (frame-model w h))
    (run-line model "/import")
    (press model :up) (press model :enter)
    (press model :enter)
    (check (= "Folder" ((dialog/current model) :input-label)) "an empty Enter keeps the field open")
    (check (string/find "~/… or /…" (screen model)) (string "said whole at " w ": " (screen model)))
    (check (string/find "esc  back" (screen model)) (string "the footer stays at " w ": " (screen model)))
    (check (= "" (status-said model)) (string "nothing said in the composer: " (status-said model)))
    (press model :escape)
    (check (= :folder (dialog/picker-highlighted-value (dialog/current model))) "Esc puts it away, back on the list")
    (press model :escape)
    (check (not (string/find "Type a folder first" (screen model))) (string "and its words go with it: " (screen model))))
  (def model (frame-model 100 30))
  (run-line model "/import")
  (press model :up) (press model :enter)
  (type-string model "/nonexist/zz") (press model :enter)
  (def d (dialog/current model))
  (check (and d (= "/nonexist/zz" (d :input))) "a wrong folder stays in the field to fix")
  (check (string/find "No agent home at “/nonexist/zz”" (screen model)) (screen model))
  (check (= "" (status-said model)) (status-said model))
  (set home/admin-call was))

(deftest "/import of a folder that holds nothing to bring over offers only Close"
  (def was home/admin-call)
  (def ops @[])
  (set home/admin-call (fn [model op args then] (array/push ops args)
                         (then model "import: /tmp/empty (dry run — nothing written)\nsummary: 0 to import · 0 skipped · 0 conflicts · 0 errors" false)))
  (def model (frame-model))
  (run-line model "/import /tmp/empty")
  (check (deep= @["Close"] (labels model)) (string/format "%j" (labels model)))
  # The title names the path: the row's sentence is whole however long it is.
  (check (= "nothing here to bring over" ((first ((dialog/current model) :rows)) :detail)))
  (press model :enter)
  (check (= 1 (length ops)) "Enter on Close imports nothing")
  (check (nil? (dialog/current model)) "and closes the dialog")
  (set home/admin-call was))

(deftest "/import's preview keeps the report's path on one line, shortened from its middle, its file name whole"
  (def was home/admin-call)
  (def report "/tmp/claude-0/s/277907002467/scratchpad/agents/r19b/home/import/report-2026-12-19T19-23-50.064Z.txt")
  (set home/admin-call (fn [model op args then]
                         (then model (string "import: /etc/hostname (dry run — nothing written)\nsummary: 0 to import · 0 skipped · 0 conflicts · 0 errors\nreport: " report) false)))
  (def model (frame-model 100 30))
  (run-line model "/import /etc/hostname")
  (def said (map |(string ;(map (fn [s] (s :text)) $)) ((dialog/current model) :summary-rows)))
  (def line (find |(string/has-prefix? "report: " $) said))
  (check (and line (string/has-suffix? "/report-2026-12-19T19-23-50.064Z.txt" line) (string/find "…" line)) (string/format "%j" said))
  (check (not (find |(string/has-prefix? "19-23-50" $) said)) "no row starts mid-timestamp")
  (set home/admin-call was))

(deftest "/gc's window opens at a shell's first span, not when the program was built"
  (def built (require "/nodecode/tui/gc-report" :fresh true))
  (check (nil? (get-in built ['stats :ref 0 :since])) "the program holds no time of its build")
  (check (string/find "window 0s" ((get-in built ['report :value]))))
  ((get-in built ['note-span :value]) :work 5 0 false)
  (check (string/find "window 5s" ((get-in built ['report :value]))) ((get-in built ['report :value]))))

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
  (check (= "Collection counters reset: counting the stalls again from now" (gc-report/gc-text "reset")))
  (check (= 0 (gc-report/stats :spans)))
  (def model (frame-model))
  (run-line model "/gc")
  (check (deep= @["Show the counters" "Restart the window"] (labels model)))
  (press model :enter)
  (check (string/find "ui spans" (string/format "%j" (model :composer-status))))
  (run-line model "/gc bogus")
  (check (string/find "No choice named" (status-said model)) (status-said model)))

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

(deftest "/execs: a long command is cut whole, never inside a character"
  (def model (frame-model))
  # "é" takes bytes 78 and 79: a cut at byte 79 would split it.
  (def command (string (string/repeat "a" 78) "é" "bbb"))
  (fold model (frame-of 22 "running" "" 0 {"command" command}))
  (run-line model "/execs")
  (def header (string/join (map |($ :text) (first ((dialog/current model) :summary-rows)))))
  (check (util/utf8? header) "the header stays well-formed UTF-8")
  (check (= (string (string/repeat "a" 78) "…") header) header)
  (press model :escape)
  (fold model (frame-of 22 "exited" "" 0 {"exit_code" 0})))

(deftest "/execs: one opens its view, live; Ctrl+X interrupts; more open a picker"
  (array/clear sent)
  (def model (frame-model))
  (check (= "No exec of this session has run in this window yet" (do (run-line model "/execs") (status-said model))))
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
res['gc'] = wait_for('Show the counters', 20)
pump(0.5)
os.write(fd, b'\r')
res['gc_show'] = wait_for('ui spans', 20)
res['gc_screen'] = scr.text()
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
      (when (and res (not (and (res "stopped") (res "gc_show") (res "context")))) (eprint (res "after_execs") "\n----\n" (res "screen1") "\n----\n" (res "gc_screen") "\n----\n" (res "screen")))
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
  (check (string/has-suffix? " · 45k to go · down to 50%" (rows 2)) (rows 2))
  (check (= "$0.42 this session · cache hit 90.0% · read 36k · fresh 4k" (rows 3)) (rows 3))
  (check (string/find "evicts at 85% (85k) · 45k to go · down to 50%" (rows 2)) "how far off eviction is comes before the rest")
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
  (put data "rounds" 0)
  (check (= "2 evictions"
            (string/join (map |($ :text) (last (home/context-summary-rows model data)))))
         "a fork not yet sent: no 'over 0 rounds', and no pointer to a page with no round on it")
  (put data "rounds" 14)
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


(deftest "/profile switch refused keeps the line, says it as the other verbs do, and knows the home it runs"
  (def model (frame-model 100 30))
  (run-line model "/profile switch nosuch")
  (check (= "No profile named “nosuch”: /profile lists them" (status-said model)) (status-said model))
  (check (= "/profile switch nosuch" (editor/value (model :editor))) (editor/value (model :editor)))
  (history/replace-composer-text model "")
  # The home this shell runs, outside the roster: already running, not "no profile".
  (def here (paths/profile-name))
  (run-line model (string "/profile switch " here))
  (check (= (string "This shell is already running " here) (status-said model)) (status-said model))
  (check (= (string "/profile switch " here) (editor/value (model :editor))) (editor/value (model :editor)))
  (history/replace-composer-text model ""))

(deftest "/profile list opens the roster: this shell's home first, marked, its folder from ~"
  (def model (frame-model 100 30))
  (run-line model "/profile list")
  (def d (dialog/current model))
  (check (and d (= :profiles (d :kind))) "the roster, not a line on the composer's row")
  (check (deep= @[(paths/profile-name) "default"] (array/slice (labels model) 0 2)) (string/format "%j" (labels model)))
  (check (= "*" ((first (d :rows)) :mark)) "this shell's home marked")
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "~/.nodecode" screen) screen)
  (press model :escape))

(deftest "/profile help lists the verbs as a titled list, each beside what it does; Enter says one verb's help"
  (def model (frame-model 100 30))
  (run-line model "/profile help")
  (def d (dialog/current model))
  (check (= "/profile help" (d :title)) (d :title))
  (check (index-of "export NAME PATH" (labels model)) (string/format "%j" (labels model)))
  (check (= "run NAME here, now: this shell comes back in that home"
            ((find |(= "switch" ($ :value)) (d :rows)) :detail)))
  # One row per verb, never a wrapped line starting at column 0.
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (not (string/find "\n      credentials" screen)) screen)
  # Enter on a verb, short or long, opens its help in a dialog; Esc goes back to the list.
  (each verb ["delete" "create"]
    (dialog/picker-reseat-selection d verb)
    (press model :enter)
    (def h (dialog/current model))
    (check (= (string "/profile help " verb) (h :title)) (h :title))
    (check (string/has-prefix? (string "Usage: /profile " verb " NAME") (first (labels model))) (string/format "%j" (labels model)))
    (check (= "" (status-said model)) (status-said model))
    (press model :escape)
    (check (= "/profile help" ((dialog/current model) :title)) "Esc goes back to the verb list")
    (check (= verb (dialog/picker-highlighted-value (dialog/current model))) "on the verb's row"))
  (def delete-help (string/join (do (dialog/picker-reseat-selection d "delete") (press model :enter) (labels model)) " "))
  (check (not (string/find "terminal" delete-help)) delete-help)
  (press model :escape) (press model :escape)
  # Typed, either way, it opens the same dialog, its quotes the TUI's.
  (each line ["/profile help create" "/profile create --help"]
    (run-line model line)
    (check (= "/profile help create" ((dialog/current model) :title)) line)
    (check (string/has-prefix? "Usage: /profile create NAME" (first (labels model))) (first (labels model)))
    (press model :escape)
    (check (nil? (dialog/current model)) "Esc closes it"))
  (run-line model "/profile help switch")
  (def switch-help (string/join (labels model) " "))
  (check (and (string/find "“-p NAME”" switch-help) (not (string/find "`" switch-help))) switch-help)
  (press model :escape))

(deftest "/profile help at 60 columns: the verbs' column leaves their descriptions room"
  (def model (frame-model 60 24))
  (run-line model "/profile help")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def line (find |(string/find "use NAME" $) rows))
  (check (and line (string/find "boot NAME when a launch" line)) (string/join rows "\n"))
  (press model :escape))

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
  (set answers @{["POST" "/api/gateway/slash"] @{"text" "context: no part by that name; it takes prompt, tools, history or time"}})
  (def model (frame-model))
  (run-line model "/context x")
  (check (= "/context x" (string/trim (editor/value (model :editor)))) (editor/value (model :editor)))
  (check (= "No part named “x”: /context takes prompt, tools, history or time" (status-said model)) (status-said model)))

(deftest "/context's meter fills a cell at any use, as the footer's does"
  (def model (frame-model))
  (def rows (home/context-summary-rows model (merge context-data {"total" 3000 "window" 1000000})))
  (def gauge (find |(some (fn [sg] (string/find "─" (sg :text))) $) rows))
  (check (and gauge (some |(string/find "━" ($ :text)) gauge)) "a used cell shows at 0.3%"))

(deftest "/gateway's channels row opens /settings; /evict counts its turns right"
  (stub)
  (def model (frame-model))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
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
  (check (= "Reading Claude Code…" (status-said model)) (status-said model))
  (def long-path (string "[skills] would import ~/.claude/skills/" (string/repeat "deep/" 30) "SKILL.md"))
  ((later 0) (later 1) (string "[providers] would import 1\n" long-path "\nsummary: 2 to import · 0 skipped · 0 conflicts · 0 errors") false)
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
  (def api commands/api-call)
  (set commands/api-call (fn [model method path body then] (then model @{})))
  (defn footer [model]
    (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def model (frame-model 100 30))
  (commands/open-status-dialog model)
  (check (not (string/find "scroll" (footer model))) "every row shows: no scroll hint")
  (check (not (string/find "navigate" (footer model))) "nor a walk: a report lifts no row")
  (def still (footer model))
  (press model :down)
  (check (= still (footer model)) "every row showing, Down moves nothing")
  (press model :escape)
  (set cells (string/join (seq [i :range [0 40]] (string "cell" i " on")) "\n"))
  (def model (frame-model 100 30))
  (commands/open-status-dialog model)
  (check (string/find "↑↓  scroll" (footer model)) (footer model))
  # The rows take nothing: each arrow moves the view a row.
  (check (not (string/find "cell39" (footer model))) "the last cell is below the view")
  (check (string/find "Runtime" (footer model)) "the top shows")
  (press model :down)
  (check (not (string/find "    Runtime  " (footer model))) (string "one Down scrolls a row: " (footer model)))
  (for i 0 60 (press model :down))
  (check (string/find "cell39" (footer model)) "Down reaches the last row")
  (for i 0 80 (press model :up))
  (check (string/find "Runtime" (footer model)) "Up comes back to the top")
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/status's Today says each figure once: the rows, and a sentence only for what they lack"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" ""}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call
       (fn [model method path body then]
         (then model (if (string/find "usage" path)
                       @{"range" "today" "totals" @{"cost_usd" 0.006 "calls" 2 "sessions" 1 "turns" 1 "failed_turns" 0
                                                    "cached_share" 0.959 "saved_usd" 0.006}
                         "side_calls" @{"calls" 1 "cost_usd" 0.002}}
                       @{}))))
  (def model (frame-model 100 40))
  (commands/open-status-dialog model)
  (def labels (map |($ :label) (dialog/picker-visible-rows (dialog/current model))))
  (each gone ["Today, $0.006 across 1 session." "2 model calls." "0 of 1 turn failed."]
    (check (not (index-of gone labels)) (string/format "%s is said by the rows: %j" gone labels)))
  (each kept ["Spend" "Model calls" "Failed turns" "1 call was side work (a /btw answer, a session's title, a note or a cache refresh), $0.002."
              "Reusing the prompt from cache saved about $0.006."]
    (check (index-of kept labels) (string/format "%s: %j" kept labels)))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/rename past 64 characters cuts at a word and says so"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model))
  (run-line model "/rename A plain ascii session title that keeps going and going well past the edge")
  (def sent (get-in (last calls) [2 "title"]))
  (check (= "A plain ascii session title that keeps going and going well past" sent) sent)
  (check (string/find "cut at a word (64-character limit)" (status-said model)) (status-said model))
  (check (= (string "Named: " sent " · cut at a word (64-character limit)") (status-said model)) (string "the name whole: " (status-said model)))
  (run-line model "/rename Short one")
  (check (= "Named: Short one" (status-said model)) "a title that fits says nothing of a cut")
  (check (deep= ["あいうえ" :chars] (util/clip-words "あいうえお" 4)) "characters, never bytes")
  # F2's field names it the same way: cut at a word, and said so.
  (commands/rename-session model "s-home" "")
  (type-string model "A plain ascii session title that keeps going and going well past the edge")
  (press model :enter)
  (check (= "A plain ascii session title that keeps going and going well past" (get-in (last calls) [2 "title"])) (get-in (last calls) [2 "title"]))
  (check (string/find "cut at a word (64-character limit)" (status-said model)) (status-said model))
  (set commands/api-call was))

(deftest "/rename \"name with a quote never closed is refused as /import refuses it, the line kept, no stray quote named"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model))
  (run-line model "/rename \"unterminated name")
  (check (empty? calls) "the gateway is not asked")
  (check (= "/rename: the quote before “unterminated name” is never closed: close it after the name" (status-said model)) (status-said model))
  (check (= "/rename \"unterminated name" (string/trim (editor/value (model :editor)))) "the line kept to fix")
  (editor/reset (model :editor))
  (run-line model "/rename \"Closed name\"")
  (check (= "Closed name" (get-in (last calls) [2 "title"])) "a pair of quotes still goes")
  (run-line model "/rename Bob's work")
  (check (= "Bob's work" (get-in (last calls) [2 "title"])) "a quote inside the name is part of it")
  (set commands/api-call was))

(deftest "a long rename's status keeps the name's start, cut at a word, and at 60 columns says the name and its cut whole over two rows"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def long "/rename A very long session name that goes well beyond the sixty four character limit for sure")
  (each w [100 60]
    (def model (frame-model w 20))
    (run-line model long)
    (def saved (get-in (last calls) [2 "title"]))
    (def said (status-said model))
    (def name (string/slice said (length "Named: ") (or (string/find " · " said) (length said))))
    (check (string/find "cut at a word (64-character limit)" said) (string w ": the cut is said: " said))
    # The line fits two rows: it wraps, the name whole at either width, not
    # cut to a few words (a wider window never shows less of it).
    (check (= name saved) (string w ": the name whole: " said))
    (check (string/find "sixty four" (status-shown model)) (string "every word painted: " (status-shown model)))
    (check (string/find "limit)" (status-shown model)) (status-shown model)))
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

(deftest "/cancel -h or with words is its usage or a refusal, and the running turn goes on"
  (def model (frame-model))
  (put model :turn-in-flight "t-1")
  (each line ["/cancel -h" "/cancel help" "/CANCEL everything now"]
    (editor/reset (model :editor))
    (def [_ cmd] (commands/execute-slash-command model line))
    (check (nil? cmd) (string line ": no stop is sent"))
    (check (not (model :stopping)) (string line ": the turn is not stopping"))
    (check (= (if (slash/help-word? (string/slice line 8)) "/cancel " line) (editor/value (model :editor)))
           (string line ": the line stays to fix, a help word's as the command to type on")))
  (commands/execute-slash-command model "/cancel -h")
  (check (string/has-prefix? "Usage: /cancel · Stop the running turn" (status-said model)) (status-said model))
  (commands/execute-slash-command model "/cancel now")
  (check (= "/cancel takes no argument; /cancel alone stops the running turn" (status-said model)) (status-said model))
  (check (= "cancel" ((first (slash/suggestions "/can")) :name)) "the slash menu offers it")
  (put model :turn-in-flight nil))

(deftest "a rename's status that fits two rows says the name whole, cut nowhere"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 70 22))
  (run-line model (string "/rename " (string/repeat "ABCDEFGHIJ" 6) "FF"))
  (def said (status-said model))
  (check (= (string "Named: " (string/repeat "ABCDEFGHIJ" 6) "FF") said) said)
  (check (not (string/find "…" (status-shown model))) (string "no cut: " (status-shown model)))
  (set commands/api-call was))

(deftest "/status lists a cell by name, then its state, its version and what it is, in lower case"
  (def rows (commands/cell-status-rows "channel-kit 0.1.0 peripheral LOADED\nnotes 2.0 organ FAILED\n"))
  (check (= "channel-kit" ((rows 0) :label)) ((rows 0) :label))
  (check (= "loaded · 0.1.0 · peripheral" ((rows 0) :detail)) ((rows 0) :detail))
  (check (= :danger ((rows 1) :tone)) "a failed cell stands out"))

(var- status-api nil)
(defn- status-screen [w h cells &named default session]
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "0.9.1-janet.468" "pid" 25543 "cells" cells}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (def api commands/api-call)
  (unless (= api status-api) (set commands/api-call (fn [model method path body then] (then model @{}))))
  (def model (frame-model w h))
  # The configured default, and the session's own (its pin's) over it.
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" (or default "claude-sonnet-x")})
  (config/invalidate)
  (put model :target @{"provider" "anthropic" "model" (or session default "claude-sonnet-x")})
  (commands/open-status-dialog model)
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api)
  screen)

(deftest "/status puts a cell that failed under Needs a look, with its whole reason"
  (def screen (status-screen 120 36 "channel-kit 0.1.0 peripheral LOADED\ncron 2.0.0 peripheral FAILED: cell.janet: unknown symbol foo-bar\n"))
  (check (string/find "Needs a look" screen) screen)
  (check (string/find "cron failed: cell.janet: unknown symbol foo-bar" screen) screen)
  (check (string/find "failed · 2.0.0 · peripheral" screen) screen)
  (check (not (string/find "· symbol ·" screen)) "the reason is not split into words"))

(deftest "/status at 40 columns keeps each fact's value, cut inside it, not dropped"
  (def screen (status-screen 40 24 "channel-kit 0.1.0 peripheral LOADED\nchannel-telegram 0.1.0 peripheral LOADED\ncron 2.0.0 peripheral FAILED: bad\n"))
  (check (peg/find '(* "Version" :s+ "0.9.1") screen) screen)
  (check (peg/find '(* "Default model" :s+ "claude") screen) screen)
  (check (peg/find '(* "channel-kit" :s+ "loaded") screen) screen))

(deftest "/status at 30 columns cuts the labels before it drops a fact's value"
  (def screen (status-screen 30 24 "channel-kit 0.1.0 peripheral LOADED\n"))
  (check (peg/find '(* "Version" :s+ "0.9.1") screen) screen)
  (check (peg/find '(* "Defaul" (? "t") (? "…") :s+ "claude") screen) screen))

(deftest "/backup: a path too long for the row is said whole, wrapped between its folders"
  (def folder "/srv/data/very/deep/folder/of/many/names/backups")
  (def name "nodecode-nchome-20261214-221500.tar.gz")
  (def path (string folder "/" name))
  (def was home/api-call)
  (set home/api-call (fn [model method p body then]
                       (then model (if (= method "POST") @{}
                                     @{"folder" folder "job" @{"state" "done" "text" (string name " · 1.2 MB")}}))))
  (def model (frame-model 60 24))
  (run-line model "/backup")
  (check (= path (last (string/split "\n" (status-said model)))) (status-said model))
  (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
  (def at (find-index |(string/find "Backed up" $) rows))
  (check at (string/join rows "\n"))
  (def said (string/join (array/slice rows at (+ at 5)) ""))
  (check (string/find path said) (string "the whole path is on screen: " (string/join rows "\n")))
  (check (not (string/find "…" said)) said)
  (set home/api-call was))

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

(deftest "/export's notice: from the session's folder ./, else ~, the path whole"
  (def model (frame-model 60 20))
  (check (= "Exported to ./notes/s.md" (commands/export-notice model (string (os/cwd) "/notes/s.md"))))
  (def long (commands/export-notice model "/srv/a/very/deep/folder/structure/of/many/names/create-hello-py-that-prints-hi.md"))
  (check (= "Exported to /srv/a/very/deep/folder/structure/of/many/names/create-hello-py-that-prints-hi.md" long) long)
  (check (= "Exported to ./notes/s.md" (do (put model :session-cwd "/srv/w") (commands/export-notice model "/srv/w/notes/s.md")))
         "./ is the session's folder"))

(deftest "/export that cannot write says why in words, its place once"
  (def dir (string (os/cwd) "/build/export-refusal-" (os/getpid)))
  (util/mkdirp dir)
  (spit (string dir "/beta.md") "x")
  (defn try-write [p] (try (do (spit p "y") nil) ([e] (commands/export-write-refusal p e))))
  (def under-file (try-write (string dir "/beta.md/sub.md")))
  (check (and (string/has-suffix? "beta.md is a file, not a folder" under-file) (not (string/find "mode wb" under-file))
              (= 1 (length (string/find-all "beta.md" under-file))))
         under-file)
  (def a-folder (try-write dir))
  (check (string/find "is a folder" a-folder) a-folder)
  (os/rm (string dir "/beta.md")) (os/rmdir dir))

(deftest "/think and /evict refusals read as sentences: the word named, the server's words capitalized"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (= method "GET") @{"efforts" @["low" "medium" "high"]} @{}))))
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/think bogus")
  (check (= "No effort named “bogus”: /think takes default, low, medium or high; /think alone opens the list" (status-said model))
         (status-said model))
  (check (= "/think bogus" (editor/value (model :editor))) "the line kept")
  (history/replace-composer-text model "")
  (set commands/api-call was)
  (stub)
  (put answers ["POST" (string "/api/gateway/sessions/" (m/session-id model) "/evict")] @{:error "the context holds no turn to drop"})
  (run-line model "/evict half")
  (check (= "The context holds no turn to drop" (status-said model)) (status-said model))
  (check (= "/evict half" (editor/value (model :editor))))
  (history/replace-composer-text model "")
  (put answers ["POST" (string "/api/gateway/sessions/" (m/session-id model) "/evict")] nil))

(deftest "an alias refused in a later callback goes back as typed: /effort, /compact"
  # The answers come after the handler returned, as the gateway's do.
  (def held @[])
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (array/push held [then method])))
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/effort bogus")
  (def [then] (array/pop held))
  (then model @{"efforts" @["low" "high"]})
  (check (string/has-prefix? "No effort named “bogus”" (status-said model)) (status-said model))
  (check (= "/effort bogus" (editor/value (model :editor))) (editor/value (model :editor)))
  (history/replace-composer-text model "")
  (set commands/api-call was)
  (def home-was home/api-call)
  (set home/api-call (fn [model method path body then & _] (array/push held then)))
  (run-line model "/compact half")
  ((array/pop held) model @{:error "the context holds no turn to drop"})
  (check (= "The context holds no turn to drop" (status-said model)) (status-said model))
  (check (= "/compact half" (editor/value (model :editor))) (editor/value (model :editor)))
  (history/replace-composer-text model "")
  (set home/api-call home-was))

(deftest "/context left open reads its figures again when the turn ends"
  (stub)
  (def later (merge context-data {"total" 100000}))
  (var now context-data)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" now})})
  (def model (frame-model))
  (run-line model "/context")
  (def d (dialog/current model))
  (press model :down)
  (set now later)
  (put model :turn-in-flight true)
  (frame/fold-event model @{"type" "turn.completed" "payload" @{} "metadata" @{"turn_id" "t1" "occurred_at" "2026-12-11T00:00:00Z"}})
  (check (= d (dialog/current model)) "still open")
  (check (= "100k / 200k tokens · 50.0% used" (string/join (map |($ :text) (first (d :summary-rows))))) "with the figures the turn left")
  (check (= 1 (d :selection)) "on the row it was on"))

(deftest "/context on a 40x12 window keeps rows of its list under the figures"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (def model (frame-model))
  (frame/update model (msg/window-size 40 12))
  (put model :target @{"provider" "anthropic" "model" "claude-sonnet" "effort" "medium"})
  (put-in model [:state :session-usage] @{:input 50 :cached 2000 :cost-known true :cost 0.01})
  (run-line model "/context")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "standing" $) rows) (string "a part shows: " (string/join rows "\n")))
  (check (find |(string/find "50k / 200k" $) rows) "the occupancy still leads"))

(deftest "/context at 60x20: the panel takes the live bar's row while no turn runs, and lists every part"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (def model (frame-model 60 20))
  (def at "2026-01-01T10:00:00.000Z")
  (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "first ask"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" (string/join (map |(string "Line " $ " of a long answer.") (range 40)) "\n\n")}} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (run-line model "/context")
  (def dialog (dialog/current model))
  (def [_ idle-reach] (dialog/docked-dialog-heights model dialog))
  (put model :turn-in-flight true)
  (def [_ busy-reach] (dialog/docked-dialog-heights model dialog))
  (put model :turn-in-flight nil)
  (check (= idle-reach (inc busy-reach)) (string idle-reach " vs " busy-reach))
  (def text (string/join (map string (frame/compose-frame model)) "\n"))
  (check (string/find "history" text) text)
  (check (string/find "free" text) text)
  (press model :escape))

(deftest "/context at 60x20 in a session with its cache line lists every row, over time the last"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] @{"text" "context" "context" (merge context-data {"window_line" "default window · evicts at 80% (160k)"})})})
  (def model (frame-model 60 20))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "high"})
  (def at "2026-01-01T10:00:00.000Z")
  (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "first ask"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" "an answer"}} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (put-in model [:state :session-usage] @{:cached 6100 :input 12 :cost 0 :cost-known true})
  (run-line model "/context")
  (check (>= (length ((dialog/current model) :summary-rows)) 5) "a five-line summary, as a live session's")
  (def text (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "over time" text) text)
  (check (string/find "free" text) text)
  (press model :escape))

(deftest "/rename before the first prompt: the name is kept for it, and a named empty session is not listed"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "pending" true})})
  (def model (frame-model 100 30))
  (run-line model "/rename forky")
  (check (= "Named: forky · kept once you send a prompt" (status-said model)) (status-said model))
  (set commands/api-call was)
  (def entries [@{"id" "a" "title" "x" "message_count" 0}
                @{"id" "b" "title" "Fork of y" "message_count" 0 "parent_id" "c"}
                @{"id" "c" "title" "y" "message_count" 2}])
  (check (deep= @["b" "c"] (map |($ "id") (commands/listable-sessions entries "z"))) "a name alone keeps no empty session"))

(deftest "refusals of /gc, /profile, /import and /snapshots keep the line, in the TUI's words"
  (def model (frame-model 100 30))
  (run-line model "/gc foo")
  (check (= "No choice named “foo”: /gc takes show or reset; /gc alone offers both" (status-said model)) (status-said model))
  (check (= "/gc foo" (editor/value (model :editor))))
  (history/replace-composer-text model "")
  (check (= "No verb named “zzz”: /profile help lists them" (home/profile-line-refusal "no profile verb \"zzz\". Run \"/profile help\" to see the verbs.")))
  (check (= "No verb named “lst”: did you mean “list”? /profile help lists them"
            (home/profile-line-refusal "no profile verb \"lst\". Did you mean \"list\"? Run \"/profile help\" to see the verbs.")))
  (check (= "No profile named “x”: /profile lists them" (home/profile-line-refusal "no profile x")) "a profile not there says where they are listed")
  (check (= "No profile named “x”: did you mean “y”? /profile lists them" (home/profile-line-refusal "no profile x; did you mean y?")) "a near name is its own way forward")
  (check (= "/profile list takes nothing after it (not “extra”)" (home/profile-line-refusal @{:usage "list does not take \"extra\". Run \"/profile help list\" to see its usage." :verb "list" :extra ["extra"]}))
         "the TUI's quotes, no full stop, and where the verb's usage is read")
  (run-line model "/profiles zzz")
  (check (= "No profile or verb named “zzz”: /profiles lists the homes, /profiles help the verbs" (status-said model)) (string "the alias typed is named: " (status-said model)))
  (check (= "/profiles zzz" (editor/value (model :editor))))
  (history/replace-composer-text model "")
  (def was commands/snapshot-names)
  (set commands/snapshot-names (fn [] @["before-tests"]))
  (run-line model "/snapshots delete nope")
  (check (= "No snapshot named “nope”: /snapshots lists them" (status-said model)) (status-said model))
  (check (= "/snapshots delete nope" (editor/value (model :editor))))
  (history/replace-composer-text model "")
  (run-line model "/snapshots delete before-tests")
  (check (= "Delete before-tests?" ((dialog/current model) :title)) "a delete typed asks first, as the picker does")
  (check (= "Keep it" (get (dialog/picker-highlighted-row (dialog/current model)) :label)) "and a stray Enter keeps it")
  (press model :escape)
  (history/replace-composer-text model "")
  (each [line said] [["/snapshots switch nope" "No snapshot named “nope”: /snapshots lists them"]
                     ["/snapshots restore nope" "No snapshot named “nope”: /snapshots lists them"]
                     ["/snapshots switch" "/snapshots: switch takes a NAME: /snapshots switch NAME, or /snapshots fresh"]
                     ["/snapshots rename before-tests" "/snapshots: rename takes a NAME and the NEW one: /snapshots rename NAME NEW"]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " keeps the line"))
    (history/replace-composer-text model ""))
  (def was-admin commands/admin-call)
  (var asked nil)
  (set commands/admin-call (fn [model op args then] (set asked [op ;args])
                             (then model (string "snapshot " (args 0) " renamed " (args 1)) false)))
  (run-line model "/snapshots rename before-tests keep")
  (check (deep= ["image-rename" "before-tests" "keep"] asked) (string/format "%q" asked))
  (check (= "Renamed before-tests to keep" (status-said model)) (status-said model))
  # The organism's own refusal keeps the line too.
  (each [line said] [["/snapshots rename before-tests keep" "a snapshot named keep is already kept here"]
                     ["/snapshots switch before-tests" "snapshot before-tests was taken by another build"]]
    (set commands/admin-call (fn [model op args then] (then model said true)))
    (run-line model line)
    (check (= (util/capitalized said) (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " stays on the line: " (editor/value (model :editor))))
    (history/replace-composer-text model ""))
  (set commands/admin-call was-admin)
  (set commands/snapshot-names was)
  (frame/update model @{:type :slash-output :text "No snapshot named x is kept here" :error-p true :line "/snapshots switch x"})
  (check (= "/snapshots switch x" (editor/value (model :editor))) "a line shell's refusal puts the line back")
  (history/replace-composer-text model ""))

(deftest "/gateway and /snapshots words they do not take keep the line; /snapshots list opens the list; a view already on says so"
  (def model (frame-model 100 30))
  (run-line model "/gateway status")
  (check (= "The gateway runs from the shell: nodecode gateway on keeps it running; /gateway sets a channel up" (status-said model)) (status-said model))
  (check (= "/gateway status" (editor/value (model :editor))))
  (history/replace-composer-text model "")
  (run-line model "/gateway bogus")
  (check (= "No part named “bogus”: /gateway setup [CHANNEL] sets a channel up; /gateway alone shows the channels" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  # A channel named alone is set up, as /gateway setup NAME would.
  (def opened @[])
  (def was-open channel-setup/open-channel-setup)
  (set channel-setup/open-channel-setup (fn [model &opt ch] (array/push opened ch)))
  (run-line model "/gateway Telegram")
  (set channel-setup/open-channel-setup was-open)
  (check (deep= @["telegram"] opened) (string/format "%q" opened))
  (run-line model "/snapshots bogus")
  (check (string/has-prefix? "No action named “bogus”: /snapshots takes switch NAME" (status-said model)) (status-said model))
  (check (= "/snapshots bogus" (editor/value (model :editor))))
  (history/replace-composer-text model "")
  (def was commands/snapshot-names)
  (set commands/snapshot-names (fn [] @[]))
  (run-line model "/snapshots list")
  (check (string/has-prefix? "Snapshots" ((dialog/current model) :title)) "list opens the picker")
  (press model :escape)
  (set commands/snapshot-names was)
  (frame/toggle-tool-detail model :standard)
  (check (= "Already in Standard view" (status-said model)) (status-said model))
  (frame/toggle-tool-detail model)
  (check (= "Switched to Developer view" (status-said model)) (status-said model))
  (frame/toggle-tool-detail model :standard))

(deftest "a long refusal on a narrow window stays red under the line, not an Answer sheet"
  (def model (frame-model 40 14))
  (composer/show-status model (string/join (map |(string "reason part " $ " of a refusal that runs long") (range 6)) " ") :error-p true)
  (check (nil? (dialog/current model)) "no sheet opens")
  (check (get-in model [:composer-status :error-p]) "the refusal keeps its tone")
  (check (string/find "more lines" (status-shown model)) (status-shown model)))

(deftest "/context on a narrow window closes its gaps, drops the share, then cuts a label"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (each [w h] [[40 12] [30 10]]
    (def model (frame-model))
    (frame/update model (msg/window-size w h))
    (put model :target @{"provider" "anthropic" "model" "claude-sonnet" "effort" "medium"})
    (run-line model "/context")
    (def rows (map string (frame/compose-frame model)))
    (def text (string/join rows "\n"))
    (def parts (filter |(peg/find ~(+ "██" "▓▓" "▒▒" "░░") $) rows))
    (check (>= (length parts) 2) (string w "x" h ": the parts show: " text))
    # A count stays on every part row, and no column is a lone "…".
    (defn last-word [row] (last (string/split " " (string/trimr (string/trimr row) " █▓▒░"))))
    (check (all |(peg/match ~(* (some (+ :d ".")) (opt (set "kM")) -1) (last-word $)) parts)
           (string w "x" h ": each part keeps its count: " text))
    (check (not (find |(string/find " …" $) parts)) (string w "x" h ": no lone … for a column: " text))
    (when (= w 40)
      (check (find |(string/find "standing prompt " $) parts) (string "the label whole at 40: " text))
      (check (not (find |(string/find "…" $) parts)) (string "nothing cut at 40: " text)))
    (press model :escape)))

(deftest "a session left with turns is the exit's way back when the one open has none"
  (def model (frame-model 100 30))
  (put model :session-id "s-home")
  (frame/switch-session model "s-empty")
  (check (nil? (model :last-said)) "an empty session left is no way back")
  (put model :session-id "s-home")
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-9")
  (frame/switch-session model "s-new")
  (check (= "s-home" (model :last-said)) "the session with turns is"))

(deftest "a long refusal under the line put back ends in its count of more lines, at 40x16"
  (def model (frame-model 40 16))
  (history/replace-composer-text model "/models haiku")
  (composer/show-status model (string/join (map |(string "reason part " $ " of a refusal that runs long") (range 8)) " ") :error-p true)
  (def rows (map string (frame/compose-frame model)))
  (check (find |(string/find "more line" $) rows) (string/join rows "\n"))
  (history/replace-composer-text model ""))

(deftest "after /evict the header and footer read /context's count, with its ~, till a round measures"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def state (model :state))
  (put state :session-usage @{:input 1 :output 1})
  (put state :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m-est"})
  (check (find |(= "0.5%/1M" $) (map first (paint/header-status-parts model))) "measured")
  (set answers @{["POST" "/api/gateway/sessions/s-home/evict"] @{"evicted_turn_count" 1}
                 ["POST" "/api/gateway/slash"] @{"context" @{"total" 2700 "estimated" true}}})
  (run-line model "/evict half")
  (def parts (map first (paint/header-status-parts model)))
  (check (find |(= "~0.3%/1M" $) parts) (string/format "the estimate, marked: %j" parts))
  (ig/apply-event state {"type" "turn.usage" "payload" {"input_tokens" 6000 "output_tokens" 1 "model" "m-est" "provider" "mock"}
                         "metadata" {"turn_id" "t9"}})
  (def after (map first (or (paint/header-status-parts model) [])))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (check (not (find |(string/has-prefix? "~" $) after)) (string/format "a measured round replaces it: %j" after)))

(deftest "a session opened after an eviction reads /context's count, not its last round's"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] @{"context" @{"total" 2700 "estimated" true}}})
  (def model (frame-model 100 30))
  (defn ev [type payload turn] {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "accumulated_frames"
                                        [{"event" (ev "turn.started" {"input" "one"} "t1")}
                                         {"event" (ev "turn.usage" {"input-tokens" 5000 "output-tokens" 1 "model" "m-est" "provider" "mock"} "t1")}
                                         {"event" (ev "turn.completed" {} "t1")}
                                         {"event" (ev "turn.started" {"input" "two"} "t2")}
                                         {"event" (ev "turn.completed" {} "t2")}
                                         {"event" (ev "context.evicted" {"turns" ["t1"]} nil)}]}})
  (def parts (map first (paint/header-status-parts model)))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (check (find |(deep= ["POST" "/api/gateway/slash" {"line" "/context" "session_id" "s-home"}] $) calls) "/context's count is asked")
  (check (find |(= "~0.3%/1M" $) parts) (string/format "the estimate, marked: %j" parts)))

(deftest "a session opened reads the spend the replay says it made, not the rounds it replayed; later rounds add to it"
  (def model (frame-model 200 30))
  (defn ev [type payload turn &opt id]
    {"type" type "payload" payload "metadata" {"turn_id" turn "event_id" id "occurred_at" "2026-01-01T10:00:00.000Z"}})
  # A fork: its replay carries its parent's round, billed to the parent;
  # it has spent nothing of its own yet.
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "session_usage" @{}
                                        "accumulated_frames"
                                        [{"event" (ev "turn.started" {"input" "one"} "t1")}
                                         {"event" (ev "turn.usage" {"input-tokens" 5000 "output-tokens" 10 "cost_known" true "cost_usd" 0.01
                                                                    "model" "m-spend" "provider" "mock"} "t1" "e-1")}
                                         {"event" (ev "turn.completed" {} "t1")}]}})
  (defn spend [] (find |(string/has-prefix? "$" $) (map first (paint/header-status-parts model))))
  (check (nil? (spend)) (string/format "the parent's round is not the fork's spend: %j" (spend)))
  (check (= 0 (get-in model [:state :session-usage :input])) "nothing counted")
  # Its own round, live, adds to it.
  (frame/fold-frame model @{"payload" @{"type" "session_stream_event"
                                        "frame" {"event" (ev "turn.usage" {"input-tokens" 100 "output-tokens" 5 "cost_known" true
                                                                          "cost_usd" 0.002 "model" "m-spend" "provider" "mock"} "t2" "e-2")}}})
  (check (= "$0.002" (spend)) (string/format "%j" (spend)))
  # A session whose undone turn's rounds the replay leaves out: the spend
  # said counts them.
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "session_usage" @{"input_tokens" 9000 "cached_input_tokens" 0 "output_tokens" 30
                                                          "cost_usd" 0.02 "cost_known" true}
                                        "accumulated_frames" []}})
  (check (= "$0.02" (spend)) (string/format "%j" (spend))))

(deftest "a one-line note that wraps on a short window is cut on the composer's row, not an Answer list"
  (def model (frame-model 30 10))
  (composer/show-status model "Nothing saved: channel-discord is off again")
  (check (nil? (dialog/current model)) (string "no list opens: " (get (dialog/current model) :title)))
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Nothing saved" screen) screen)
  (check (= "Nothing saved:…" (string/trim (status-shown model))) (status-shown model))
  # An answer of several lines still opens the list.
  (composer/show-status model "one\ntwo\nthree")
  (check (= "Answer" (get (dialog/current model) :title)) "several lines open the Answer list"))

(deftest "the cache's share counts cache writes as input sent: the header, Developer's ↑, the turn footer and /context"
  (def model (frame-model 200 24))
  # Two turns: 8 uncached, 8.9k read from the cache, 2.6k written to it.
  (put (model :state) :session-usage @{:input 8 :cached 8867 :cache-write 2602 :output 1100 :cost-known true :cost 0.02})
  (def standard (map first (paint/header-status-parts model)))
  (check (find |(= "cache 77.3%" $) standard) (string/format "the share of all 11.5k sent: %q" standard))
  (put model :tool-detail :developer)
  (def developer (map first (paint/header-status-parts model)))
  (check (find |(= "↑ 11.5k (cache 77.3%)" $) developer) (string/format "↑ is all the input sent: %q" developer))
  (check (= "Worked for 0.6s · 6.3k tokens · 82.9% cached"
            (ig/turn-worked-text @{:outcome "completed" :elapsed-ms 600 :usage {:input 4 :cached 5199 :cache-write 1071}}))
         "the footer's share is of the tokens it counts")
  (def rows (map |(string/join (map (fn [s] (s :text)) $))
                 (home/context-summary-rows model @{"total" 11477 "window" 100000 "estimated" false})))
  (check (find |(string/find "cache hit 77.3% · read 8.9k · fresh 2.6k" $) rows) (string/format "%q" rows)))

(deftest "the header's spend reads the same in Standard and Developer"
  (def model (frame-model 200 24))
  (put (model :state) :session-usage @{:input 400 :output 431 :cost-known true :cost 0.011})
  (defn spend [] (find |(string/has-prefix? "$" $) (map first (paint/header-status-parts model))))
  (def standard (spend))
  (put model :tool-detail :developer)
  (check (= "$0.01" standard (spend)) (string standard " vs " (spend))))

(deftest "Developer's header keeps the spend before the token counts, and the occupancy before the id"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 100 20))
  (put model :session-title "An extraordinarily long session title about things")
  (put model :tool-detail :developer)
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (put (model :state) :session-usage @{:input 14 :output 1800 :cached 20000 :cost-known true :cost 0.03})
  (put (model :state) :context-usage @{:input 6000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
  (defn head [w]
    (frame/update model (msg/window-size w 20))
    (or (find |(string/find "/1M" $) (array/slice (map mouse/plain-frame-row (frame/compose-frame model)) 0 3)) ""))
  (check (string/find "0.6%/1M · $0.03" (head 50)) (string 50 ": " (head 50)))
  (check (string/find "0.6%/1M · ↑ 20k · $0.03" (head 80)) (string 80 ": " (head 80)))
  (check (string/find "↑ 20k · ↓ 1.8k · $0.03" (head 100)) (string "the cache share goes before the ↓ count: " (head 100)))
  (check (and (string/find "0.6%/1M" (head 30)) (not (string/find "s-home" (head 30)))) (string "30: " (head 30)))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "/status at 80 columns: a failed cell's reason and today's sentences wrap, not cut"
  (def api commands/api-call)
  (set commands/api-call
       (fn [model method path body then]
         (then model (if (= path "/api/gateway/usage?range=today")
                       @{"range" "today" "from" "2026-12-19T00:00:00Z"
                         "totals" @{"cost_usd" 0.007 "calls" 2 "sessions" 1 "turns" 1 "cached_share" 0.945 "saved_usd" 0.02}
                         "side_calls" @{"calls" 1 "cost_usd" 0.0004}
                         "sessions" @[@{"id" "s-1" "title" "Markdown table cells" "folder" "/home/x/work" "ms" 2700 "cost_usd" 0.007}]}
                       @{:error "no such route"}))))
  (set status-api commands/api-call)
  (def screen (status-screen 80 40 "cron 2.0.0 peripheral FAILED: cell.janet: unknown symbol checkpoint/terminal-kinds (line 623)\n"))
  (set commands/api-call api)
  (check (string/find "(line 623)" screen) screen)
  (check (string/find "Reusing the prompt from cache saved about $0.02." screen) screen)
  (check (string/find "1 call was side work" screen) screen)
  # A title no wider than the other labels reads whole (a longer one is cut
  # a few columns past them: /status's facts stay near their labels).
  (check (string/find "Markdown table cells" screen) "the session's title whole")
  (check (not (string/find "…" (first (string/split "enter  refresh" screen)))) screen))

(deftest "/profile verbs match in any case, and a near verb reads in the TUI's quotes"
  (def [_ v] (try [true (profiles/profile-command ["Help"] :command "/profile")] ([e] [false e])))
  (check (and (string? v) (string/find "/profile" v)) (string "/profile Help is the help: " (string/format "%j" v)))
  (def [ok e] (try [true (profiles/profile-command ["LIST" "extra"] :command "/profile")] ([e] [false e])))
  (check (and (not ok) (= "/profile list takes nothing after it (not “extra”)" (home/profile-line-refusal e "/profile")))
         (string "LIST is the list verb: " (string/format "%j" e)))
  (def [ok e] (try [true (profiles/profile-command ["lsit"] :command "/profile")] ([e] [false e])))
  (check (= "No verb named “lsit”: did you mean “list”? /profile help lists them" (home/profile-line-refusal e "/profile"))
         (string "curly quotes round the near verb too: " (home/profile-line-refusal e "/profile"))))

(deftest "/import: Enter on an empty Folder field keeps the dialog and asks for a folder; Esc goes back"
  (def ops @[])
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then] (array/push ops [op args]) nil))
  (def model (frame-model 100 30))
  (run-line model "/import")
  (press model :up) (press model :enter)
  (press model :enter)
  (check (= "Folder" ((dialog/current model) :input-label)) "the Folder field stays open")
  (check (string/has-prefix? "Type a folder first" ((dialog/current model) :input-context)) "said under the field")
  (check (= :danger ((dialog/current model) :input-context-tone)) "said as a refusal")
  (check (empty? ops) "nothing is read")
  (press model :escape)
  (check (nil? ((dialog/current model) :input-label)) "Esc goes back to the list")
  (press model :escape)
  (check (nil? (dialog/current model)) "and Esc there cancels")
  (set home/admin-call was))

(deftest "/profile: the gestures' details start at one column, and narrow they stay or go together"
  (with-home (fn [] (each w [100 56]
    (def model (frame-model w 20))
    (run-line model "/profile")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def starts
      (seq [[label detail] :in [["New profile" "memory, skills"] ["New empty profile" "nothing carried"]
                                ["New fork" "your own cells"] ["Bring a profile in" "from an archive"]
                                ["Install a distribution" "a home from"]]]
        (def line (find |(string/find (string "+ " label " ") $) rows))
        (and line (string/find detail line))))
    (check (= 1 (length (distinct starts))) (string w ": " (string/format "%j" starts) "\n" (string/join rows "\n")))
    (check (number? (first starts)) (string w ": the details stay"))
    (press model :escape)))))

(deftest "/profile's verb refusals each say the way forward: the verb's usage, or where the profiles are listed"
  (with-home (fn []
    (def model (frame-model 100 30))
    (each [line said] [["/profile use" "/profile: use takes a NAME: /profile use NAME"]
                       ["/profile USE nosuch" "No profile named “nosuch”: /profile lists them"]
                       ["/profile delete nosuch" "No profile named “nosuch”: /profile lists them"]]
      (run-line model line)
      (check (= said (status-said model)) (string line ": " (status-said model)))
      (check (= line (editor/value (model :editor))) (string line " stays on the line"))
      (history/replace-composer-text model "")))))

(deftest "/status: Enter pressed again while a read is out still shows one Today"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (def out @[])
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" ""}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  # The health facts answer at once; the usage reads stay out.
  (set commands/api-call (fn [model method path body then]
                           (if (= path "/api/gateway/health") (then model @[]) (array/push out [then model]))))
  (def model (frame-model 100 40))
  (commands/open-status-dialog model)
  (press model :enter)
  (press model :enter)
  (check (= 3 (length out)) (string "three reads out: " (length out)))
  (each [then model] out (then model @{"range" "today" "totals" @{"cost_usd" 0.004 "calls" 1 "sessions" 1 "turns" 1}}))
  (def todays (filter |(= "Today" ($ :label)) ((dialog/current model) :rows)))
  (check (= 1 (length todays)) (string "one Today: " (length todays)))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/status names the profile, the uptime and the active turns, and keeps the pid at 60 columns"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then]
                            (then model {"response" {"version" "0.9.1-janet.603.gb1928a68c" "pid" 20178 "cells" ""
                                                     "profile" "work" "started_at" (- (os/time) 7390) "turns" 2}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call (fn [model method path body then] (then model @{"range" "today" "totals" @{}})))
  (def model (frame-model 60 30))
  (commands/open-status-dialog model)
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (peg/find '(* "Profile" :s+ "work") screen) screen)
  (check (peg/find '(* "Uptime" :s+ "2h 3m · pid 20178") screen) screen)
  (check (peg/find '(* "Active turns" :s+ "2") screen) screen)
  (check (peg/find '(* "Version" :s+ "0.9.1-janet.603.gb1928a68c" (+ " " "\n" "│")) screen) (string "the version whole: " screen))
  (check (not (string/find "slow ones -" screen)) (string "no wait timed: a lone -: " screen))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/status's Today puts each figure's words at one column"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" ""}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call
       (fn [model method path body then]
         (then model @{"range" "today" "totals" @{"cost_usd" 0.004 "calls" 1 "sessions" 1 "turns" 1 "failed_turns" 0
                                                  "cached_share" 0.719}})))
  (def model (frame-model 120 40))
  (commands/open-status-dialog model)
  (def lines (map mouse/plain-frame-row (frame/compose-frame model)))
  (def at (seq [w :in ["at API prices" "requests to a model" "1 turn" "of the prompt reads" "ended in an error"]]
            (some |(string/find w $) lines)))
  (check (and (all number? at) (= 1 (length (distinct at)))) (string/format "the words start at one column: %j\n%s" at (string/join lines "\n")))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/export PATH in a session with no prompt keeps the line typed, as /evict half does"
  (stub)
  (def model (frame-model))
  (run-line model "/export ~/out/notes.md")
  (check (= "Nothing to export yet: the session has no prompt" (status-said model)) (status-said model))
  (check (= "/export ~/out/notes.md" (string/trim (editor/value (model :editor)))) "the path stays to send again")
  (check (get-in model [:composer-status :error-p]) "said as a refusal"))

(deftest "/profile: New profile says what it carries one way on the roster and in its field, and leaves the keys to the footer"
  (with-home (fn []
    (def model (frame-model 160 30))
    (run-line model "/profile")
    (def said "memory, skills and credentials shared; settings copied")
    (check (= said ((find |(= :new ($ :value)) ((dialog/current model) :rows)) :detail)) "the roster's row")
    (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
    (def d (dialog/current model))
    (check (string/has-prefix? (util/capitalized said) (d :subtitle)) (d :subtitle))
    (check (string/has-prefix? "enter makes " (d :input-context)) (d :input-context))
    (check (not (string/find "Esc" (d :input-context))) "the footer says esc, the note does not")
    (check (not (string/find "shar" (d :input-context))) "and what it carries is said once")
    (press model :escape) (press model :escape))))

(deftest "/import of a folder that is no agent's home keeps the line and says why"
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then]
                         (then model "no home at /tmp/: nothing at its top is a coding agent's settings, instructions, memory or skills" true)))
  (def model (frame-model 100 30))
  (run-line model "/import /tmp")
  (check (= "No agent home at “/tmp”: nothing at its top is a coding agent's settings, instructions, memory or skills" (status-said model))
         (status-said model))
  (check (= "/import /tmp" (editor/value (model :editor))) "the line stays to fix")
  (history/replace-composer-text model "")
  (set home/admin-call was))

(deftest "a session opened from another folder is named by its own folder: the footer, /export's This folder, a /fork"
  (stub)
  # As the real switch does, the session's folder is forgotten.
  (set home/switch-to (fn [model sid] (prompt-stash/end-move model) (put model :session-cwd nil)))
  (set answers @{["POST" "/api/gateway/sessions"] (fn [body] @{"session_id" (body "session_id")})})
  (def model (frame-model 120 36))
  (def there (string home-dir "/elsewhere/work"))
  (frame/note-session-cwd model there)
  (check (= (util/home-abbreviated there) (paint/workspace-footer-label model)) "the footer names the session's folder")
  (check (not= (util/home-abbreviated (os/cwd)) (paint/workspace-footer-label model)) "not the folder the shell began in")
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/export")
  (def here (find |(= :here ($ :value)) (or (get (dialog/current model) :rows) [])))
  (check (and here (string/find "elsewhere/work" (here :detail))) (string "This folder is the session's: " (get here :detail)))
  (press model :escape)
  (run-line model "/fork")
  (check (= there (get (model :standby-fork) "working_directory")) "an unsent fork is listed in its parent's folder"))

(deftest "an unsent fork says up front that /undo, /redo and /evict have no turn of its own to work on"
  (stub)
  (def model (frame-model))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (put model :standby-fork @{"id" "s-home" "parent_id" "s-up" "message_count" 0 "unsent" true})
  (def lane-was commands/lane-call)
  (var navigated false)
  (set commands/lane-call (fn [&] (set navigated true)))
  (each [line verb] [["/undo" "undo"] ["/redo" "redo"] ["/evict" "evict"] ["/compact" "compact"]]
    (run-line model line)
    (check (= (string "Nothing to " verb " yet: this fork is kept once you send a prompt") (status-said model))
           (string line ": " (status-said model)))
    (check (nil? (dialog/current model)) (string line " opens no menu")))
  (run-line model "/evict half")
  (check (string/has-prefix? "Nothing to evict yet" (status-said model)) (status-said model))
  (check (= "/evict half" (editor/value (model :editor))) "an amount typed keeps its line")
  (history/replace-composer-text model "")
  (check (not navigated) "the gateway is not asked to move")
  (check (empty? calls) "nor to evict")
  (set commands/lane-call lane-was))

(deftest "/snapshots fresh with words after it keeps the line and says fresh takes no NAME"
  (def model (frame-model 100 30))
  (def was m/slash-fallback)
  (def sent @[])
  (set m/slash-fallback (fn [model line] (array/push sent line) [model nil]))
  (each line ["/snapshots fresh extra" "/SNAPSHOTS FRESH extra"]
    (run-line model line)
    (check (= "/snapshots fresh takes nothing after it (not “extra”)" (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " keeps the line"))
    (history/replace-composer-text model ""))
  (check (empty? sent) (string/format "nothing sent on: %q" sent))
  (set m/slash-fallback was))

(deftest "/rename at 60 columns keeps `kept once you send a prompt', a longer name wrapping rather than cut to a few words"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "pending" true})})
  (def model (frame-model 60 16))
  (run-line model "/rename Short name")
  (check (= "Named: Short name · kept once you send a prompt" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/rename A rather long session name that cannot share the row")
  (check (= "Named: A rather long session name that cannot share the row · kept once you send a prompt" (status-said model))
         (string "the name whole, the note kept: " (status-said model)))
  (check (string/find "share the row" (status-shown model)) (status-shown model))
  (history/replace-composer-text model "")
  # The cut's note and the fork's both stay, past 64 characters too.
  (run-line model "/rename this is an extremely long session name that goes past the sixty four character limit for sure yes")
  (check (string/find "cut at a word (64-character limit) · kept once you send a prompt" (status-said model)) (status-said model))
  (check (string/has-prefix? "Named: this is an extremely long session name" (status-said model)) (status-said model))
  (set commands/api-call was))

(deftest "/profile at 80 columns: New profile's row and field still say credentials are shared"
  (with-home (fn []
    (def model (frame-model 80 24))
    (run-line model "/profile")
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "credentials shared" (screen)) (string "the roster's row: " (screen)))
    (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
    (check (string/find "credentials shared" (screen)) (string "the field's subtitle: " (screen)))
    (check (not (string/find "`" ((dialog/current model) :subtitle))) "the name rule quoted as the refusal says it")
    (press model :escape) (press model :escape))))

(deftest "a second /import while one still reads is refused at once, on its own line"
  (def was home/admin-call)
  (def waiting @[])
  (set home/admin-call (fn [model op args then] (array/push waiting [args then])))
  (def model (frame-model 100 30))
  (run-line model "/import ~/big")
  (check (= "Reading ~/big…" (status-said model)) (status-said model))
  (run-line model "/import ~/no pe")
  (check (= 1 (length waiting)) "the second read is not queued behind the first")
  (check (= "Still reading ~/big: run this /import once that one answers" (status-said model)) (status-said model))
  (check (= "/import ~/no pe" (editor/value (model :editor))) "the line refused stays to fix")
  (history/replace-composer-text model "")
  # Once the first answers, /import reads again.
  (((first waiting) 1) model "no home at /x/big" true)
  (history/replace-composer-text model "")
  (run-line model "/import ~/other")
  (check (= 2 (length waiting)) "the next /import reads")
  (set home/admin-call was))

(deftest "/rename in an unsent fork: the sessions list and leaving it use the new name"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "pending" true})})
  (def model (frame-model 100 30))
  (put model :standby-fork {"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
  (run-line model "/rename Fork B")
  (check (= "Named: Fork B · kept once you send a prompt" (status-said model)) (status-said model))
  (def listed (commands/with-standby-fork model @[@{"id" "s-up" "title" "Forky" "depth" 0 "turn_count" 3}]))
  (def rows (commands/session-tree-rows listed @{"s-up" true} "s-home" nil 60))
  (def fork (find |(= "s-home" ($ :value)) rows))
  (check (and fork (string/find "Fork B" (fork :label)) (= "Fork B" (fork :title))) (string "the fork's row: " (and fork (fork :label))))
  (set commands/api-call was)
  (commands/switch-to model "s-up")
  (check (= "Left the unsent fork “Fork B”: nothing was kept" (status-said model)) (status-said model)))

(deftest "Developer's header keeps the input sent before the output count: ↑ without its cache share, then ↓ goes first"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 100 12))
  (put model :session-title "Short")
  (put model :tool-detail :developer)
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (put (model :state) :session-usage @{:input 1500 :output 58 :cached 8800 :cost-known true :cost 0.005})
  (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
  (defn head [w]
    (frame/update model (msg/window-size w 12))
    (or (find |(string/find "/1M" $) (array/slice (map mouse/plain-frame-row (frame/compose-frame model)) 0 3)) ""))
  (def shown (seq [w :range [30 101]] [w (string/trim (head w))]))
  (check (find (fn [[_ h]] (string/find "↑ 10.3k · ↓ 58 · $0.005" h)) shown)
         (string/format "a width shows ↑ short beside ↓: %q" shown))
  (each [w h] shown
    (check (not (and (string/find "↓" h) (not (string/find "↑" h)))) (string/format "%d: never ↓ without ↑: %q" w h)))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "/context part at 80 and 56 columns: the part's line wraps, so the /cells tip stays"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (each [w h] [[80 24] [56 18]]
    (def model (frame-model w h))
    (run-line model "/context")
    (press model :down) (press model :enter)
    (check (= "Context / tools" ((dialog/current model) :title)))
    (def text (string/join (map mouse/plain-frame-row (frame/compose-frame model)) " "))
    (check (string/find "unloads" text) (string w ": " text))
    (press model :escape) (press model :escape)))

(deftest "/EXPORT, /IMPORT and /CONTEXT refused put the line back as typed, its case kept"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] @{"text" "context: no part by that name; /context alone shows them all"}})
  (def admin-was home/admin-call)
  (set home/admin-call (fn [model op args then] (then model "no home at /x/nope" true)))
  (def model (frame-model))
  (each line ["/EXPORT foo.md" "/IMPORT nope" "/CONTEXT zz"]
    (run-line model line)
    (check (= line (string/trim (editor/value (model :editor)))) (string line " came back as " (editor/value (model :editor))))
    (check (get-in model [:composer-status :error-p]) (string line " is said as a refusal"))
    (history/replace-composer-text model ""))
  (set home/admin-call admin-was))

(deftest "/export that cannot write in a read-only place says so in words and where to export instead"
  (def said (try (do (spit "/proc/x.md" "y") "written") ([e] (commands/export-write-refusal "/proc/x.md" e))))
  (check (string/has-prefix? "/proc/x.md cannot be written" said) said)
  (check (string/find "/export notes.md" said) (string "the next step: " said))
  (check (not (string/find "mode wb" said)) (string "no open mode: " said)))

(deftest "an unsent fork refuses /export, as /undo and /fork do: it is not stored until a prompt keeps it"
  (stub)
  (def model (frame-model))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (put model :standby-fork @{"id" "s-home" "parent_id" "s-up" "message_count" 0 "unsent" true})
  (run-line model "/export")
  (check (= "Nothing to export yet: this fork is kept once you send a prompt" (status-said model)) (status-said model))
  (check (nil? (dialog/current model)) "/export opens no menu")
  (run-line model "/export notes.md")
  (check (string/has-prefix? "Nothing to export yet: this fork" (status-said model)) (status-said model))
  (check (= "/export notes.md" (editor/value (model :editor))) "a path typed keeps its line")
  (history/replace-composer-text model ""))

(deftest "Developer's header: a wider window never drops a lane part for the session id"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 100 12))
  (put model :session-title "Generate mixed-format response with long content")
  (put model :session-id "s-YF1TMPK6")
  (put model :tool-detail :developer)
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (put (model :state) :session-usage @{:input 5400 :output 0 :cached 0 :cost-known true :cost 0.02})
  (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
  (defn head [w]
    (frame/update model (msg/window-size w 12))
    (string/trim (or (find |(string/find "/1M" $) (array/slice (map mouse/plain-frame-row (frame/compose-frame model)) 0 3)) "")))
  (def shown (seq [w :range [70 141]] [w (head w)]))
  (var up-seen nil)
  (each [w h] shown
    (if (string/find "↑" h) (set up-seen w)
      (check (not up-seen) (string/format "%d drops ↑ that %d showed: %q" w up-seen h))))
  (check (find (fn [[_ h]] (and (string/find "s-YF1TMPK6" h) (string/find "↑" h))) shown)
         (string/format "the id joins beside the whole lane on some width: %q" shown))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "Developer's header: a wider window never drops a lane part for a word of the title"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (each [title input output] [["Generate mixed markdown formatting test document" 5300 0]
                              ["Review the quarterly billing export pipeline notes" 29000 1200]]
    (def model (frame-model 100 12))
    (put model :session-title title)
    (put model :session-id "s-YF1TMPK6")
    (put model :tool-detail :developer)
    (ig/apply-event (model :state) {"type" "turn.input_committed"
                                    "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                    "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
    (put (model :state) :session-usage @{:input input :output output :cached 0 :cost-known true :cost 0.02})
    (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
    (defn head [w]
      (frame/update model (msg/window-size w 12))
      (string/trim (or (find |(string/find "/1M" $) (array/slice (map mouse/plain-frame-row (frame/compose-frame model)) 0 3)) "")))
    (defn lane-parts [h] (if-let [at (string/find "/1M" h)] (length (string/find-all " · " (string/slice h at))) -1))
    (var best nil)
    (each w (range 40 141)
      (def h (head w))
      (def n (lane-parts h))
      (check (or (nil? best) (>= n (best 1))) (string/format "%d shows %d lane parts, %d showed %d: %q" w n (best 0) (best 1) h))
      (when (or (nil? best) (> n (best 1))) (set best [w n]))))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "opening /context leaves a fresh measured occupancy unmarked: no ~ in the header or footer"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (stub)
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def state (model :state))
  (put state :session-usage @{:input 1 :output 1})
  (put state :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m-est"})
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" (merge context-data {"total" 5000 "window" 1000000})})})
  (run-line model "/context")
  (def parts (map first (paint/header-status-parts model)))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (check (find |(= "0.5%/1M" $) parts) (string/format "measured, unmarked: %j" parts))
  (check (not (get-in state [:context-usage :estimate])) "no estimate held"))

(deftest "/context under NO_COLOR: each part's square has a fill of its own, the free room the lightest"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (def model (frame-model 100 34))
  (run-line model "/context")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn square [label] (when-let [r (find |(string/find (string " " label) $) rows)]
                         (first (peg/match ~(* (any (if-not (set "█▓▒░") 1)) (<- (some (set "█▓▒░")))) r))))
  (def squares (map square ["standing prompt" "tools" "history" "free"]))
  (check (all identity squares) (string/format "every part has its square: %q\n%s" squares (string/join rows "\n")))
  (check (= 4 (length (distinct squares))) (string/format "four different fills: %q" squares))
  (check (= "░░" (last squares)) "the free room the lightest")
  (dialog/set-dialog model nil))

(deftest "/export's notice keeps the folder a long file name went to, painted whole over its rows"
  (each [w h] [[60 16] [80 24] [100 24]]
    (def model (frame-model w h))
    (def name "what-is-two-plus-two-a-question-asked-one-quiet-afternoon-2.md")
    (def elsewhere (string "/tmp/scratch/agents/r25b/exp-test-dir/" name))
    (each path [elsewhere (string (os/cwd) "/" name)]
      (def said (commands/export-notice model path))
      (composer/show-status model said :wrap true)
      (def shown (status-shown model))
      (def joined (string/join (map string/trim (string/split "\n" shown)) ""))
      # The folder may be cut in its middle; the name never is.
      (check (not (string/find "…" (string/join (slice (string/split "\n" shown) 1)))) shown)
      (check (string/find (if (= path elsewhere) "/exp-test-dir/" "./") joined) shown)
      (check (string/has-suffix? name joined) shown))))

(deftest "/profile takes new, add, ls, show, rm and remove for its verbs, and a slip offers the verb's name"
  (def model (frame-model 100 30))
  (run-line model "/profile new")
  (check (= "/profile: new takes a NAME: /profile new NAME [--blank | --clone-all] [--from NAME] [--description TEXT]" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/profile rm")
  (check (string/has-prefix? "/profile: rm takes a NAME: /profile rm NAME" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (check (= (profiles/profile-command ["list"]) (profiles/profile-command ["ls"])) "ls lists")
  (check (= (profiles/profile-command ["list"]) (profiles/profile-command ["show"])) "show lists")
  (check (= "no profile verb \"lst\". Did you mean \"list\"? Run \"nodecode profile help\" to see the verbs."
            (try (profiles/profile-command ["lst"]) ([e] (profiles/usage-refusal e))))
         "an alias near the word is offered as the verb's own name"))

(deftest "/import's preview wraps each line to the panel, its rows hung under its words, again after a resize"
  (def was home/admin-call)
  # A source outside the folder read is named whole.
  (def src "/tmp/claude-0/s/277907002467/scratchpad/agents/r25b/home/elsewhere/.claude/skills")
  (def plan (string "import: /tmp/claude-0/s/277907002467/scratchpad/agents/r25b/home/fakeagent (dry run — nothing written)\n"
                    "summary: 1 to import · 0 skipped · 0 conflicts · 0 errors\n"
                    "  [skills] would import " src " → ~/linked-skills/claude-skills — 1 skill, read where it is"))
  (set home/admin-call (fn [model op args then] (then model plan false)))
  (defn shown [model]
    (frame/compose-frame model)
    (map |(string ;(map (fn [s] (s :text)) $)) ((dialog/current model) :summary-rows)))
  (defn check-rows [model w]
    (def room (dialog/docked-panel-room w))
    (def rows (shown model))
    (check (all |(<= (text/display-width $) room) rows) (string/format "every row within %d at %d: %j" room w rows))
    # The folder read, which the title names too, is shortened from its
    # middle; nothing of what would land is cut.
    (check (not (find |(string/find "…" $) (array/slice rows (or (find-index |(string/has-prefix? "summary: " $) rows) 0))))
           (string/format "nothing cut at %d: %j" w rows))
    (def item (find-index |(string/has-prefix? "  [skills] would import" $) rows))
    (check item (string/format "the item leads its rows: %j" rows))
    (def hang (string/repeat " " (length "  [skills] ")))
    (check (string/has-prefix? hang (get rows (inc item) "")) (string/format "its next row hangs under its words at %d: %j" w rows))
    (check (= (string/replace-all " " "" (string/join (array/slice rows item) ""))
              (string/replace-all " " "" (string "[skills] would import " src " → ~/linked-skills/claude-skills — 1 skill, read where it is")))
           "the rows carry the whole line")
    # A path a row holds whole stands whole on it; else it breaks after a folder.
    (check (find |(or (string/has-suffix? "/" $) (string/find src $)) (array/slice rows item))
           (string/format "the path breaks after a folder at %d: %j" w rows))
    rows)
  (def model (frame-model 100 30))
  (run-line model "/import /tmp/fake")
  (check-rows model 100)
  (frame/update model (msg/window-size 60 16))
  (check-rows model 60)
  (press model :escape)
  (run-line model "/import /tmp/fake")
  (def narrow (check-rows model 60))
  (frame/update model (msg/window-size 100 30))
  (def wide (check-rows model 100))
  (check (< (length wide) (length narrow)) "a wider panel takes fewer rows")
  (press model :escape)
  (set home/admin-call was))

(deftest "/import's preview taller than the window scrolls with PgDn and PgUp, every line read"
  (def was home/admin-call)
  (def plan (string "import: /tmp/claude-0/s/277907002467/scratchpad/agents/r25b/home/fakeagent (dry run — nothing written)\n"
                    "summary: 2 to import · 0 skipped · 0 conflicts · 0 errors\n"
                    "  [skills] would import /tmp/claude-0/s/277907002467/scratchpad/agents/r25b/home/fakeagent/.claude/skills → ~/linked-skills/claude-skills — 1 skill\n"
                    "  [memory] would import /tmp/claude-0/s/277907002467/scratchpad/agents/r25b/home/fakeagent/.claude/CLAUDE.md → ~/memory/claude.md"))
  (set home/admin-call (fn [model op args then] (then model plan false)))
  (defn screen [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def model (frame-model 60 16))
  (run-line model "/import /tmp/fake")
  (def first-screen (screen model))
  (check (string/find "more lines: pgdn shows them" first-screen) first-screen)
  (var seen first-screen)
  (for _ 0 8 (press model :page-down) (set seen (string seen "\n" (screen model))))
  (check (string/find "[skills] would import" seen) "the first item comes into view")
  (check (string/find "~/memory/claude.md" seen) "and the last")
  (check (string/find "lines above: pgup shows them" (screen model)) (screen model))
  (check (= false (dialog/picker-highlighted-value (dialog/current model))) "the selection stays on Not now")
  (for _ 0 8 (press model :page-up))
  (check (= first-screen (screen model)) "PgUp goes back to the top")
  (press model :escape)
  (set home/admin-call was))

(deftest "/import's preview scrolled with PgDn opens on a plan line's start, the rows above counted over them"
  (def was home/admin-call)
  (def plan (string "import: /tmp/fakeagent (dry run — nothing written)\n"
                    "summary: 9 to import · 0 skipped · 0 conflicts · 0 errors\n"
                    (string/join (seq [i :range [0 9]]
                                   (string "  [skills] would import /tmp/fakeagent/.claude/skills-" i
                                           " → ~/linked-skills/claude-skills-" i " — 1 skill, read where it is, every file of it as it stands"))
                                 "\n")
                    "\nreport: /tmp/fakeagent/import-report.json"))
  (set home/admin-call (fn [model op args then] (then model plan false)))
  (def model (frame-model 100 20))
  (run-line model "/import /tmp/fake")
  (frame/compose-frame model)
  (defn shown [] (map |(string/join (map (fn [sg] (sg :text)) $)) (dialog/summary-shown (dialog/current model))))
  (check (string/find "more line" (last (shown))) (string/format "the plan is cut: %j" (shown)))
  (var at-end false)
  (for _ 0 12
    (press model :page-down)
    (frame/compose-frame model)
    (def rows (shown))
    (def text (filter |(not (string/has-prefix? "…" $)) rows))
    (check (not (peg/match ~(* "   ") (first text))) (string/format "the window opens on a line's start: %j" rows))
    (when (not (string/find "more line" (string/join rows "\n")))
      (set at-end true)
      (check (string/find "lines above: pgup shows them" (first rows)) (string/format "the count of the rows above comes first: %j" rows))))
  (check at-end "PgDn reaches the end")
  (press model :escape)
  (set home/admin-call was))

(deftest "an unsent fork's refusals fit whole on the status row at 80 columns"
  (stub)
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (put model :standby-fork @{"id" "s-home" "parent_id" "s-up" "message_count" 0 "unsent" true})
  (each [line verb] [["/export" "export"] ["/evict" "evict"] ["/undo" "undo"]]
    (run-line model line)
    (check (= (status-said model) (string/trim (status-shown model)))
           (string line " is not cut: " (status-shown model)))
    (check (string/has-prefix? (string "Nothing to " verb " yet") (status-said model)) (status-said model))))

(deftest "/profile -h create opens create's help, and help -h opens the verb list"
  (def model (frame-model 100 30))
  (each line ["/profile -h create" "/profile --help create" "/profile create -h"]
    (run-line model line)
    (check (= "/profile help create" (get (dialog/current model) :title)) line)
    (dialog/set-dialog model nil))
  (each line ["/profile help -h" "/profile -h"]
    (run-line model line)
    (check (= "/profile help" (get (dialog/current model) :title)) line)
    (dialog/set-dialog model nil))
  (run-line model "/profile -h zz")
  (check (nil? (dialog/current model)) "no answer sheet for a verb nobody has")
  (check (string/has-prefix? "No verb named “zz”" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (check (string/has-prefix? "usage: nodecode profile create" (profiles/profile-command ["-h" "create"]))
         "the command line reads the verb past the flag too"))

(deftest "/profile ? opens the verb list, as ? asks for usage on every other command"
  (def model (frame-model 100 30))
  (each line ["/profile ?" "/profile  ? "]
    (run-line model line)
    (check (= "/profile help" (get (dialog/current model) :title)) line)
    (check (not (string/find "No verb" (status-said model))) (status-said model))
    (dialog/set-dialog model nil)))

(deftest "/profile VERB ? opens that verb's help, as VERB -h does"
  (def model (frame-model 100 30))
  (each verb ["use" "switch" "delete" "list" "create"]
    (run-line model (string "/profile " verb " ?"))
    (check (= (string "/profile help " verb) (get (dialog/current model) :title))
           (string/format "/profile %s ? -> %j" verb (status-said model)))
    (dialog/set-dialog model nil)
    (history/replace-composer-text model ""))
  (run-line model "/profile ? use")
  (check (= "/profile help use" (get (dialog/current model) :title)) "/profile ? use")
  (dialog/set-dialog model nil)
  (run-line model "/profile use ? x")
  (check (nil? (dialog/current model)) "a verb's help takes the verb alone")
  (check (string/find "takes nothing after it" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/profile create --blnk x names the misspelled option, not the NAME after it"
  (def model (frame-model 100 30))
  (run-line model "/profile create --blnk x")
  (check (= "/profile: create has no option “--blnk” (did you mean “--blank”?): /profile help create shows its usage"
            (status-said model)) (status-said model))
  (check (not (find |(= "x" ($ :name)) (profiles/profiles))) "nothing created")
  (history/replace-composer-text model "")
  (run-line model "/profile use --x")
  (check (= "/profile: use has no option “--x”: /profile help use shows its usage" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/context takes the names its list shows: standing prompt, over time"
  (def st (store/open (util/path-join home-dir "ctx-names.jsonl")))
  (def sid "s-ctx-names")
  (store/append st sid "session.created" @{"cwd" home-dir})
  (store/append st sid "turn.started" @{"input" "hi"} :turn-id "t-a")
  (store/append st sid "turn.input_committed" @{"role" "user" "content" [@{"type" "text" "text" "hello"}]} :turn-id "t-a")
  (store/append st sid "turn.completed" @{} :turn-id "t-a")
  (store/append st sid "turn.usage" @{"input-tokens" 900 "cached-input-tokens" 0 "voided" false} :turn-id "t-a")
  (each word ["standing prompt" "Standing" "prompt"]
    (check (= "prompt" ((context/context-answer st sid word :system "s" :tools []) "part")) word))
  (each word ["over time" "OVER  time" "time"]
    (def a (context/context-answer st sid word :system "s" :tools []))
    (check (and (a "over_time") (string/find "1 round" (a "text"))) word))
  (check (string/find "prompt, tools, history or time" ((context/context-answer st sid "free") "text")))
  # Typed, over time opens the step its row opens, not a line of text.
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"over_time" true "text" "round 1  5.2k\nround 2  6.0k"})})
  (def model (frame-model))
  (run-line model "/context over time")
  (check (= "Context / over time" (get (dialog/current model) :title)) (string/format "%j" (get (dialog/current model) :title)))
  (dialog/set-dialog model nil))

(deftest "/import of a path that is not there says why, its paths giving way to fit a narrow window"
  (def was home/admin-call)
  (def long "/tmp/claude-0/s/277907002467/scratchpad/agents/r26b/home/fakeagent/.claude")
  (set home/admin-call (fn [model op args then]
                         (then model (string "no home at " long " extra words here: nothing is there; did you mean " long
                                             "? the words after it are not part of a path") true)))
  (def model (frame-model 60 16))
  (run-line model (string "/import " long " extra words here"))
  (def said (status-said model))
  (check (string/has-prefix? "No agent home at “/…/" said) said)
  (check (string/find "/.claude extra words here”: nothing" said) (string "the words typed after the path stay whole: " said))
  (check (string/find "did you mean /…/" said) said)
  (check (string/find ".claude? the words after it are not part of a path" said) said)
  (check (not (string/find "/tmp/claude-0" said)) (string "the path is not said whole twice: " said))
  (history/replace-composer-text model "")
  (set home/admin-call was))

(deftest "header: on a narrow window the title is cut through a word before it falls far short of its room beside the lane"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 100 12))
  (put model :session-title "Generate markdown with long unbreakable content")
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (put (model :state) :session-usage @{:input 5300 :output 0 :cached 0 :cost-known true :cost 0.02})
  (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
  (each w (range 23 34)
    (frame/update model (msg/window-size w 12))
    (def h (or (find |(string/find "/1M" $) (array/slice (map mouse/plain-frame-row (frame/compose-frame model)) 0 3)) ""))
    (def gap (when-let [m (peg/match ~(* (any " ") (to "…") "…" (<- (any " ")) (to "/1M")) h)] (length (first m))))
    (check (and gap (<= gap 4)) (string/format "%d: the title fills its room: %q" w h)))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "a short window shows a refusal under the draft it kept, on the row under the draft"
  (each [w h] [[80 12] [80 13] [60 10] [40 12] [30 7] [20 6]]
    (def model (frame-model w h))
    (run-line model "/nosuch")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def at (find-index |(string/find "> /nosuch" $) rows))
    (check at (string/format "%dx%d: the draft kept: %q" w h rows))
    (check (and at (string/has-prefix? "Unknown" (string/trim (get rows (inc at) ""))))
           (string/format "%dx%d: the refusal under it: %q" w h rows))
    (check (= h (length rows)) (string/format "%dx%d: the frame keeps its rows" w h))))

(deftest "a short window's one composer row keeps its mark for the draft below when the draft's first row reaches the right edge"
  (each w (range 30 61)
    (def model (frame-model w 10))
    # The band's rows hold the transcript: the draft keeps to one row.
    (ig/ingest-submitted-prompt (model :state) (string/join (seq [i :range [0 14]] (string "earlier line " i)) "\n"))
    (frame/render-state model)
    (type-string model "this is a long single line draft that will need to wrap across several rows in the composer box")
    (frame/update model (msg/key "a" :mod msg/mod-ctrl))
    (def row (find |(string/find "> this" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    # One line, none of it wholly below: an … says it goes on.
    (check (and row (peg/match ~(* (thru "…") (any " ") -1) row)) (string/format "%d: the marker shows: %q" w row))))

(deftest "a slash command refuses a choice it lacks in one sentence, and offers a near one"
  (check (= "/cron has no choice named “zz”: it takes jobs, show ID or remove ID."
            (verbs/no-choice-text "cron" "zz" ["jobs" "show ID" "remove ID"]))
         "no near choice: the list alone")
  (check (= "/cron has no choice named “shw”: did you mean “show”? It takes jobs, show ID or remove ID."
            (verbs/no-choice-text "/cron" "shw" ["jobs" "show ID" "remove ID"]))
         "a near choice by its first word; the slash is the command's once")
  (check (= "/kilo accounts has no choice named “Lst”: did you mean “list”? It takes list or use NAME."
            (verbs/no-choice-text "kilo accounts" "Lst" ["list" "use NAME"]))
         "a word in any case finds its choice, and is shown as typed")
  (check (= "/prs has no choice named “x”: it takes poll." (verbs/no-choice-text "prs" "x" ["poll"]))
         "one choice")
  (check (= "/wake has no choice named “o”: did you mean “on” or “off”? It takes on, off, now or status."
            (verbs/no-choice-text "wake" "o" ["on" "off" "now" "status"]))
         "a start two choices share names those two, as a built-in's refusal does"))

(deftest "/status at 56x18 drops a cell's kind whole before it cuts its version"
  (def screen (status-screen 56 18 "channel-kit 0.1.0 peripheral LOADED\nchannel-telegram 0.1.0 peripheral LOADED\nchannel-slack 0.1.0 peripheral LOADED\n"))
  (def kit (find |(string/find "channel-kit" $) (string/split "\n" screen)))
  (check (and kit (string/find "loaded · 0.1.0" kit)) (string/format "the version whole: %q" kit))
  (check (not (string/find "0…" (or kit ""))) (string/format "never cut to 0…: %q" kit))
  (check (not (string/find "…" (or kit ""))) (string/format "what is dropped is whole parts: %q" kit)))

(deftest "/undo and /redo while a turn runs say so in the TUI's words and keep the line typed"
  (def model (frame-model))
  (def lane-was commands/lane-call)
  (var asked 0)
  (var answer nil)
  (set commands/lane-call (fn [model cmd then &] (++ asked) (when answer (then model answer))))
  (put model :turn-in-flight "t-run")
  (each verb ["undo" "redo"]
    (run-line model (string "/" verb))
    (check (= (string "A turn is running: Esc stops it, then /" verb) (status-said model)) (status-said model))
    (check (= (string "/" verb) (string/trim (editor/value (model :editor)))) "the line typed is kept")
    (history/replace-composer-text model ""))
  (check (zero? asked) "the gateway is not asked while the turn runs")
  # The turn begun as the line went: the gateway's refusal reads the same.
  (put model :turn-in-flight nil)
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (set answer @{"status" "rejected" "code" "turn_in_progress" "message" "a turn is in flight; cancel or await it first"})
  (run-line model "/undo")
  (check (= "A turn is running: Esc stops it, then /undo" (status-said model)) (status-said model))
  (check (= "/undo" (string/trim (editor/value (model :editor)))) "kept after the gateway's refusal too")
  (history/replace-composer-text model "")
  (history/replace-composer-text model "")
  (set commands/lane-call lane-was))

(deftest "/fork under a long title keeps its instruction whole: the title gives way"
  (stub)
  (def was-switch home/switch-to)
  (set home/switch-to (fn [model sid] (prompt-stash/end-move model)))
  (set answers @{["POST" "/api/gateway/sessions"] (fn [body] @{"session_id" (body "session_id")})})
  (def title "A rather long session name that explains exactly what this experiment")
  (each [w h] [[80 24] [56 20] [44 20]]
    (def model (frame-model w h))
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (put model :session-title title)
    (run-line model "/fork")
    (def shown (status-shown model))
    (check (string/has-suffix? "send a prompt to keep it" shown) (string w "x" h ": " shown))
    (check (not (string/find "…" (string/slice shown (- (length shown) 30)))) "the instruction is not cut")
    # In the unsent fork, /fork says why it has nothing to do in full.
    (put model :standby-fork @{"id" "s-new" "parent_id" "s-home" "message_count" 0 "unsent" true})
    (put-in model [:client :session-id] "s-new")
    (run-line model "/fork")
    (def again (status-shown model))
    (when (>= w 56)
      (check (and (string/has-prefix? "Nothing to fork yet" (string/trim again)) (not (string/find "…" again)))
             (string w "x" h ": " again))))
  (set home/switch-to was-switch))

(deftest "/context or /btw in an unsent fork keeps it, as the gateway does: leaving it drops nothing, and the list shows it kept"
  (each line ["/context" "/btw what did we decide?"]
    (stub)
    # /btw asks with :seconds.
    (set home/api-call (fn [model method path body then & _]
                         (array/push calls [method path body])
                         (then model (let [a (answers [method path])] (if (function? a) (a body) (or a @{}))))))
    (def was commands/api-call)
    (set commands/api-call home/api-call)
    (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "pending" true})
                   ["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})
                   ["POST" "/api/gateway/btw"] (fn [body] @{"text" "we decided"})})
    (def model (frame-model 100 30))
    # A session with a turn: /btw asks over its turns (a fork shows its parent's).
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (put model :standby-fork {"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
    (run-line model "/rename Fourth")
    (run-line model line)
    (check (not (m/unsent-fork? model)) (string line ": the fork is kept"))
    (def listed (commands/with-standby-fork model @[@{"id" "s-up" "title" "Forky" "depth" 0 "turn_count" 3}]))
    (check (not (find |(= "s-home" ($ "id")) listed)) (string line ": the list shows it as the gateway does, no unsent row of its own"))
    (when (dialog/current model) (press model :escape))
    (run-line model "/undo")
    (check (not (string/find "kept once you send a prompt" (status-said model))) (string line ", /undo: " (status-said model)))
    (set commands/api-call was)
    (commands/switch-to model "s-up")
    (check (not (string/find "nothing was kept" (status-said model))) (string line ", leaving: " (status-said model))))
  (stub))

(deftest "/status at 56 columns: the labels give way to the facts, a long label cut to the column"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then]
                            (then model {"response" {"version" "0.9.1-janet.757.gaf7860ffa" "pid" 20463 "profile" "default"
                                                     "started_at" (- (os/time) 70) "turns" 0 "tasks" 3
                                                     "cells" "channel-kit 0.1.0 peripheral LOADED\nchannel-telegram 0.1.0 peripheral LOADED"}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call
       (fn [model method path body then]
         (then model @{"range" "today" "totals" @{"cost_usd" 0.006 "calls" 3 "sessions" 1 "turns" 1 "failed_turns" 0 "cached_share" 0.836}})))
  (each w [56 100]
    (def model (frame-model w 50))
    (commands/open-status-dialog model)
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "0.9.1-janet.757.gaf7860ffa" screen) (string w ": the version whole: " screen))
    (check (string/find "requests to a model" screen) (string w ": a stat's words whole: " screen))
    (check (string/find "channel-telegram " screen) (string w ": the cell's name whole: " screen))
    # The stats' figures stand in one column, a label too long cut to it.
    (def at (seq [l :in (string/split "\n" screen) :when (peg/find '(+ "Model calls" "First word") l)]
              (text/display-width (first (peg/match '(<- (* (to (* (some " ") (+ "3" "-") (+ -1 " "))) (some " "))) l)))))
    (check (and (= 2 (length at)) (= (at 0) (at 1))) (string/format "%d: the figures line up %j: %s" w at screen))
    (press model :escape))
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/status: a costliest session's spend sits under its table's header, however long its title"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" ""}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call
       (fn [model method path body then]
         (then model @{"range" "today" "totals" @{"cost_usd" 0.006 "calls" 3 "sessions" 1 "turns" 1}
                       "sessions" @[@{"id" "s-1" "title" "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi"
                                      "cost_usd" 0.006 "folder" "/home/u/home/work" "ms" 15000}]})))
  (each w [56 60 100]
    (def model (frame-model w 50))
    (commands/open-status-dialog model)
    (def lines (map mouse/plain-frame-row (frame/compose-frame model)))
    (defn col [line word] (when-let [at (string/find word line)] (text/display-width (string/slice line 0 at))))
    (def header (some |(col $ "spend · folder · time") lines))
    (def value (some |(when (string/find "alpha" $) (col $ "$0.006")) lines))
    (check (and header (= header value)) (string/format "%d: the session's spend under its header (%j, %j): %s" w header value (string/join lines "\n")))
    (press model :escape))
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/status in a one-row body shows a fact, never a heading alone, and the arrows step past the headings"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then]
                            (then model {"response" {"version" "0.9.1-janet.757.gaf7860ffa" "pid" 1 "profile" "default"
                                                     "cells" "channel-kit 0.1.0 peripheral LOADED"}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call (fn [model method path body then] (then model @{"range" "today" "totals" @{}})))
  (def model (frame-model 80 6))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (commands/open-status-dialog model)
  (defn body [] (let [rows (map mouse/plain-frame-row (frame/compose-frame model))
                      at (find-index |(string/find "Status" $) rows)]
                  (string/trim (string/replace "█" "" (rows (inc at))))))
  (check (string/has-prefix? "Version" (body)) (string "the first fact, not 'Runtime': " (body)))
  (def seen @[(body)])
  (repeat 8 (press model :down) (array/push seen (body)))
  (check (not (find |(index-of $ ["Runtime" "Cells" "Today"]) seen)) (string/format "no heading alone going down: %q" seen))
  (check (find |(string/has-prefix? "channel-kit" $) seen) (string/format "the cell is reached: %q" seen))
  (def up @[])
  (repeat 8 (press model :up) (array/push up (body)))
  (check (not (find |(index-of $ ["Runtime" "Cells" "Today"]) up)) (string/format "nor going up: %q" up))
  (check (string/has-prefix? "Version" (last up)) (string/format "back at the top: %q" up))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "an unsent fork's notes keep what to do whole at 56 and 40 columns: leaving it, /rename, /fork, /undo, /evict"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "pending" true})})
  (defn shown [model] (string/join (map string/trim (string/split "\n" (status-shown model))) " "))
  (defn unsent [w h]
    (def model (frame-model w h))
    (put model :standby-fork @{"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
    # The turns it carries from its parent.
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    model)
  # At 56 the name gives way to what became of the fork.
  (def model (unsent 56 20))
  (run-line model "/rename Branch B")
  (commands/switch-to model "s-up")
  (check (= "Left the unsent fork: nothing was kept" (shown model)) (shown model))
  # At 40 a note too long for its row wraps rather than lose its end.
  (def model (unsent 40 16))
  (run-line model "/rename X")
  (check (= "Named: X · kept once you send a prompt" (shown model)) (shown model))
  (each [line verb] [["/fork" "fork"] ["/undo" "undo"] ["/evict" "evict"]]
    (run-line model line)
    (check (= (string "Nothing to " verb " yet: send a prompt first") (shown model)) (string line ": " (shown model))))
  (commands/switch-to model "s-up")
  (check (= "Left the unsent fork: nothing was kept" (shown model)) (shown model))
  (set commands/api-call was)
  # /fork itself, too narrow for any of the title: the instruction alone, whole.
  (def was-switch home/switch-to)
  (set home/switch-to (fn [model sid] (prompt-stash/end-move model)))
  (set answers @{["POST" "/api/gateway/sessions"] (fn [body] @{"session_id" (body "session_id")})})
  (def model (frame-model 40 16))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (put model :session-title "A rather long session name")
  (run-line model "/fork")
  (check (= "Forked: send to keep" (shown model)) (shown model))
  (set home/switch-to was-switch)
  (stub))

(deftest "/status at 40x16: the facts line up, a part goes whole, and no value touches the scrollbar"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call
       (fn [model msg then]
         (then model {"response" {"version" "0.9.1-janet.777.gb807460b1" "pid" 25543 "profile" "default" "started_at" (- (os/time) 70)
                                  "cells" "channel-kit 0.1.0 peripheral LOADED\nchannel-slack 0.1.0 peripheral LOADED\nchannel-telegram 0.1.0 peripheral LOADED\ncron 2.0.0 peripheral LOADED"}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call
       (fn [model method path body then]
         (then model @{"range" "today" "totals" @{"cost_usd" 0.016 "calls" 2 "sessions" 1 "turns" 1 "failed_turns" 0 "cached_share" 0.959}})))
  (def model (frame-model 40 16))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (put model :target @{"provider" "anthropic" "model" "claude-sonnet-5-5"})
  (commands/open-status-dialog model)
  (def seen @{})
  (for _ 0 30
    (each l (map mouse/plain-frame-row (frame/compose-frame model)) (put seen l true))
    (press model :down))
  (def rows (keys seen))
  (def all (string/join rows "\n"))
  (each l rows
    (when-let [at (string/find "█" l)]
      (check (= 32 (in l (dec at))) (string/format "a cell clear beside the bar: %q" l))))
  (check (not (peg/find '(* " · " (some (+ (range "09") ".")) "…") all)) (string "a cell's version goes whole, not cut: " all))
  (check (not (peg/find '(* (some (range "09")) "  " (some (range "az")) "…") all)) (string "a figure's words go whole: " all))
  # Where each fact starts: one column for every row.
  (def starts (seq [l :in rows
                    :when (peg/find '(* (some " ") (+ "Runtime tasks" "Default model" "channel-kit" "channel-tel" "cron")) l)
                    :let [m (peg/match '(<- (* (some " ") (some (if-not "  " 1)) "  " (any " "))) l)]
                    :when m]
                (text/display-width (m 0))))
  (check (and (>= (length starts) 5) (= 1 (length (distinct starts)))) (string/format "the facts start at one column %j: %s" starts all))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "a docked view never ends on a heading whose rows are below it: /status at 80x24, a list's section"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call
       (fn [model msg then]
         (then model {"response" {"version" "1" "pid" 1
                                  "cells" "channel-kit 0.1.0 peripheral LOADED\nchannel-slack 0.1.0 peripheral LOADED\nchannel-telegram 0.1.0 peripheral LOADED\ncron 2.0.0 peripheral LOADED"}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call (fn [model method path body then] (then model @{"range" "today" "totals" @{"cost_usd" 0.01 "calls" 2}})))
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (commands/open-status-dialog model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def footer (find-index |(string/find "esc  close" $) rows))
  (def last-body (last (filter |(not (empty? (string/trim $))) (array/slice rows 0 footer))))
  (check (not= "Today" (string/trim last-body)) (string/format "the view's last row is no bare heading: %q" rows))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api)
  # A list's section heading too: the row is left blank.
  (def d (dialog/open-picker-dialog model "List" @[(dialog/picker-row :label "a" :value 1) (dialog/picker-row :label "b" :value 2)
                                                   (dialog/picker-row :label "c" :value 3) (dialog/picker-row :label "Switch when" :heading true)
                                                   (dialog/picker-row :label "d" :value 4)] nil))
  (def [_ offset visible] (dialog/dialog-body-viewport d 4))
  (check (and (= 0 offset) (= 3 visible)) (string/format "the heading waits for its row: %j" [offset visible]))
  (press model :escape))

(deftest "verb refusals read one way: /CMD: then the verb in lower case, and a name not there is quoted"
  (with-home (fn []
    (def model (frame-model 100 30))
    (def was commands/snapshot-names)
    (set commands/snapshot-names (fn [] @["kept"]))
    (each [line said] [["/profile list extra" "/profile list takes nothing after it (not “extra”)"]
                       ["/profile switch" "/profile: switch takes a NAME: /profile switch NAME"]
                       ["/profile delete nosuchprof" "No profile named “nosuchprof”: /profile lists them"]
                       ["/snapshots switch" "/snapshots: switch takes a NAME: /snapshots switch NAME, or /snapshots fresh"]
                       ["/snapshots delete a b" "/snapshots: delete does not take “b”: /snapshots delete takes one NAME"]
                       ["/gateway setup telegram extra" "/gateway setup telegram takes nothing after it (not “extra”)"]]
      (run-line model line)
      (check (= said (status-said model)) (string line ": " (status-said model)))
      (check (= line (editor/value (model :editor))) (string line " stays on the line"))
      (history/replace-composer-text model ""))
    (set commands/snapshot-names was)
    (check (= "/channels has no channel named “zz”: setup takes telegram" (verbs/no-such-text "channel" "zz" "setup takes telegram" :command "channels")))
    (check (= "pair takes a code: /channels pair CODE" (verbs/missing-word-text "pair" "a code" "/channels pair CODE")))
    (check (= "/kilo has no choice named “zz”: it takes login or status." (verbs/no-choice-text "kilo" "zz" ["login" "status"]))
           "the choice refusal is the same sentence"))))

(deftest "/undo and /redo at the end of their line say so as a note and clear the line"
  (def model (frame-model))
  # A session with turns: the gateway words the end of the line.
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def lane-was commands/lane-call)
  (var answer nil)
  (set commands/lane-call (fn [model cmd then &] (then model answer)))
  (each [verb said] [["redo" "Nothing to redo: no rewind to return to"]
                     ["redo" "Nothing to redo: the turns you left are on another branch · /tree lists every turn"]
                     ["undo" "Nothing to undo: the session is at its start"]]
    (set answer @{"status" "rejected" "code" "noop" "message" (string (string/ascii-lower (string/slice said 0 1)) (string/slice said 1))})
    (run-line model (string "/" verb))
    (check (= said (status-said model)) (status-said model))
    (check (not ((model :composer-status) :error-p)) "a note, not a failure")
    (check (= "" (string/trim (editor/value (model :editor)))) "the line typed is gone")
    (history/replace-composer-text model ""))
  (set commands/lane-call lane-was))

(deftest "/undo of a session's first turn keeps the session on screen: its header, and a line saying it is at its start"
  (def model (frame-model 100 30))
  (def lane-was commands/lane-call)
  (set commands/lane-call (fn [model cmd then &]
                            (then model @{"status" "accepted"
                                          "response" @{"turn_id" "" "undone_prompt" "say hi" "redo_available" true "conflicts" 0}})))
  (defn ev [type payload turn] {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "title" "Main"
                                        "accumulated_frames"
                                        [{"event" (ev "turn.input_committed" {"content" "say hi" "role" "user"} "t1")}
                                         {"event" (ev "turn.started" {"input" "say hi"} "t1")}
                                         {"event" (ev "turn.completed" {} "t1")}]}})
  (run-line model "/undo")
  # The head move's replay: the chain from the start holds no turn.
  (put model :resync-pending true)
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "title" "Main" "accumulated_frames" []}})
  (check (not (paint/home-screen? model)) "no landing: the session still holds its turns")
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Rewound to the start · /redo goes forward, /tree lists every turn" screen) screen)
  (check (string/find "Main" screen) (string "the header names the session: " screen))
  (check (not (string/find "Tip " screen)) "no new-session tip")
  # Another session opened: its landing is its own, once its replay holds no turn.
  (frame/switch-session model "s-other")
  (check (not (paint/home-screen? model)) "none before that")
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true "accumulated_frames" []}})
  (check (paint/home-screen? model) "a new session lands")
  (set commands/lane-call lane-was))

(deftest "PgDn pages a docked list without skipping a row or a table's heading, a report or a picker"
  (each [h selectable] [[10 false] [11 false] [16 false] [10 true] [11 true] [16 true]]
    (def model (frame-model 40 h))
    (def rows @[])
    (var n 0)
    (each sec ["Alpha" "Beta" "Gamma" "Delta" "Eps"]
      (array/push rows (dialog/picker-row :label sec :heading true))
      (repeat (+ 2 (% (length sec) 4))
        (++ n)
        (array/push rows (dialog/picker-row :label (string "r" n) :detail "x" :value (if selectable n)))))
    (def names (map |($ :label) rows))
    (dialog/open-picker-dialog model "Report" rows nil)
    (press model :scroll-home)
    (def seen @[])
    (repeat 8
      (def page (seq [r :in (frame/compose-frame model)
                      :let [w (first (string/split " " (string/trim (string/trimr (mouse/plain-frame-row r) " █")) ))
                            w (if (= w "›") (get (string/split " " (string/triml (string/trim (mouse/plain-frame-row r)) "› ")) 0) w)]
                      :when (index-of w names)] w))
      # Every page goes on from the row after the last one seen: none skipped.
      (when-let [top (first page) at (index-of top names) prev (last seen)]
        (check (<= at (inc (index-of prev names))) (string/format "%d rows: a page after %s starts at %s" h prev top)))
      # A heading shows with its first row.
      (check (not (get (find |(= ($ :label) (last page)) rows) :heading)) (string/format "%d rows: %j ends on a heading" h page))
      (each w page (unless (index-of w seen) (array/push seen w)))
      (press model :page-down))
    (check (deep= (array ;names) seen) (string/format "%d rows %s: every row shows once paged %j" h (if selectable "picker" "report") seen))
    (press model :escape)))

(deftest "/status: a costliest session's value starts in the column every other fact's does, a short title or a long one"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" ""}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (each title ["say hi" "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi"]
    (set commands/api-call
         (fn [model method path body then]
           (then model @{"range" "today" "totals" @{"cost_usd" 0.006 "calls" 3 "sessions" 1 "turns" 1}
                         "sessions" @[@{"id" "s-1" "title" title "cost_usd" 0.006 "folder" "/home/u/home/work" "ms" 15000}]
                         "folders" @[@{"folder" "/home/u/home/work" "cost_usd" 0.006 "sessions" 1 "ms" 15000}]})))
    (each w [56 60 100]
      (def model (frame-model w 50))
      (commands/open-status-dialog model)
      (def lines (map mouse/plain-frame-row (frame/compose-frame model)))
      (defn col [line word] (when-let [at (string/find word line)] (text/display-width (string/slice line 0 at))))
      (def spend (some |(when (string/find "Spend" $) (col $ "$0.006")) lines))
      (def session (some |(when (string/find (string/slice title 0 3) $) (col $ "$0.006")) lines))
      (def folders (some |(col $ "spend · sessions · time") lines))
      (check (and spend (= spend session folders))
             (string/format "%d %s: one value column (%j %j %j): %s" w (string/slice title 0 5) spend session folders (string/join lines "\n")))
      (press model :escape)))
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "a dialog's one-line intro wider than the panel wraps onto the rows it has, not cut: /import at 60 columns"
  (each [w h] [[60 30] [60 12] [100 30]]
    (def model (frame-model w h))
    (ig/ingest-submitted-prompt (model :state) "hello")
    (run-line model "/import")
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "preview first, then apply" screen) (string w "x" h ": the intro whole:\n" screen))
    (check (not (string/find "into this one:…" screen)) (string w "x" h ": not cut"))
    (press model :escape)))

(deftest "/rename of one long word past 64 characters says it was cut to 64 characters, not at a word"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model))
  (run-line model (string "/rename " (string/repeat "a" 91)))
  (check (= (string/repeat "a" 64) (get-in (last calls) [2 "title"])) (get-in (last calls) [2 "title"]))
  (check (string/find "cut to 64 characters" (status-said model)) (status-said model))
  (check (not (string/find "cut at a word" (status-said model))) (status-said model))
  (check (deep= ["ab" :word] (util/clip-words "ab cd" 4)) "a word break is said as one")
  (check (deep= ["ab" nil] (util/clip-words "ab" 4)) "a text that fits is not cut")
  (set commands/api-call was))

(deftest "/profile: Enter on the home running here keeps the roster open and says so in a sentence"
  (with-home (fn []
    (def model (frame-model 60 30))
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) :here)
    (press model :enter)
    (check (= :profiles ((dialog/current model) :kind)) "the roster stays open")
    (check (= :here (dialog/picker-highlighted-value (dialog/current model))) "seated on the same row")
    (check (= (string "Already running here: " (paths/profile-name)) (status-said model)) (status-said model))
    (press model :escape))))

(deftest "a right first word with words after it is refused for those words, in lower case however it was typed"
  (def model (frame-model 100 30))
  (run-line model "/gc SHOW extra")
  (check (= "/gc show takes nothing after it (not “extra”)" (status-said model)) (status-said model))
  (check (= "/gc SHOW extra" (editor/value (model :editor))) "the line comes back as typed")
  (history/replace-composer-text model "")
  (run-line model "/details DEVELOPER x")
  (check (= "/details developer takes nothing after it (not “x”)" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/details foo")
  (check (= "No view named “foo”: /details takes developer or standard" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/Profile Switch")
  (check (= "/profile: switch takes a NAME: /profile switch NAME" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (check (= "/channels status takes nothing after it (not “x”)"
            (verbs/extra-words-text "Status" ["x"] "/channels status takes nothing after it" :command "Channels"))
         "a cell's verb typed in capitals is said in lower case"))

(deftest "/compact with nothing to drop is told \"Nothing to compact\", by the word typed"
  (stub)
  (def model (frame-model))
  (run-line model "/compact")
  (check (= "Nothing to compact yet: the session has no prompt" (status-said model)) (status-said model))
  (run-line model "/compact half")
  (check (= "Nothing to compact yet: the session has no prompt" (status-said model)) "a typed amount too")
  (editor/reset (model :editor))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (put model :standby-fork @{"id" "s-home" "parent_id" "s-up" "message_count" 0 "unsent" true})
  (run-line model "/compact half")
  (check (string/has-prefix? "Nothing to compact yet: " (status-said model)) (string "an unsent fork: " (status-said model)))
  (check (= "/compact half" (editor/value (model :editor))) "an amount typed keeps its line"))

(deftest "/rename to a name another session has saves it and says another session has this name"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "same_name" true})})
  (def model (frame-model))
  (run-line model "/rename Flows main")
  (check (= "Named: Flows main · another session has this name" (status-said model)) (status-said model))
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (run-line model "/rename Flows side")
  (check (= "Named: Flows side" (status-said model)) "a name no other session has says nothing more")
  (set commands/api-call was))

(deftest "/undo of an unnamed session's first turn keeps the name it went by in the header, and the footer's context meter"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] @{"context" @{"total" 3200 "estimated" true}}})
  (def model (frame-model 100 30))
  (def lane-was commands/lane-call)
  (set commands/lane-call (fn [model cmd then &]
                            (then model @{"status" "accepted"
                                          "response" @{"turn_id" "" "undone_prompt" "Run sleep 6 then say done" "redo_available" true "conflicts" 0}})))
  (defn ev [type payload turn] {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "accumulated_frames"
                                        [{"event" (ev "turn.input_committed" {"content" "Run sleep 6 then say done" "role" "user"} "t1")}
                                         {"event" (ev "turn.started" {"input" "Run sleep 6 then say done"} "t1")}
                                         {"event" (ev "turn.usage" {"input-tokens" 5000 "output-tokens" 1 "model" "m-est" "provider" "mock"} "t1")}
                                         {"event" (ev "turn.completed" {} "t1")}]}})
  (check (paint/context-gauge-segs model 20) "the meter shows before the move")
  (run-line model "/undo")
  (put model :resync-pending true)
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "accumulated_frames" []}})
  (home/refresh-context-estimate model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def parts (map first (or (paint/header-status-parts model) [])))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (check (string/find "Run sleep 6 then say done" (first (filter |(string/find "~0.3%/1M" $) rows)))
         (string/format "the header names it by its first prompt: %q" rows))
  (check (find |(= "~0.3%/1M" $) parts) (string/format "its share of the window, not a bare count: %j" parts))
  (check (paint/context-gauge-segs model 20) "the footer's meter stays")
  (set commands/lane-call lane-was))

(deftest "/context over time at 40 and 30 columns: the head drops whole parts and each bar is drawn narrower, never cut"
  (stub)
  (def chart (string "1 round · peak 5.1k · now 5.1k · 0 evictions\n\n"
                     "1     5.1k  ▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇\n"
                     "2     2.6k  ▇▇▇▇▇▇▇▇▇▇··········  ◆ after an eviction"))
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] (if (= "/context time" (body "line"))
                              @{"text" chart}
                              @{"text" "context" "context" context-data}))})
  (each [w h] [[40 16] [30 10]]
    (def model (frame-model w h))
    (run-line model "/context")
    (press model :end) (press model :enter)
    (def screen (let [rows (map mouse/plain-frame-row (frame/compose-frame model))]
                  (array/slice rows (find-index |(string/find "Context / over time" $) rows)
                               (find-index |(string/find "esc  back" $) rows))))
    (def all (string/join screen "\n"))
    (def bars (filter |(string/find "▇" $) screen))
    (check (= 1 (length (distinct (map |(text/display-width (first (peg/match ~(* (to "▇") (<- (some (+ "▇" "·")))) $))) bars))))
           (string w ": the bars end in one column:\n" all))
    (check (not (string/find "…" all)) (string w ": nothing cut with a mark:\n" all))
    (check (find |(string/find "1 round · peak 5.1k" $) screen) all)
    (check (find |(string/find "1     5.1k  ▇" $) screen) all)
    (check (find |(string/find "◆" $) screen) (string w ": the eviction's mark stays:\n" all))
    (press model :escape) (press model :escape)))

(deftest "/context with a part named, then words, refuses those words, the part in lower case"
  (def st (store/open (util/path-join home-dir "ctx-extra.jsonl")))
  (def sid "s-ctx-extra")
  (store/append st sid "session.created" @{"cwd" home-dir})
  (each [typed said] [["TOOLS extra" "/context tools takes nothing after it (not “extra”)"]
                      ["over time x y" "/context over time takes nothing after it (not “x” “y”)"]
                      ["standing prompt z" "/context standing prompt takes nothing after it (not “z”)"]]
    (def a (context/context-answer st sid typed :system "s" :tools []))
    (check (a "refused") typed)
    (check (= said (a "text")) (a "text")))
  (check (string/find "no part by that name" ((context/context-answer st sid "bogus extra") "text")) "no part named first: as before")
  (store/close st)
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] @{"refused" true "text" "/context tools takes nothing after it (not “extra”)"}})
  (def model (frame-model))
  (run-line model "/Context TOOLS extra")
  (check (= "/Context TOOLS extra" (string/trim (editor/value (model :editor)))) (editor/value (model :editor)))
  (check (= "/context tools takes nothing after it (not “extra”)" (status-said model)) (status-said model))
  (check (get-in model [:composer-status :error-p]) "said as a refusal"))

(deftest "/profile show X is refused for its words under the verb typed, show, not list"
  (def model (frame-model 100 30))
  (run-line model "/profile Show nosuch")
  (check (= "/profile show takes nothing after it (not “nosuch”)" (status-said model)) (status-said model))
  (check (= "/profile Show nosuch" (editor/value (model :editor))) "the line comes back as typed")
  (history/replace-composer-text model "")
  (run-line model "/profile list nosuch")
  (check (= "/profile list takes nothing after it (not “nosuch”)" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/context or /btw in an unnamed unsent fork leaves it unsent: /undo answers as before, and leaving says nothing was kept"
  (each line ["/context" "/btw what did we decide?"]
    (stub)
    (set home/api-call (fn [model method path body then & _]
                         (array/push calls [method path body])
                         (then model (let [a (answers [method path])] (if (function? a) (a body) (or a @{}))))))
    (def was commands/api-call)
    (set commands/api-call home/api-call)
    (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})
                   ["POST" "/api/gateway/btw"] (fn [body] @{"text" "we decided"})
                   # Stored by the /context, a name lists it: kept from then on.
                   ["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
    (def model (frame-model 100 30))
    # A session with a turn: /btw asks over its turns (a fork shows its parent's).
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (put model :standby-fork @{"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
    (run-line model "/undo")
    (def before (status-said model))
    (run-line model line)
    (check (m/unsent-fork? model) (string line ": the fork is still unsent"))
    (when (dialog/current model) (press model :escape))
    (run-line model "/undo")
    (check (= before (status-said model)) (string line ", /undo: " (status-said model)))
    (run-line model "/rename Kept")
    (check (not (m/unsent-fork? model)) (string line ": named once stored, it is kept"))
    (def left (frame-model 100 30))
    (ig/ingest-submitted-prompt (left :state) "hi" :prompt-id "c-1")
    (put left :standby-fork @{"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
    (run-line left line)
    (when (dialog/current left) (press left :escape))
    (commands/switch-to left "s-up")
    (check (string/find "nothing was kept" (status-said left)) (string line ", leaving: " (status-said left)))
    (set commands/api-call was))
  (stub))

(deftest "/import's confirm over a session keeps its rows and its key row at every height"
  (def was home/admin-call)
  (def plan (string "import: Claude Code (dry run — nothing written)\n"
                    "summary: 3 to import · 0 skipped · 0 conflicts · 0 errors\n"
                    "  [skills] would import ~/.claude/skills → linked-skills/claude-skills — 1 skill, read where it is\n"
                    "  [skills] would import ~/.claude/skills/synced/1d412a4b-c8c4-4bc5-9bf6-a76f2473bf7c_9bf5742c-a9c4-4d55-b40a-f6ac3e75c9b3 → linked-skills/claude-skills-synced-1d412a4b-c8c4-4bc5-9bf6-a76f2473bf7c-9bf5742c-a9c4-4d55-b40a-f6ac3e75c9b3 — 16 skills, read where they are\n"
                    "  [sessions] would import projects/-home-user-nodecode/cc647d3d-4272-5e88-992e-1f80bd32a0f2.jsonl → claude-cc647d3d-4272-5e88-992e-1f80bd32a0f2 — 66 exchanges, 1 prompt without an answer dropped: <task-notification>\n"
                    "report: /tmp/x/home/import/report-2026-12-20T10-07-41.280Z.txt"))
  (set home/admin-call (fn [model op args then] (then model plan false)))
  (each h [26 30 32 34 36 45]
    (def model (frame-model 100 h))
    (each t ["say ok" "Ok."] (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text t :text-rev 0}))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size 100 h))
    (run-line model "/import ~/.claude")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def text (string/join rows "\n"))
    (each want ["Import  land it as planned" "Not now" "enter  select"]
      (check (find |(string/find want $) rows) (string/format "100x%d shows %s:\n%s" h want text)))
    (press model :escape))
  (set home/admin-call was))

(deftest "/import names AGENT in its usage, and an agent with no home here is refused in one sentence"
  (check (string/has-prefix? "Usage: /import [AGENT|FOLDER|OWNER/REPO] · " (slash/usage-text "import")) (slash/usage-text "import"))
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then] (then model "no Codex home here: looked for ~/.codex/" true)))
  (def model (frame-model 100 30))
  (run-line model "/import codex")
  (check (= "No Codex home here: looked for ~/.codex/" (status-said model)) (status-said model))
  (check (= "/import codex" (editor/value (model :editor))) "the line stays to fix")
  (history/replace-composer-text model "")
  (set home/admin-call was))

(deftest "/context at 30x10 pages its figures with PgDn while the arrows walk the parts"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] @{"text" "context" "context" (merge context-data {"window_line" "default window · evicts at 80% (160k)"})})})
  (def model (frame-model 30 10))
  (put model :target @{"provider" "anthropic" "model" "claude-sonnet" "effort" "medium"})
  (put-in model [:state :session-usage] @{:input 50 :cached 2000 :cost-known true :cost 0.01})
  (run-line model "/context")
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def first-screen (screen))
  (check (string/find "pgdn" first-screen) (string "the marker names the key: " first-screen))
  (check (not (string/find "evicts at" first-screen)) "the window's line is cut at first")
  (var seen first-screen)
  (for _ 0 8 (press model :page-down) (set seen (string seen "\n" (screen))))
  (check (string/find "evicts at" seen) (string "PgDn shows the window's line: " seen))
  (check (string/find "this session" seen) (string "and the spend: " seen))
  (def sel ((dialog/current model) :selection))
  (press model :down)
  (check (not= sel ((dialog/current model) :selection)) "Down still walks the parts")
  (press model :escape))

(deftest "/rename in a session named only by its first prompt opens an empty field, a fork's own first prompt included"
  (def model (frame-model))
  (def state (model :state))
  # A fork: its parent's turn, the line, then its own first prompt, which named it.
  (ig/ingest-message-fact state "user" "say ok in one word" :turn-id "t1")
  (ig/ingest-fork-point state :title "Flows main" :turns 1)
  (ig/ingest-message-fact state "user" "say fig  in one word" :turn-id "t2")
  (put model :session-title "say fig in one word")
  (run-line model "/rename")
  (check (= "Rename session" (get (dialog/current model) :title)) "the field opens")
  (check (= "" (get (dialog/current model) :input)) (string "the prompt is no name to type onto: " (get (dialog/current model) :input)))
  (press model :escape)
  # The parent's first prompt names nothing here: a fork named so keeps it.
  (put model :session-title "say ok in one word")
  (run-line model "/rename")
  (check (= "say ok in one word" (get (dialog/current model) :input)) "a name other than its own first prompt is pre-filled")
  (press model :escape)
  (put model :session-title "Fig fork")
  (run-line model "/rename")
  (check (= "Fig fork" (get (dialog/current model) :input)) "a name given is pre-filled")
  (press model :escape))

(deftest "/context at 30x10 paged to its end says the rows above whole, its key with it"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] @{"text" "context" "context" (merge context-data {"window_line" "default window · evicts at 80% (160k)"})})})
  (def model (frame-model 30 10))
  (put model :target @{"provider" "anthropic" "model" "claude-sonnet" "effort" "medium"})
  (put-in model [:state :session-usage] @{:input 50 :cached 2000 :cost-known true :cost 0.01})
  (run-line model "/context")
  (for _ 0 8 (frame/compose-frame model) (press model :page-down))
  (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
  (def marker (find |(string/has-prefix? "… " $) rows))
  (check (and marker (peg/match ~(* "… " :d+ (? (+ " lines" " line")) " above" (? (+ ": pgup shows them" " · pgup")) -1) marker))
         (string/format "%j\n%s" marker (string/join rows "\n")))
  (press model :escape))

(deftest "/profile: a narrow roster drops a home's folder with its state, never the folder in the state's place"
  (def was (paths/home))
  (def h (util/path-join was "scratch" "r34a" "home"))
  (util/mkdirp h)
  (paths/set-home! h)
  (defer (paths/set-home! was)
    (each [w rows] [[40 16] [34 12] [30 10]]
      (def model (frame-model w rows))
      (run-line model "/profile")
      (def screen (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (def text (string/join screen "\n"))
      (def here (find |(string/find "* home" $) screen))
      (check (and here (not (string/find "/" here))) (string/format "%dx%d: the folder shows only beside the state\n%s" w rows text))
      (check (not (some |(string/find "~/.no…" $) screen)) (string/format "%dx%d: a short folder is never cut\n%s" w rows text))
      (press model :escape))))

(import /nodecode/tui/exit-guard :as eg)

(deftest "/exit with a turn running asks a second /exit, as ctrl+q does"
  (var now 100)
  (eg/set-clock! (fn [] now))
  (defn quits? [cmd] (and (function? cmd) (msg/is? (cmd) :quit)))
  (def model (frame-model 80 24))
  (def ed (model :editor))
  (put model :turn-in-flight "t-run")
  (editor/insert ed "/exit")
  (check (not (quits? ((frame/update model (msg/key :enter)) 1))) "the first /exit does not quit")
  (check (= "A turn is running: /exit again to quit and stop it" (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text]))
  (check (= "/exit" (editor/value ed)) "the line comes back, to send again")
  (+= now 0.5)
  (check (quits? ((frame/update model (msg/key :enter)) 1)) "Enter on it again quits")
  (put model :exit-armed-at nil)
  (editor/reset ed)
  (editor/insert ed "/quit")
  (frame/update model (msg/key :enter))
  (check (= "A turn is running: /quit again to quit and stop it" (get-in model [:composer-status :text]))
         "the alias typed is the one named")
  (frame/update model (msg/key "x" :text "x"))
  (check (not (eg/armed? model)) "editing the line disarms it")
  (put model :turn-in-flight nil)
  (editor/reset ed)
  (editor/insert ed "/exit")
  (check (quits? ((frame/update model (msg/key :enter)) 1)) "with no turn running /exit quits at once")
  (eg/set-clock! nil))

(deftest "a lone // sends nothing and keeps the line, while //text goes as text"
  (def model (frame-model 60 24))
  (array/clear sent)
  (type-string model "//")
  (check (nil? ((press model :enter) 1)) "nothing to run")
  (check (= "Nothing after //: type the text to send after it" (status-said model)) (status-said model))
  (check (= "//" (editor/value (model :editor))) "the line is kept")
  (check (empty? sent) "no turn starts")
  (type-string model "x")
  (def cmd ((press model :enter) 1))
  (check (= "" (editor/value (model :editor))) "//x goes")
  (check (function? cmd) "as a turn"))

(deftest "/btw on a session with no turns says so before any pane opens, the question kept"
  (stub)
  (def model (frame-model 100 24))
  (run-line model "/btw what is this")
  (check (nil? (dialog/current model)) "no pane opens")
  (check (empty? calls) "the organism is not asked")
  (check (= "Nothing to ask about yet: /btw answers over this session's turns, and it has none" (status-said model))
         (status-said model))
  (check (= "/btw what is this" (editor/value (model :editor))) "the question stays in the composer")
  (history/replace-composer-text model ""))

(deftest "/status: one long session title does not push every fact far from its label"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "0.9.1" "profile" "home" "pid" 1 "cells" ""}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call
       (fn [model method path body then]
         (then model @{"range" "today" "totals" @{"cost_usd" 0.006 "calls" 3 "sessions" 1 "turns" 1}
                       "sessions" @[@{"id" "s-1" "title" "the quick brown fox jumps over the lazy dog and keeps running"
                                      "cost_usd" 0.006 "folder" "/home/u/work" "ms" 15000}]})))
  (each w [60 100]
    (def model (frame-model w 40))
    (commands/open-status-dialog model)
    (def lines (map mouse/plain-frame-row (frame/compose-frame model)))
    (def version (find |(string/find "Version" $) lines))
    (def gap (- (string/find "0.9.1" version) (+ (string/find "Version" version) (length "Version"))))
    (check (< gap 20) (string/format "%d: the version %d columns from its label: %q" w gap version))
    (check (find |(string/find "the quick" $) lines) (string w ": the title still shows, cut to the column"))
    (press model :escape))
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "/profile: a narrow roster keeps a home's state in the column the other homes' states start in"
  (with-home (fn [] (each [w h want] [[34 12 "* home     running"] [40 16 "* home     running here"]]
    (def model (frame-model w h))
    (run-line model "/profile")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def line (find |(string/find "* home" $) rows))
    (def other (find |(string/find "  default  boots" $) rows))
    (check (and line other (string/find want line) (= (text/display-width (string/slice line 0 (string/find "running" line)))
                              (text/display-width (string/slice other 0 (string/find "boots" other)))))
           (string/format "%dx%d: %j\n%s" w h line (string/join rows "\n")))
    (press model :escape)))))

(deftest "/import of a folder reads it as the folder it is, named so"
  (def was home/admin-call)
  (def asked @[])
  (set home/admin-call (fn [model op args then] (array/push asked (get-in args [0 "source"]))))
  (def model (frame-model 100 30))
  (run-line model "/import test/..")
  (check (= (os/realpath (os/cwd)) (first asked)) (string "the folder itself goes to the import: " (first asked)))
  (check (= (string "Reading " (util/home-abbreviated (os/realpath (os/cwd))) "…") (status-said model)) (status-said model))
  (set home/admin-call was))

(deftest "/gc reset says what it reset in a sentence"
  (def model (frame-model 100 30))
  (run-line model "/gc reset")
  (check (= "Collection counters reset: counting the stalls again from now" (status-said model)) (status-said model)))

(deftest "/profile help VERB refuses words past the verb, as the verb itself does"
  (with-home (fn []
    (def model (frame-model 100 30))
    # Said in the words typed: no `help' the user never wrote.
    (each [line lead] [["/profile help switch extra" "help switch"] ["/profile switch --help extra" "switch --help"]
                       ["/profile --help switch Extra" "--help switch"] ["/profile use -h x" "use -h"] ["/profile use ? x" "use ?"]]
      (run-line model line)
      (def word (last (string/split " " line)))
      (check (= (string "/profile " lead " takes nothing after it (not “" word "”)") (status-said model))
             (string line ": " (status-said model)))
      (check (= line (editor/value (model :editor))) (string line " stays on the line"))
      (check (nil? (dialog/current model)) "no help pane opens")
      (history/replace-composer-text model ""))
    (run-line model "/profile help switch")
    (check (dialog/current model) "the verb alone opens its help")
    (press model :escape))))

(deftest "a fork of a session after an /evict reads the parent's held count, ~ and all, not the round the eviction came after"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (stub)
  (def was home/switch-to)
  (set home/switch-to (fn [model sid] (frame/switch-session model sid)))
  (set answers @{["POST" "/api/gateway/sessions"] (fn [body] @{"session_id" (body "session_id")})})
  (def model (frame-model 100 30))
  (defn ev [type payload turn] {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (def frames [{"event" (ev "turn.input_committed" {"content" "one" "role" "user"} "t1")}
               {"event" (ev "turn.started" {"input" "one"} "t1")}
               {"event" (ev "turn.completed" {} "t1")}
               {"event" (ev "turn.input_committed" {"content" "two" "role" "user"} "t2")}
               {"event" (ev "turn.started" {"input" "two"} "t2")}
               {"event" (ev "turn.usage" {"input-tokens" 5000 "output-tokens" 1 "model" "m-est" "provider" "mock"} "t2")}
               {"event" (ev "turn.completed" {} "t2")}
               {"event" (ev "context.evicted" {"turns" ["t1"] "evicted-tokens" 800} "t2")}])
  (defn replay [] (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                                        "accumulated_frames" frames}}))
  (replay)
  # The /evict's count, as the parent holds it.
  (put-in model [:state :context-usage :estimate] 4200)
  (check (find |(= "~0.4%/1M" $) (map first (paint/header-status-parts model))) "the parent reads its held count")
  (run-line model "/fork")
  (array/clear calls)
  (replay)
  (def parts (map first (or (paint/header-status-parts model) [])))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (set home/switch-to was)
  (check (m/unsent-fork? model) "the fork is open, unsent")
  (check (find |(= "~0.4%/1M" $) parts) (string/format "the fork reads its parent's held count: %j" parts))
  (check (not (find |(= "/api/gateway/slash" ($ 1)) calls)) "and asks no /context, which would store it"))

(deftest "/import of a folder typed whole names it as typed, though it reaches the folder by a link"
  # Links need os/symlink, which Windows lacks.
  (unless util/windows?
    # macOS's /tmp is a link to /private/tmp: the folder is read as it is,
    # and named as the user typed it.
    (def was home/admin-call)
    (def asked @[])
    (def base (string (os/realpath (os/cwd)) "/build/import-link-test"))
    (os/mkdir (string (os/cwd) "/build"))
    (os/mkdir base)
    (os/mkdir (string base "/real"))
    # The build folder may itself be a link (a worktree's): the folder read
    # is the real one under it.
    (def real-base (os/realpath base))
    (unless (os/stat (string base "/link")) (os/symlink (string base "/real") (string base "/link")))
    (set home/admin-call (fn [model op args then] (array/push asked (get-in args [0 "source"]))))
    (def model (frame-model 100 30))
    (run-line model (string "/import " base "/link"))
    (check (= (string real-base "/real") (first asked)) (string "the folder itself goes to the import: " (first asked)))
    (check (= (string "Reading " (util/home-abbreviated (string base "/link")) "…") (status-said model)) (status-said model))
    (os/rm (string base "/link"))
    (os/rmdir (string base "/real"))
    (os/rmdir base)
    (set home/admin-call was)))

(deftest "/export PATH writes a relative path in the session's folder, the one the footer and This folder name"
  (def work (util/path-join home-dir (string "session-work-" (os/getpid))))
  (util/mkdirp work)
  (def body "# the session\n")
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (def buf @"")
                              (while (and (not (string/find "\r\n\r\n" buf)) (net/read conn 4096 buf)))
                              (net/write conn (string "HTTP/1.1 200 OK\r\nContent-Type: text/markdown\r\n"
                                                      "Content-Disposition: attachment; filename=\"s-home.md\"\r\n"
                                                      "Content-Length: " (length body) "\r\nConnection: close\r\n\r\n" body))))))
  (def model (frame-model))
  (put (model :client) :port (in (net/localname server) 1))
  (put model :session-cwd work)
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def name (string "rel-" (os/getpid) ".md"))
  (run-line model (string "/export " name))
  (check (= body (util/slurp-or (util/path-join work name))) "written in the session's folder")
  (check (not (os/stat (util/path-join (os/cwd) name))) "not in this shell's folder")
  (check (= (string "Exported to ./" name) (status-said model)) (status-said model))
  (check (= (util/path-join work "x.md") (commands/markdown-export-path "x.md" "s.md" work)) "the path read from the session's folder")
  (when (os/stat (util/path-join (os/cwd) name)) (os/rm (util/path-join (os/cwd) name)))
  (os/rm (util/path-join work name)) (os/rmdir work)
  (net/close server))

(deftest "/gc reset at 60 columns says what it reset whole, wrapping rather than cut"
  (def model (frame-model 60 24))
  (run-line model "/gc reset")
  (check (string/find "again from now" (status-shown model)) (status-shown model)))

(deftest "/import of this home says it cannot import it, not that no agent home is there"
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then]
                         (then model "cannot import /x/home/: it is this home; /import reads another coding agent's home into this one" true)))
  (def model (frame-model 100 30))
  (run-line model "/import /x/home")
  (check (= "Cannot import “/x/home”: it is this home; /import reads another coding agent's home into this one" (status-said model))
         (status-said model))
  (history/replace-composer-text model "")
  (set home/admin-call was))

(deftest "/import past a relative folder suggests the folder as typed, the words after it named"
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then]
                         (then model "no home at /w/../../fakeagent extra: nothing is there; did you mean ../../fakeagent? the words after it are not part of a path" true)))
  (def model (frame-model 100 30))
  (run-line model "/import ../../fakeagent extra")
  (check (= "No agent home at “../../fakeagent extra”: nothing is there; did you mean ../../fakeagent? the words after it are not part of a path"
            (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (set home/admin-call was))

(deftest "/import Claude Code, the name the /import list shows, reads that agent's home"
  (def was home/admin-call)
  (def asked @[])
  (set home/admin-call (fn [model op args then] (array/push asked (get-in args [0 "source"]))))
  (def model (frame-model 100 30))
  (run-line model "/import Claude Code")
  (check (= "Claude Code" (first asked)) (string "the import is asked for: " (string/format "%j" asked) " " (status-said model)))
  (put model :import-reading nil)
  (history/replace-composer-text model "")
  (run-line model "/import claude extra")
  (check (= "/import claude takes nothing after it (not “extra”)" (status-said model)) (status-said model))
  (set home/admin-call was))

(deftest "renaming the parent of an unsent fork renames the fork's header and its line, as the sessions list does"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-up/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "say hi in three words" :prompt-id "c-1")
  (put model :standby-fork {"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
  (put model :session-label (home/fork-label "say hi in three words"))
  (ig/ingest-fork-point (model :state) :title "say hi in three words" :turns 3 :unsent true :parent "s-up")
  (defn line [] ((find |($ :fork-point) (ig/transcript-rows (model :state))) :text))
  (commands/rename-session model "s-up" "")
  (type-string model "Greeting main")
  (press model :enter)
  (check (= "Fork of Greeting main" (paint/session-display-title model nil)) (paint/session-display-title model nil))
  (check (= "◆ Forked from “Greeting main” after turn 3 · send a prompt to keep it" (line)) (line))
  (check (string/find "Fork of Greeting main" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")) "the header redrawn")
  # Cleared, the parent goes by its first prompt again.
  (commands/rename-session model "s-up" "Greeting main")
  (each _ (range 20) (press model :backspace))
  (press model :enter)
  (check (= "Fork of say hi in three words" (paint/session-display-title model nil)) (paint/session-display-title model nil))
  (check (string/find "“say hi in three words”" (line)) (line))
  (set commands/api-call was))

(deftest "renaming the parent of the kept fork in view renames the fork's line, as the sessions list does"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-up/title"] (fn [body] @{"title" (body "title")})
                 ["POST" "/api/gateway/sessions/s-other/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 100 30))
  (defn turn [sid id text]
    (map (fn [[type payload]] @{"session_id" sid
                                "event" {"type" type "payload" payload
                                         "metadata" {"turn_id" id "occurred_at" "2026-01-01T10:00:00.000Z"}}})
         [["turn.started" {"model" "m1" "provider" "mock"}]
          ["turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"}]
          ["turn.completed" {"rounds" 1}]]))
  (fold model {"type" "session_stream_resumed" "session_id" "s-home" "replay_chunk_index" 0 "replay_chunk_final" true
               "forked_from" {"session_id" "s-up" "title" "Say the word blue"}
               "accumulated_frames" [;(turn "s-up" "t1" "say blue") ;(turn "s-home" "t2" "say yellow")]})
  (defn line [] (get (find |($ :fork-point) (ig/transcript-rows (model :state))) :text))
  (check (= "◆ Forked from “Say the word blue” after turn 1 · /tree marks the fork point" (line)) (line))
  # Another session's name leaves the line be.
  (commands/rename-session model "s-other" "")
  (type-string model "Unrelated")
  (press model :enter)
  (check (string/find "“Say the word blue”" (line)) (string "another session renamed: " (line)))
  (commands/rename-session model "s-up" "Say the word blue")
  (each _ (range 20) (press model :backspace))
  (type-string model "Blue words")
  (press model :enter)
  (check (= "◆ Forked from “Blue words” after turn 1 · /tree marks the fork point" (line)) (line))
  (set commands/api-call was))

(deftest "a rename's status cut on a narrow window shows the whole name once the window widens"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 40 12))
  (run-line model "/rename Output markdown verbatim with line breaks")
  (check (string/find "…" (status-shown model)) (string "cut at 40: " (status-shown model)))
  (frame/update model (msg/window-size 120 20))
  (check (string/find "Named: Output markdown verbatim with line breaks" (status-shown model))
         (string "whole at 120: " (status-shown model)))
  (set commands/api-call was))

(deftest "/import of a relative folder reads it from the session's folder, as /export writes there"
  (def was home/admin-call)
  (def asked @[])
  (set home/admin-call (fn [model op args then] (array/push asked (get args 0))))
  (def model (frame-model 100 30))
  (put model :session-cwd (util/path-join (os/cwd) "test"))
  (run-line model "/import ..")
  (set home/admin-call was)
  (check (= (os/realpath (os/cwd)) (get (first asked) "source")) (string/format "the session's folder's parent: %j" asked))
  (check (= (util/path-join (os/cwd) "test") (get (first asked) "base")) "a path the import cannot find is read from there too"))

(deftest "/rename of a spaceless name past 64 characters shows the whole cut name at 100 columns, as at 60"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "same_name" true})})
  (def word "aaaaaaaaaabbbbbbbbbbccccccccccddddddddddeeeeeeeeeeffffffffffgggggggggghhhhhhhhhh")
  (each w [60 100]
    (def model (frame-model w 24))
    (run-line model (string "/rename " word))
    (def said (status-said model))
    (check (= (string "Named: " (string/slice word 0 64) " · cut to 64 characters · another session has this name") said)
           (string w ": the whole cut name and its notes: " said))
    (check (not (string/find "…" (status-shown model))) (string w ": nothing more is cut: " (status-shown model))))
  (set commands/api-call was))

(deftest "/export's notice at 60 columns shows the whole path, as /backup's does, wrapped between its folders and after a hyphen"
  (def model (frame-model 60 24))
  (def name "what-is-two-plus-two-a-question-asked-one-quiet-afternoon-2.md")
  (def folder "/tmp/claude-0/s/277907002467/scratchpad/agents/r37b/home/exp-test-dir/")
  (def said (commands/export-notice model (string folder name)))
  (composer/show-status model said :wrap true)
  (def rows (map string/trim (string/split "\n" (status-shown model))))
  (check (not (string/find "…" (string/join rows))) (string/join rows "\n"))
  (check (= (string "Exported to " folder name) (string/join rows)) (string/join rows "\n"))
  (each r rows
    (check (or (string/has-suffix? "/" r) (string/has-suffix? "-" r) (string/has-suffix? ".md" r))
           (string "a row ends between words: " r)))
  # The finding's own case: a short name, its whole folder over two rows.
  (def short "/tmp/claude-0/s/277907002467/scratchpad/agents/r51b/home/x.md")
  (composer/show-status model (commands/export-notice model short) :wrap true)
  (def rows (map string/trim (string/split "\n" (status-shown model))))
  (check (= 2 (length rows)) (string/join rows "\n"))
  (check (= (string "Exported to " short) (string/join rows)) (string/join rows "\n")))

(deftest "/export's notice names a path typed from the session's folder as typed, not absolute"
  (def model (frame-model 60 24))
  (put model :session-cwd "/tmp/s/tui/home/work")
  (check (= "Exported to ../../../agents/r38b/exp/what-is-2-2-one-word.md"
            (commands/export-notice model "/tmp/s/agents/r38b/exp/what-is-2-2-one-word.md" "../../../agents/r38b/exp/"))
         (commands/export-notice model "/tmp/s/agents/r38b/exp/what-is-2-2-one-word.md" "../../../agents/r38b/exp/"))
  (check (= "Exported to /tmp/s/agents/x.md" (commands/export-notice model "/tmp/s/agents/x.md" "/tmp/s/agents/x.md"))
         "a path typed whole is said whole")
  (check (= "Exported to ./notes/x.md" (commands/export-notice model "/tmp/s/tui/home/work/notes/x.md" "notes/"))
         "one under the session's folder keeps its ./"))

(deftest "/import's preview at 60 columns keeps the folder beside its title, and its import line in two rows"
  (def was home/admin-call)
  (def src "/tmp/claude-0/s/277907002467/scratchpad/agents/r37b/home/fakeagent")
  (set home/admin-call (fn [model op args then]
                         (then model (string "import: " src "/ (dry run — nothing written)\n"
                                             "summary: 1 to import · 0 skipped · 0 conflicts · 0 errors\n"
                                             "  [skills] would import one skill") false)))
  (def model (frame-model 60 24))
  (run-line model (string "/import " src))
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def title (find |(string/find "Import" $) (string/split "\n" screen)))
  (check (and title (string/find "fakeagent" title)) (string "the folder beside the title: " title "\n" screen))
  (def rows (map |(string ;(map (fn [s] (s :text)) $)) ((dialog/current model) :summary-rows)))
  (def at (find-index |(string/has-prefix? "import: " $) rows))
  (check (string/has-prefix? "summary: " (get rows (+ at 2) "")) (string/format "the import line takes two rows: %j" rows))
  (check (string/find "fakeagent/" (rows at)) (string/format "its folder's end kept: %j" rows))
  (press model :escape)
  (set home/admin-call was))

(deftest "/context on a 7 or 8 row window shows a figure in its summary window, and PgDn walks every one"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] @{"text" "context" "context" (merge context-data {"window_line" "default window · evicts at 80% (160k)"})})})
  (each [w h] [[80 8] [80 7] [30 7]]
    (def model (frame-model w h))
    (put model :session-title "Output markdown verbatim with line breaks")
    (put model :target @{"provider" "anthropic" "model" "claude-sonnet" "effort" "medium"})
    (put-in model [:state :session-usage] @{:input 50 :cached 2000 :cost-known true :cost 0.01})
    (run-line model "/context")
    # The figures the summary window shows, its marker line left out.
    (defn figures [] (frame/compose-frame model)
      (filter |(and (not= "" $) (not (string/has-prefix? "… " $)))
              (map |(string/trim (text/segs-text $)) (dialog/summary-shown (dialog/current model)))))
    (def seen @[(figures)])
    (for _ 0 8 (press model :page-down) (array/push seen (figures)))
    (def text (string/join (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)) "\n"))
    (check (all |(not (empty? $)) seen) (string/format "%dx%d: each window shows a figure, never the count alone: %j\n%s" w h seen text))
    (def all-seen (string/join (map |(string/join $ "\n") seen) "\n"))
    (each fact ["Model" "tokens" "evicts at" "this session"]
      (check (string/find fact all-seen) (string/format "%dx%d: PgDn reaches %s: %j" w h fact seen)))
    (press model :escape)))

(deftest "/profile: Esc from a field the roster opened comes back seated on the row that opened it"
  (with-home (fn []
    (def model (frame-model 80 24))
    (run-line model "/profile")
    (each v [:new :new-blank :new-all :import :install]
      (dialog/picker-reseat-selection (dialog/current model) v) (press model :enter)
      (check ((dialog/current model) :input-label) (string/format "%j opens a field" v))
      (press model :escape)
      (check (= v (dialog/picker-highlighted-value (dialog/current model)))
             (string/format "Esc lands on %j, not %j" v (dialog/picker-highlighted-value (dialog/current model)))))
    (press model :escape))))

(deftest "/import's refusal quotes a relative path whole while it fits, and keeps its leading ../ steps when it must be cut"
  (def was home/admin-call)
  (var typed nil)
  (set home/admin-call (fn [model op args then]
                         (then model (string "no home at /w/" typed ": nothing is there") true)))
  (def model (frame-model 100 30))
  (set typed "../../agents/r38b/home/fakeagent")
  (run-line model (string "/import " typed))
  (check (= "No agent home at “../../agents/r38b/home/fakeagent”: nothing is there" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (set typed "../../agents/r38b/home/a-folder-with-a-rather-long-name/and-another-long-step/and-a-third-one/and-a-fourth-one-for-good-measure/and-a-fifth-step-too/fakeagent")
  (run-line model (string "/import " typed))
  (def said (status-said model))
  (check (string/has-prefix? "No agent home at “../../…/" said) (string "the ../ steps stay: " said))
  (check (string/find "/fakeagent”: nothing is there" said) said)
  (history/replace-composer-text model "")
  (set home/admin-call was))

(deftest "/exit and ctrl+q ask first while a turn runs in a session this shell left mid-turn"
  (var now 100)
  (eg/set-clock! (fn [] now))
  (defn quits? [cmd] (and (function? cmd) (msg/is? (cmd) :quit)))
  (def model (frame-model 100 24))
  (def ed (model :editor))
  (put model :session-id "s-left")
  (put model :session-title "what is 2+2? one word")
  (put model :turn-in-flight "t-run")
  # A /clear (or ctrl+s) leaves it running.
  (frame/switch-session model "s-new")
  (check (nil? (model :turn-in-flight)) "the new session has no turn")
  (frame/fold-frame model @{"payload" @{"type" "organism.activity" "sessions" @[@{"id" "s-left" "started_at" "x"}]}})
  (editor/insert ed "/exit")
  (check (not (quits? ((frame/update model (msg/key :enter)) 1))) "the first /exit does not quit")
  (check (= "A turn is running in “what is 2+2? one word”: /exit again to quit and stop it" (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text]))
  (+= now 0.5)
  (check (quits? ((frame/update model (msg/key :enter)) 1)) "Enter on it again quits")
  (put model :exit-armed-at nil)
  (editor/reset ed)
  (check (not (quits? ((frame/update model (msg/key "q" :mod msg/mod-ctrl)) 1))) "ctrl+q asks first too")
  (check (= "A turn is running in “what is 2+2? one word”: press ctrl+q again to quit and stop it" (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text]))
  (put model :exit-armed-at nil)
  (composer/show-status model nil)
  # Its turn ended: the organism says no session runs, and the quit is at once.
  (frame/fold-frame model @{"payload" @{"type" "organism.activity" "sessions" @[]}})
  (editor/insert ed "/exit")
  (check (quits? ((frame/update model (msg/key :enter)) 1)) "with that turn over /exit quits at once")
  (eg/set-clock! nil))

(deftest "/profile: Esc from a field the roster opened from a search keeps the search typed"
  (with-home (fn []
    (def model (frame-model 80 24))
    (run-line model "/profile")
    (each c ["n" "e" "w"] (press model c))
    (check (= "new" ((dialog/current model) :search)) "the search is typed")
    (each v [:new :new-blank :new-all]
      (dialog/picker-reseat-selection (dialog/current model) v) (press model :enter)
      (check ((dialog/current model) :input-label) (string/format "%j opens a field" v))
      (press model :escape)
      (def d (dialog/current model))
      (check (= "new" (d :search)) (string/format "%j: Esc keeps the search, not %j" v (d :search)))
      (check (not (find |(string? ($ :value)) (dialog/picker-visible-rows d))) "the roster still narrowed: no home listed")
      (check (= v (dialog/picker-highlighted-value d)) (string/format "Esc lands on %j" v)))
    (press model :escape) (press model :escape))))

(deftest "/import reads a quoted or backslashed path as the folder it names, as /export does, and refuses a quote never closed"
  (def was home/admin-call)
  (def asked @[])
  (set home/admin-call (fn [model op args then] (array/push asked (get-in args [0 "source"]))))
  (def dir (string home-dir "/import-quoted/my agent"))
  (util/mkdirp dir)
  (def real (os/realpath dir))
  # A backslashed space is a shell's escape only where a backslash parts no folders.
  (each line [(string "/import '" dir "'") (string "/import \"" dir "\"")
              ;(if util/windows? [] [(string "/import " (string/replace-all " " "\\ " dir))])]
    (array/clear asked)
    (def model (frame-model 100 30))
    (run-line model line)
    (check (= real (first asked)) (string line " reads the folder: " (first asked)))
    (check (not (string/find "'" (status-said model))) (string "no quote is said: " (status-said model))))
  # The folder field reads its text the same way.
  (array/clear asked)
  (def model (frame-model 100 30))
  (run-line model "/import")
  (press model :up) (press model :enter)
  (type-string model (string "\"" dir "\"")) (press model :enter)
  (check (= real (first asked)) (string "the field reads the folder: " (first asked)))
  (array/clear asked)
  (def model (frame-model 100 30))
  (run-line model "/import \"../nothing here")
  (check (empty? asked) "a quote never closed reads nothing")
  (check (= "/import: the quote before “../nothing here” is never closed: close it after the path" (status-said model)) (status-said model))
  (check (= "/import \"../nothing here" (editor/value (model :editor))) "the line stays to fix")
  (set home/admin-call was))

(deftest "/import's preview names an item's source in the folder read from that folder, not by its whole path again"
  (def was home/admin-call)
  (def dir "/tmp/claude-0/s/277907002467/scratchpad/agents/r39b/home/agenthome")
  (def plan (string "import: " dir "/ (dry run — nothing written)\n"
                    "summary: 1 to import · 0 skipped · 0 conflicts · 0 errors\n"
                    "  [skills] would import " dir "/skills → linked-skills/agenthome-skills — 1 skill, read where it is\n"
                    "  [memory] skipped /elsewhere/AGENTS.md — not in " dir "/"))
  (set home/admin-call (fn [model op args then] (then model plan false)))
  (each w [100 60]
    (def model (frame-model w 24))
    (run-line model "/import /tmp/fake")
    (frame/compose-frame model)
    (def rows (map |(string ;(map (fn [s] (s :text)) $)) ((dialog/current model) :summary-rows)))
    # The rows read as one line, their hang dropped.
    (def joined (string/join (map string/trim rows) " "))
    (check (string/find "[skills] would import skills → linked-skills/agenthome-skills" joined)
           (string/format "the source is named from the folder at %d: %j" w rows))
    (check (string/find (string "not in " dir) (string/replace-all "/ agents" "/agents" joined))
           (string/format "a path in an item's reason is left as written at %d: %j" w rows))
    (check (<= (length rows) (if (= w 60) 10 6)) (string/format "the skills item takes no rows for the folder again at %d: %j" w rows))
    (press model :escape))
  (set home/admin-call was))

(deftest "/export's notice at 40 columns keeps every step of a path typed with many ../ steps"
  (def model (frame-model 40 16))
  (put model :session-cwd "/tmp/s/tui/home/work")
  (def said (commands/export-notice model "/tmp/s/agents/r39b/home/exp-test-dir/what-is-2-2-one-word-3.md"
                                    "../../../agents/r39b/home/exp-test-dir/"))
  (check (= "Exported to ../../../agents/r39b/home/exp-test-dir/what-is-2-2-one-word-3.md" said) said)
  (composer/show-status model said :wrap true)
  (def shown (status-shown model))
  (check (not (string/find "…" shown)) (string "nothing cut: " shown)))

(deftest "/import's refusal of a path of many ../ steps keeps its trailing folders, and wraps between folders, never inside one"
  (def was home/admin-call)
  (def p "../../../../../../../../../../tmp/claude-0/s/277907002467/scratchpad/agents/r39b/home/nothing-here/deeper/and/deeper/still/more/folders/here")
  (set home/admin-call (fn [model op args then] (then model (string "no home at " p ": nothing is there") true)))
  (def model (frame-model 60 24))
  (run-line model (string "/import " p))
  (def said (status-said model))
  (check (string/find "/folders/here”: nothing is there" said) (string "the trailing folders are kept: " said))
  (check (string/has-prefix? "No agent home at “../…/" said) (string "the steps give way to their first: " said))
  (history/replace-composer-text model "")
  (def model (frame-model 100 24))
  (run-line model (string "/import " p))
  (def rows (composer/status-text-lines (status-said model) (composer/status-width model)))
  (each r (array/slice rows 0 -2)
    (check (or (string/has-suffix? "/" r) (string/has-suffix? " " r) (string/has-suffix? "”:" r) (string/has-suffix? "at" r))
           (string/format "a row ends between folders at 100: %j" rows)))
  (history/replace-composer-text model "")
  (set home/admin-call was))

(deftest "/btw: a command typed after /btw or as a follow-up is never sent to the model"
  (stub)
  (def held @[])
  (set home/api-call (fn [model method path body then & _] (array/push calls [method path body]) (array/push held then)))
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  # The refusal leaves `/btw ' in the composer; a command typed onto it runs alone.
  (def api-was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model @[])))
  (run-line model "/btw")
  (type-string model "/resume Printf demo")
  (press model :enter)
  (set commands/api-call api-was)
  (check (nil? (dialog/current model)) "no pane opens")
  (check (empty? calls) "the organism is not asked")
  (check (= "No session named “Printf demo”: /resume alone lists them" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  # Typed after /btw on one line, the command alone is put back, to run.
  (run-line model "/btw /resume Printf demo")
  (check (nil? (dialog/current model)) "no pane opens")
  (check (empty? calls) "the organism is not asked")
  (check (= "/resume is a command, not a question: Enter runs it" (status-said model)) (status-said model))
  (check (= "/resume Printf demo" (editor/value (model :editor))) "the command alone is put back, to run")
  (history/replace-composer-text model "")
  # A slash later in the text, or a path, is still a question.
  (run-line model "/btw what does /tree show?")
  (check (= 1 (length calls)) "a question naming a command is asked")
  ((last held) model @{"text" "The turns."})
  (def d (dialog/current model))
  (type-string model "/tree")
  (press model :enter)
  (check (= 1 (length calls)) "a command typed as a follow-up is not asked")
  (check (nil? (dialog/current model)) "the pane closes")
  (check (= "/tree is a command, not a question: Enter runs it" (status-said model)) (status-said model))
  (check (= "/tree" (editor/value (model :editor))) "the typed line is put back in the composer, to run")
  (history/replace-composer-text model ""))

(deftest "/clear on a session with nothing said yet stays, said so, and makes no other empty session"
  (def was-lane commands/lane-call)
  (def was-api commands/api-call)
  (def made @[])
  (set commands/lane-call (fn [model cmd then & _] (array/push made cmd) (then model @{"response" @{"session_id" "s-new"}})))
  (set commands/api-call (fn [model method path body then & _] (then model @{"id" "s-new"})))
  (def model (frame-model 100 24))
  (run-line model "/clear")
  (check (empty? made) "no session is made")
  (check (= "s-home" (m/session-id model)) "the session stays")
  (check (= "Already a fresh session: nothing to clear" (get-in model [:composer-status :text])) (get-in model [:composer-status :text]))
  # With a turn, /clear leaves it for a new session, listed by ctrl+s.
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/clear")
  (check (= "create_session" (get (first made) "type")) "a session is made")
  (check (= "New session: ctrl+s lists the one before" (get-in model [:composer-status :text])) (get-in model [:composer-status :text]))
  (set commands/lane-call was-lane)
  (set commands/api-call was-api))

(deftest "a refusal cut under the line put back at 40x16 reads whole from a click on its count of more lines"
  (def model (frame-model 40 16))
  (history/replace-composer-text model "/snapshots x")
  (def refusal "No action named “x”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them")
  (composer/show-status model refusal :error-p true)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "more line" $) rows))
  (check y (string "the refusal is cut, its count said:\n" (string/join rows "\n")))
  (check (string/find "click to read" (get rows y "")) (string "the count says a click reads it:\n" (string/join rows "\n")))
  (frame/update model (msg/mouse :click 10 (inc y) :button :left))
  (def sheet (dialog/current model))
  (check sheet "a click on the count opens the sheet")
  (check (string/find "lists them" (string/join (labels model) " ")) (string/format "the whole refusal in it: %q" (labels model)))
  (press model :escape)
  (check (nil? (dialog/current model)) "esc closes it")
  (check (= "/snapshots x" (editor/value (model :editor))) "the line is still there to fix")
  (history/replace-composer-text model ""))

(deftest "/profile New: a refused name is said in the danger tone, and the next edit puts the field's own line back"
  (def model (frame-model 80 24))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
  (def d (dialog/current model))
  (def own (d :input-context))
  (check (string/find "enter makes" own) own)
  (type-string model "Bad Name") (press model :enter)
  (check (= d (dialog/current model)) "the field stays")
  (check (string/has-prefix? "Names take a-z" (d :input-context)) (d :input-context))
  (check (= :danger (d :input-context-tone)) (string/format "the refusal's tone: %j" (d :input-context-tone)))
  (press model :backspace)
  (check (not= :danger (d :input-context-tone)) "the edit puts the field's own tone back")
  (repeat 7 (press model :backspace))
  (type-string model "bad-nam")
  (check (and (string/has-prefix? "enter makes" (d :input-context)) (string/has-suffix? "/bad-nam/" (d :input-context)))
         (string/format "the edit puts the hint back, for the name as it now stands: %j" (d :input-context)))
  (check (not= :danger (d :input-context-tone)) "in its own tone")
  (press model :escape) (press model :escape))

(deftest "a refusal cut to the one row of a window under 14 rows ends on 'click to read', and a click reads it whole"
  (each [w h] [[60 12] [40 12]]
    (def model (frame-model w h))
    (history/replace-composer-text model "/snapshots x")
    (composer/show-status model "No action named “x”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them" :error-p true)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def y (find-index |(string/find "No action" $) rows))
    (check (and y (string/has-suffix? "… click to read" (string/trimr (rows y))))
           (string/format "%dx%d: the cut row says a click reads it:\n%s" w h (string/join rows "\n")))
    (frame/update model (msg/mouse :click 10 (inc y) :button :left))
    (def sheet-rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (string/find "lists them" (string/join (labels model) " ")) (string/format "%dx%d: the whole refusal in the sheet: %q" w h (labels model)))
    (check (not (some |(string/find "No action named “x”:…" $) sheet-rows))
           (string/format "%dx%d: no cut copy of it under the sheet:\n%s" w h (string/join sheet-rows "\n")))
    (press model :escape)
    (check (nil? (dialog/current model)) "esc closes it")
    (check (= "/snapshots x" (editor/value (model :editor))) "the line is still there to fix")))

(deftest "a refusal under a typed command that fills the composer runs on to its row's end with 'click to read'"
  (def model (frame-model 60 16))
  (def line (string "/think" (string/repeat " words" 30)))
  (history/replace-composer-text model line)
  (composer/show-status model (string "No effort named “" (string/slice line 7) "”: it takes low, medium, high or max; /think alone opens the list") :error-p true)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "No effort named" $) rows))
  (check (and y (string/has-suffix? "… click to read" (string/trimr (rows y))))
         (string "the refusal's one row ends on its read hint:\n" (string/join rows "\n")))
  (frame/update model (msg/mouse :click 10 (inc y) :button :left))
  (check (string/find "opens the list" (string/join (labels model) " ")) (string/format "a click reads it whole: %q" (labels model)))
  (press model :escape)
  (check (= line (editor/value (model :editor))) "the line is still there to fix"))

(deftest "the Answer sheet a cut refusal opens shows its keys, not a cut copy of the refusal"
  (def model (frame-model 40 16))
  (history/replace-composer-text model "/snapshots x")
  (composer/show-status model "No action named “x”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them" :error-p true)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "more line" $) rows))
  (frame/update model (msg/mouse :click 10 (inc y) :button :left))
  (def sheet-rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (some |(and (string/find "esc" $) (string/find "close" $)) sheet-rows)
         (string "the sheet names its keys:\n" (string/join sheet-rows "\n")))
  (check (not (some |(string/find "No action named “x”:…" $) sheet-rows))
         (string "no cut copy of the refusal:\n" (string/join sheet-rows "\n")))
  (press model :escape)
  (def back (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (some |(string/find "more line" $) back) (string "the refusal stands under its line again:\n" (string/join back "\n"))))

(deftest "/profile: an empty field asks for what goes in it, and stays open"
  (def model (frame-model))
  (each [value label said] [[:new "New profile" "Type a name first"]
                            [:new-blank "New empty profile" "Type a name first"]
                            [:new-all "New fork" "Type a name first"]
                            [:import "Archive" "Paste the archive's path first"]
                            [:install "Repository" "Paste the repository's URL first"]]
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) value)
    (press model :enter)
    (type-string model "  ")
    (press model :enter)
    (def d (dialog/current model))
    (check (and d (= label (d :input-label))) (string/format "%j: the field stays: %j" value (and d (d :input-label))))
    (check (= said (d :input-context)) (string/format "%j: %j" value (d :input-context)))
    (press model :escape) (press model :escape)))

(deftest "/fork while a turn runs says to stop it first and forks nothing, the line kept as /undo keeps it"
  (stub)
  (var switched nil)
  (set home/switch-to (fn [model sid] (set switched sid)))
  (set answers @{["POST" "/api/gateway/sessions"] (fn [body] @{"session_id" (body "session_id")})})
  (def model (frame-model))
  (ig/ingest-submitted-prompt (model :state) "Run sleep 15 then say done" :prompt-id "c-1")
  (put model :turn-in-flight "t-1")
  (run-line model "/fork")
  (check (= "A turn is running: Esc stops it, then /fork" (status-said model)) (status-said model))
  (check (empty? calls) "the gateway is not asked")
  (check (nil? switched) "and the shell stays in this session")
  (check (get-in model [:composer-status :error-p]) "said as a refusal, as /undo's is")
  (check (= "/fork" (string/trim (editor/value (model :editor)))) (string "the line kept: " (editor/value (model :editor))))
  (put model :turn-in-flight nil)
  (editor/reset (model :editor))
  (run-line model "/fork")
  (check switched "once the turn is over it forks"))

(deftest "a refusal cut to one row at 30 columns still ends on a read hint, and a click reads it whole"
  (def model (frame-model 30 10))
  (history/replace-composer-text model "/snapshots x")
  (composer/show-status model "No action named “x”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them" :error-p true)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "No action" $) rows))
  (check (and y (string/has-suffix? "… read" (string/trimr (rows y))))
         (string "30x10: the cut row says it can be read:\n" (string/join rows "\n")))
  (frame/update model (msg/mouse :click 8 (inc y) :button :left))
  (check (string/find "lists them" (string/join (labels model) " ")) (string/format "a click reads it whole: %q" (labels model)))
  (press model :escape)
  (check (= "/snapshots x" (editor/value (model :editor))) "the line is still there to fix")
  (history/replace-composer-text model ""))

(deftest "a cut refusal read whole opens titled by its command, in the danger tone, with no search"
  (def model (frame-model 60 12))
  (history/replace-composer-text model "/snapshots bogus")
  (composer/show-status model "No action named “bogus”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them" :error-p true)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "No action" $) rows))
  (frame/update model (msg/mouse :click 10 (inc y) :button :left))
  (def d (dialog/current model))
  (check d "a click opens the refusal whole")
  (check (= "/snapshots" (get d :title)) (string/format "titled by its command: %q" (get d :title)))
  (check (not (get d :searchable)) "no search over a few lines of refusal")
  (check (all |(= :danger ($ :tone)) (get d :rows)) "its lines keep the danger tone")
  (def sheet-rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (not (some |(string/find "Type to search" $) sheet-rows)) (string/join sheet-rows "\n"))
  (press model :escape)
  (check (= "/snapshots bogus" (editor/value (model :editor))) "the line is still there to fix")
  # An answer of many lines still opens the searchable Answer list.
  (history/replace-composer-text model "")
  (composer/show-status model (string/join (map string (range 20)) "\n"))
  (check (= "Answer" (get (dialog/current model) :title)) "a long answer is still the Answer list")
  (check (get (dialog/current model) :searchable) "and searchable")
  (press model :escape))

(deftest "a choice typed short runs the one it begins, an unsure one names what it could be, in every command"
  (check (deep= ["high" nil] (verbs/resolve-choice "HIG" ["default" "low" "high"])) "begun, in any case")
  (check (deep= ["low" nil] (verbs/resolve-choice "low" ["low" "lowest"])) "a whole choice beats a longer one it begins")
  (check (deep= ["medium" "max"] (tuple ;(get (verbs/resolve-choice "m" ["medium" "max"]) 1))) "begins two: both named")
  (check (deep= ["high"] (tuple ;(get (verbs/resolve-choice "hgih" ["low" "high"]) 1))) "a near spelling named")
  (check (deep= [nil nil] (verbs/resolve-choice "zzz" ["low" "high"])) "nothing close")
  # /think: the rung begun is set, its whole name sent.
  (def posted @[])
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (when (= method "POST") (array/push posted body))
                           (then model (if (= method "GET") @{"efforts" @["low" "medium" "max"]} @{}))))
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/think lo")
  (check (deep= @[{"effort" "low"}] posted) (string/format "%q" posted))
  (run-line model "/think m")
  (check (= "No effort named “m”: did you mean “medium” or “max”? /think takes default, low, medium or max; /think alone opens the list"
            (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (set commands/api-call was)
  # /details, /gc and /snapshots: begun runs it, a near miss is named.
  (run-line model "/details stanard")
  (check (= "No view named “stanard”: did you mean “standard”? /details takes developer or standard" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/gc sh")
  # The counters shown, as /gc show shows them: in the Answer list, or the status.
  (check (or (= "/gc show" (get (dialog/current model) :title))
             (and (model :composer-status) (not (get-in model [:composer-status :error-p]))))
         (status-said model))
  (when (dialog/current model) (press model :escape))
  (run-line model "/gc rset")
  (check (string/has-prefix? "No choice named “rset”: did you mean “reset”?" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (def admin-ops @[])
  (def admin-was commands/admin-call)
  (set commands/admin-call (fn [model op args then] (array/push admin-ops [op args]) (then model "running fresh from files now" false)))
  (run-line model "/snapshots fr")
  (set commands/admin-call admin-was)
  (check (deep= @[["image-switch" []]] admin-ops) (string/format "%q" admin-ops))
  (run-line model "/snapshots re")
  (check (string/has-prefix? "No action named “re”: did you mean “restore” or “rename”?" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  # /evict: the dialog's amount begun.
  (stub)
  (run-line model "/evict ha")
  (check (some |(and (string/has-suffix? "/evict" ($ 1)) (= 50 (get ($ 2) "percent"))) calls) (string/format "%q" calls))
  (history/replace-composer-text model "")
  (run-line model "/evict t")
  (check (string/has-prefix? "No amount named “t”: did you mean “three quarters” or “through”?" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  # /usage: a range begun.
  (check (= "today" (usage/range-word "tod")) "today begun")
  (check (= "30d" (usage/range-word "mon")) "month begun"))

(deftest "/context takes a part begun, and names the parts an unsure word could be"
  (def st (store/open (util/path-join home-dir "ctx-short.jsonl")))
  (def sid "s-ctx-short")
  (store/append st sid "session.created" @{"cwd" home-dir})
  (check (= "tools" ((context/context-answer st sid "too" :system "s" :tools []) "part")) "tools begun")
  (check ((context/context-answer st sid "ov" :system "s" :tools []) "over_time") "over time begun")
  (def unsure (context/context-answer st sid "t" :system "s" :tools []))
  (check (deep= ["tools" "time"] (tuple ;(unsure "near"))) (string/format "%q" unsure))
  (store/close st)
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] @{"text" "context: no part by that name; it takes prompt, tools, history or time" "near" @["tools" "time"]}})
  (def model (frame-model))
  (run-line model "/context t")
  (check (= "No part named “t”: did you mean “tools” or “time”? /context takes prompt, tools, history or time" (status-said model)) (status-said model))
  (set answers @{}))

(deftest "/rename to the name the session has says it is already named, and sends nothing"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "say hi" :prompt-id "c-1")
  (run-line model "/rename Sleep test")
  (check (= "Named: Sleep test" (status-said model)) (status-said model))
  (array/clear calls)
  (run-line model "/rename Sleep test")
  (check (= "Already named “Sleep test”" (status-said model)) (status-said model))
  (check (empty? calls) (string/format "%q" calls))
  # An unsent fork's name still waits for a prompt: said so.
  (put model :standby-fork @{"id" "s-home" "title" "Sleep test"})
  (run-line model "/rename Sleep test")
  (check (= "Already named “Sleep test” · kept once you send a prompt" (status-said model)) (status-said model))
  (put model :standby-fork nil)
  (set answers @{})
  (set commands/api-call was))

(deftest "/profile delete of the home running here, listed by its name though outside the roster, says it runs here"
  (def outside (string (paths/home) "/scratch/agents/run/home"))
  (def was (paths/home))
  (util/mkdirp outside)
  (paths/set-home! outside)
  (defer (paths/set-home! was)
    (def model (frame-model 100 30))
    (run-line model "/profile delete home")
    (check (= "The profile home runs here; delete it from another" (status-said model)) (status-said model))
    (check (util/dir? outside) "nothing deleted")
    (history/replace-composer-text model "")
    (run-line model "/profile delete default")
    (check (string/find "~/.nodecode itself: it is never deleted" (status-said model)) (status-said model))
    (history/replace-composer-text model "")))

(deftest "the sheet a cut refusal opens docks over the line put back to fix, which stays in view"
  # The sheet stood where the composer was, so '> /snapshots x' was hidden
  # until Esc, though the refusal is about that very line.
  (each [w h] [[60 12] [100 16] [40 16]]
    (def model (frame-model w h))
    (history/replace-composer-text model "/snapshots x")
    (composer/show-status model (string "No action named “x”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them"
                                        (if (> w 60) (string/repeat "; a name is one word of letters, digits, dashes or underscores, as /snapshots lists it" 3) ""))
                          :error-p true)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def y (find-index |(or (string/find "click to read" $) (string/find "more line" $)) rows))
    (check y (string/format "%dx%d: the refusal is cut:\n%s" w h (string/join rows "\n")))
    (frame/update model (msg/mouse :click 10 (inc y) :button :left))
    (check (dialog/current model) (string/format "%dx%d: a click opens the sheet" w h))
    (def shown (map mouse/plain-frame-row (frame/compose-frame model)))
    (def title (find-index |(= "/snapshots" (string/trim $)) shown))
    (def keys (find-index |(and (string/find "esc" $) (string/find "close" $)) shown))
    (def line (find-index |(string/find "/snapshots x" $) shown))
    (check (and title keys) (string/format "%dx%d: the sheet shows its title and keys:\n%s" w h (string/join shown "\n")))
    (check (and line keys (> line keys)) (string/format "%dx%d: the line put back stands under the sheet:\n%s" w h (string/join shown "\n")))
    (check (not (some |(string/find "No action named “x”:…" $) shown))
           (string/format "%dx%d: no cut copy of the refusal under it:\n%s" w h (string/join shown "\n")))
    (check (= h (length shown)) "the frame keeps its height")
    (press model :escape)
    (check (nil? (dialog/current model)) "esc closes it")
    (def back (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (some |(or (string/find "click to read" $) (string/find "more line" $)) back) (string/format "%dx%d: the refusal stands under its line again:\n%s" w h (string/join back "\n")))))

(deftest "/snapshots fresh and /snapshots switch fresh, as the usage offers them, run the folder, the answer said"
  (def model (frame-model 100 30))
  (def ops @[])
  (def admin-was commands/admin-call)
  (def fallback-was m/slash-fallback)
  (def sent @[])
  (set m/slash-fallback (fn [model line] (array/push sent line) [model nil]))
  (var answer ["running fresh from files now" false])
  (set commands/admin-call (fn [model op args then] (array/push ops [op args]) (then model ;answer)))
  (each line ["/snapshots fresh" "/snapshots f" "/SNAPSHOTS switch fresh"]
    (array/clear ops)
    (run-line model line)
    (check (deep= @[["image-switch" []]] ops) (string line ": " (string/format "%q" ops)))
    (check (= "Running fresh from files now" (status-said model)) (string line ": " (status-said model)))
    (check (not (get-in model [:composer-status :error-p])) (string line " is no refusal"))
    (history/replace-composer-text model ""))
  # Already there: said so, in the picker's words.
  (set answer ["already running fresh from files" true])
  (run-line model "/snapshots fresh")
  (check (= "Already running fresh from files" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (check (empty? sent) (string/format "nothing left to the line shell: %q" sent))
  (set commands/admin-call admin-was)
  (set m/slash-fallback fallback-was))

(deftest "/profile export, update and use of the home running here outside the roster act on it, or say why not"
  (def was (paths/home))
  (def outside (util/path-join was "scratch" "agents" "run2" "home"))
  (util/mkdirp outside)
  (spit (util/path-join outside "config.jsonc") "{}\n")
  (paths/set-home! outside)
  (defer (paths/set-home! was)
    (def model (frame-model 100 30))
    (def archive (util/path-join was "scratch" "home-export.tgz"))
    (run-line model (string "/profile export home " archive))
    (check (string/has-prefix? "Exported home to " (status-said model)) (status-said model))
    (check (util/file? archive) "the archive is written")
    (history/replace-composer-text model "")
    (run-line model "/profile update home")
    (check (= "The profile home was not installed from a distribution; nothing to pull" (status-said model)) (status-said model))
    (history/replace-composer-text model "")
    (run-line model "/PROFILE USE home")
    (check (string/find "The profile home runs from " (status-said model)) (status-said model))
    (check (string/find "a launch that names no profile cannot boot it" (status-said model)) (status-said model))
    (check (not (util/file? (paths/active-profile-path))) "no sticky file written")
    (history/replace-composer-text model "")))

(deftest "/profile takes a verb begun as that verb, and names only the verbs a shared start begins"
  (def model (frame-model 100 30))
  # `li' is list: the roster opens.
  (run-line model "/profile li")
  (check (= "Profiles" (get (dialog/current model) :title)) (string/format "%q" (get (dialog/current model) :title)))
  (press model :escape)
  (history/replace-composer-text model "")
  # `us' is use, which wants its NAME: no `list' offered.
  (run-line model "/profile us")
  (check (= "/profile: use takes a NAME: /profile use NAME" (status-said model)) (status-said model))
  (check (= "/profile us" (editor/value (model :editor))) "the line kept to fix")
  (history/replace-composer-text model "")
  # `i' begins import and install: both named, and nothing else.
  (run-line model "/profile i")
  (check (= "No profile or verb named “i”: did you mean “import” or “install”? /profile lists the homes, /profile help the verbs" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  # A near spelling is still named.
  (run-line model "/profile lsit")
  (check (= "No profile or verb named “lsit”: did you mean “list”? /profile lists the homes, /profile help the verbs" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  # A delete begun still asks first.
  (run-line model "/profile del nosuch")
  (check (= "No profile named “nosuch”: /profile lists them" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/gateway takes its part begun, and names what a word could mean"
  (def model (frame-model 100 30))
  (def opened @[])
  (def was-open channel-setup/open-channel-setup)
  (set channel-setup/open-channel-setup (fn [model &opt ch line] (array/push opened [ch])))
  (run-line model "/gateway se")
  (run-line model "/gateway tel")
  (run-line model "/gateway se slack")
  (set channel-setup/open-channel-setup was-open)
  (check (deep= @[[nil] ["telegram"] ["slack"]] opened) (string/format "%q" opened))
  (run-line model "/gateway s")
  (check (= "No part named “s”: did you mean “setup” or “slack”? /gateway setup [CHANNEL] sets a channel up; /gateway alone shows the channels"
            (status-said model)) (status-said model))
  (check (= "/gateway s" (editor/value (model :editor))) "the line kept to fix")
  (history/replace-composer-text model "")
  (run-line model "/gateway stup")
  (check (string/has-prefix? "No part named “stup”: did you mean “setup”?" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "an opened refusal sheet squeezed to one row shows its text, not its title alone"
  (def model (frame-model 30 10))
  (history/replace-composer-text model "/snapshots bogus")
  (composer/show-status model "No action named “bogus”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them"
                        :error-p true)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "… read" $) rows))
  (check y (string/join rows "\n"))
  (frame/update model (msg/mouse :click (dec (string/find "read" (rows y))) (inc y) :button :left))
  (check (dialog/current model) "a click opens the sheet")
  (each [w h] [[20 5] [17 6] [30 5]]
    (frame/update model (msg/window-size w h))
    (def shown (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (some |(string/find "No act" $) shown) (string/format "%dx%d: the refusal's words show:\n%s" w h (string/join shown "\n")))
    (check (not (some |(= "/snapshots" (string/trim $)) shown)) (string/format "%dx%d: no row of the title alone:\n%s" w h (string/join shown "\n"))))
  (press model :escape))

(deftest "/profile's roster asks before Enter moves this shell to another home"
  (set home/relaunch-profile nil)
  (def model (frame-model))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) "default")
  (press model :enter)
  (check (nil? home/relaunch-profile) "one Enter switches nothing")
  (check (= "Switch profile" ((dialog/current model) :title)) "it asks")
  (check (deep= @["Cancel" "Run default here, now"] (labels model)) (string/format "%j" (labels model)))
  (check (= :cancel (dialog/picker-highlighted-value (dialog/current model))) "Cancel is where it opens")
  (press model :enter)
  (check (nil? home/relaunch-profile) "Cancel switches nothing")
  (check (= "default" (dialog/picker-highlighted-value (dialog/current model))) "the roster comes back on its row")
  (press model :enter) (press model :escape)
  (check (nil? home/relaunch-profile) "nor does Esc")
  (check (= "default" (dialog/picker-highlighted-value (dialog/current model))))
  (press model :enter) (press model :down) (press model :enter)
  (check (= "default" home/relaunch-profile) "the yes moves it")
  (check (= "Switching to default: this shell comes back in that home" (status-said model)) (status-said model))
  (set home/relaunch-profile nil))

(deftest "/profile with the name of the home running here from outside the roster opens what it takes"
  (def model (frame-model))
  (def here (paths/profile-name))
  (check (nil? (find |(= here ($ :name)) (profiles/profiles))) "the test's home is outside the roster")
  (run-line model (string "/profile " here))
  (def d (dialog/current model))
  (check (and d (= (string " " here) (d :context))) (string/format "%j" (status-said model)))
  # No switch to the home running here, no delete of it, and no boot by
  # default: a launch that names no profile looks only in the roster.
  (check (deep= @["Export its home…" "Export it whole…" "New profile from it…"] (labels model))
         (string/format "%j" (labels model)))
  (press model :escape) (press model :escape))

(deftest "/import apply and /import preview say where those steps are, rather than reading a folder of that name"
  (def was home/admin-call)
  (def ops @[])
  (set home/admin-call (fn [model op args then] (array/push ops args) (then model "no home at /x" true)))
  (def model (frame-model))
  (each [line said] [["/import apply" "Nothing to apply yet: /import AGENT or /import FOLDER shows the preview, and its Import applies it"]
                     ["/IMPORT Preview" "Name what to preview: /import AGENT or /import FOLDER shows the preview, and its Import applies it"]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays to fix"))
    (editor/reset (model :editor)))
  (check (empty? ops) "no folder is read")
  (set home/admin-call was))

(deftest "/rename with a long name whose cut is the current name says the cut beside Already named"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "say hi" :prompt-id "c-1")
  (run-line model "/rename Billing work: a very long session title about refactoring the reconciliation service")
  (check (= "Named: Billing work: a very long session title about refactoring the · cut at a word (64-character limit)" (status-said model)) (status-said model))
  (array/clear calls)
  (run-line model "/rename Billing work: a very long session title about refactoring the reconciliation pipeline")
  (check (= "Already named “Billing work: a very long session title about refactoring the” · cut at a word (64-character limit)" (status-said model)) (status-said model))
  (check (empty? calls) (string/format "%q" calls))
  (set answers @{})
  (set commands/api-call was))

(deftest "/context history at 40 columns keeps the history's total, what the picked turn frees, and Enter's key"
  (stub)
  (def data (merge context-data
                   {"parts" @[@{"key" "history" "label" "history" "tone" "thought" "tokens" 1900 "items" @[]}]
                    "units" @[@{"turn_id" "t-1" "number" 1 "tokens" 447 "prompt" "Say the word blue, nothing else"}
                              @{"turn_id" "t-2" "number" 2 "tokens" 500 "prompt" "Run sleep 5 then say done"}
                              @{"turn_id" "t-3" "number" 3 "tokens" 500 "prompt" "Say the word yellow"}
                              @{"turn_id" "t-4" "number" 4 "tokens" 453 "prompt" "Run ls then say done" "terminal" true}]}))
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "history" "context" data "part" "history"})})
  (each [w h] [[40 16] [40 18] [60 24]]
    (def model (frame-model w h))
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (run-line model "/context history")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def screen (string/join rows "\n"))
    (def title (find |(string/find "Context / history" $) rows))
    (check (and title (string/find "1.9k" title)) (string/format "%d: the title keeps the total: %q" w title))
    (def picked (find |(string/find "› t1" $) rows))
    (check (and picked (string/find "447  −447" picked)) (string/format "%d: the picked turn says what it frees: %q" w picked))
    (check (string/find "evict" (or (find |(string/find "esc" $) rows) "")) (string/format "%d: Enter's key is named:\n%s" w screen))
    (when (= w 60)
      (check (string/find "−447  → 1.5k" picked) (string/format "wide, the history left too: %q" picked))
      (check (string/find "evict through" screen) screen))))

(deftest "/snapshot's answer wraps to its way back, in the shell's words"
  (def model (frame-model 60 20))
  (def was commands/admin-call)
  (var asked nil)
  (set commands/admin-call (fn [model op args then] (set asked op)
                             (then model "Snapshot 2026-12-20-2224 taken in 0.06s (1.3 MB): /snapshots switch 2026-12-20-2224 goes back to it" false)))
  (run-line model "/snapshot")
  (set commands/admin-call was)
  (check (= "image-save" asked) (string asked))
  (check (get-in model [:composer-status :wrap]) "a note that ends in what to do wraps")
  (def shown (string/join (map string/trim (string/split "\n" (status-shown model))) " "))
  (check (string/find "/snapshots switch 2026-12-20-2224 goes back to it" shown) shown)
  (history/replace-composer-text model ""))

(deftest "/profile verbs typed answer in the shell's sentences; the command line keeps its own words"
  (def model (frame-model 100 30))
  (run-line model "/profile create typedone")
  (def said (status-said model))
  (check (string/has-prefix? "Created typedone at " said) said)
  (check (string/has-suffix? "; /profile switch typedone runs it here" said) said)
  (check (not (string/find "nodecode -p" said)) said)
  (history/replace-composer-text model "")
  (run-line model "/profile delete typedone --yes")
  (check (= "Deleted typedone" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (def cli (profiles/profile-command ["create" "typedtwo"]))
  (check (string/has-prefix? "created typedtwo at " cli) cli)
  (check (string/has-suffix? "; `nodecode -p typedtwo' runs it" cli) cli)
  (check (= "deleted typedtwo" (profiles/profile-command ["delete" "typedtwo" "--yes"]))))

(deftest "/profile's pages read alike: capitalised subtitles, esc back, the row's name on the field, the folder the name typed makes"
  (def model (frame-model 100 30))
  (each [value label] [[:new "New profile"] [:new-blank "New empty profile"] [:new-all "New fork"]
                       [:import "Archive"] [:install "Repository"]]
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) value)
    (press model :enter)
    (def d (dialog/current model))
    (check (= label (d :input-label)) (string/format "%j: %j" value (d :input-label)))
    (def sub (d :subtitle))
    (check (= sub (util/capitalized sub)) (string/format "%j opens with a capital: %j" value sub))
    (check (= "esc back" (string/slice (d :hint) (- (length (d :hint)) 8))) (string/format "%j: %j" value (d :hint)))
    (check (not (string/find "roster" (d :hint))) (d :hint))
    (press model :escape) (press model :escape))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :new-blank)
  (press model :enter)
  (def d (dialog/current model))
  (check (string/has-suffix? "/<name>/" (d :input-context)) (d :input-context))
  (type-string model "ok")
  (check (string/has-suffix? "/profiles/ok/" (d :input-context)) (d :input-context))
  (press model :backspace) (press model :backspace)
  (check (string/has-suffix? "/<name>/" (d :input-context)) (d :input-context))
  (press model :escape) (press model :escape)
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) "default")
  (press model :right)
  (def h ((dialog/current model) :hint))
  (check (and (string/find "esc/← back" h) (not (string/find "roster" h))) h)
  (press model :escape) (press model :escape))

(deftest "every list's footer says ↑↓ navigate and type search alike, whatever keys its own hint names"
  (defn key-row [model]
    (find |(and (string/find " esc " $) (string/find " close" $)) (map mouse/plain-frame-row (frame/compose-frame model))))
  (def model (frame-model 140 30))
  (def two [(dialog/picker-row :label "Fresh from files" :value "fresh") (dialog/picker-row :label "first" :value "first")])
  # A hand-written list of keys with neither, as /snapshots gives.
  (dialog/open-picker-dialog model "Snapshots" two (fn [model v] nil)
                             :searchable true :search-placeholder "Type to search snapshots…"
                             :footer-hints [["enter" "switch"] ["esc" "close"]])
  (def row (key-row model))
  (check (and row (string/find "close   ↑↓  navigate   type  search" row)) (string "after Esc's: " row))
  (press model :escape)
  # A hint that names its own extra key keeps it after the two.
  (dialog/open-picker-dialog model "Models" two (fn [model v] nil)
                             :searchable true :hint "enter select  esc close  tab next tab")
  (def row (key-row model))
  (check (and row (string/find "close   ↑↓  navigate   type  search   tab  next tab" row)) row)
  (press model :escape)
  # Said once when the hint names them already.
  (dialog/open-picker-dialog model "Themes" two (fn [model v] nil)
                             :searchable true :hint "enter select  esc close  ↑↓ navigate  type search")
  (def row (key-row model))
  (check (and row (= 1 (length (string/find-all "navigate" row))) (= 1 (length (string/find-all "type  search" row)))) row)
  (press model :escape)
  # One row walks nowhere; a field that takes a question is no search.
  (dialog/open-picker-dialog model "One" [(dialog/picker-row :label "only" :value 1)] (fn [model v] nil)
                             :searchable true :search-placeholder "Ask a follow-up…"
                             :footer-hints [["enter" "follow up"] ["esc" "close"]])
  (def row (key-row model))
  (check (and row (not (string/find "navigate" row)) (not (string/find "search" row))) row)
  (press model :escape))

(deftest "a search that leaves one row drops ↑↓ navigate, though the panel's own keys name it"
  (defn key-row [model]
    (find |(string/find " esc " $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (def model (frame-model 80 24))
  # /help's keys are a set written by hand, ↑↓ among them.
  (frame/run-slash model "/help")
  (check (string/find "↑↓  navigate" (or (key-row model) "")) "many rows: the arrows")
  (type-string model "execs")
  (def row (key-row model))
  (check (and row (string/find "clear search" row) (not (string/find "navigate" row))) (string "/help, one row: " row))
  (press model :escape) (press model :escape)
  # A hint string naming the arrows, as /models' tabs give.
  (dialog/open-picker-dialog model "Backup" [(dialog/picker-row :label "Add a backup…" :value :add)
                                            (dialog/picker-row :label "other" :value :other)]
                             (fn [model v] nil) :searchable true
                             :hint "enter select  esc close  ↑↓ navigate  tab next tab")
  (type-string model "backup")
  (def row (key-row model))
  (check (and row (string/find "tab  next tab" row) (not (string/find "navigate" row))) (string "a hint's arrows, one row: " row))
  (press model :escape) (press model :escape))

(deftest "/profile: the home running here offers no Enter in its key row, listed or not, and Enter keeps the roster"
  (defn key-row [model]
    (find |(string/find " esc " $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (with-home (fn []
    (def model (frame-model 100 30))
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) :here)
    (def row (key-row model))
    (check (and row (string/find "esc  close" row) (not (string/find "enter" row))) (string "not listed: " row))
    (press model :escape)))
  # A home of the roster running here: no switch, but → still opens its actions.
  (def was (paths/home))
  (util/mkdirp (paths/profile-home "work"))
  (paths/set-home! (paths/profile-home "work"))
  (defer (paths/set-home! was)
    (def model (frame-model 100 30))
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) "work")
    (def row (key-row model))
    (check (and row (string/find "→  more" row) (not (string/find "enter" row)) (not (string/find "delete" row)))
           (string "listed: " row))
    (press model :enter)
    (check (= :profiles (get (dialog/current model) :kind)) "the roster stays open")
    (check (= "work" (dialog/picker-highlighted-value (dialog/current model))) "seated on the same row")
    (check (= "Already running here: work" (status-said model)) (status-said model))
    (press model :escape)))

(deftest "/profile: New profile from it on the home running here says a clone of the home running here"
  (defn detail-of [r] (get (find |(= :from ($ 2)) (home/profile-actions r)) 1))
  (check (= "a clone of the home running here" (detail-of @{:name "h" :home home-dir :current true})) (detail-of @{:name "h" :home home-dir :current true}))
  (check (= "a clone of this home rather than the one running" (detail-of @{:name "p" :home home-dir})) "another home keeps rather than the one running"))

(deftest "/profile: the home running here from outside the roster offers → more, and Esc comes back to its row"
  (with-home (fn []
    (def model (frame-model 100 30))
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) :here)
    (def hint (((dialog/current model) :hint-for) (dialog/current model)))
    (check (string/find "→ more" hint) hint)
    (press model :right)
    (check (index-of "Export its home…" (labels model)) (string/format "%j" (labels model)))
    (check (index-of "New profile from it…" (labels model)) "the clone of the home running here is offered")
    (press model :escape)
    (check (deep= @[(paths/profile-name) "default"] (array/slice (labels model) 0 2)) "back on the roster")
    (check (= :here (dialog/picker-highlighted-value (dialog/current model))) "seated on its row")
    (press model :escape))))

(deftest "/profile NAME with words after it is refused for those words, the home's name kept"
  (with-home (fn []
    (def model (frame-model 100 30))
    (each [line said] [["/profile default extra" "/profile default takes nothing after it (not “extra”)"]
                       [(string "/profile " (paths/profile-name) " x") (string "/profile " (paths/profile-name) " takes nothing after it (not “x”)")]]
      (run-line model line)
      (check (= said (status-said model)) (string line ": " (status-said model)))
      (check (= line (editor/value (model :editor))) (string line " stays on the line"))
      (history/replace-composer-text model "")))))

(deftest "/profile: the default home booting as the fallback offers neither Stop booting nor Boot it by default"
  (defn labels-of [r] (map first (home/profile-actions r)))
  (def fallback (labels-of @{:name "default" :sticky true}))
  (check (not (index-of "Stop booting it by default" fallback)) (string/format "%j" fallback))
  (check (not (index-of "Boot it by default" fallback)) (string/format "%j" fallback))
  (check (index-of "Stop booting it by default" (labels-of @{:name "work" :sticky true})) "another home booting by default can stop")
  (check (index-of "Boot it by default" (labels-of @{:name "default"})) "default, while another boots, can take it back"))

(deftest "/profile keeps its verbs' names for itself, and a home already named so leaves them working"
  (each v profiles/profile-verbs
    (each w [(v :name) ;(v :aliases)]
      (check (index-of w paths/reserved-profile-names) (string w " is reserved"))))
  (def model (frame-model 100 30))
  (run-line model "/profile create help")
  (check (string/find "The name help is reserved" (status-said model)) (status-said model))
  (check (= "/profile create help" (editor/value (model :editor))) "the line stays to fix")
  (history/replace-composer-text model "")
  # Homes made before the words were reserved.
  (each name ["help" "list"] (util/mkdirp (paths/profile-home name)))
  (run-line model "/profile help")
  (check (= "/profile help" ((dialog/current model) :title)) "help opens the verbs")
  (press model :escape)
  (run-line model "/profile list")
  (check (string/has-prefix? "Profiles" ((dialog/current model) :title)) ((dialog/current model) :title))
  (check (find |(= "help" ($ :value)) ((dialog/current model) :rows)) "and the roster still lists the home named help")
  (press model :escape)
  (each name ["help" "list"] (util/rm-rf (paths/profile-home name))))

(deftest "/snapshots rename refuses fresh and help, words its verbs read as something else"
  (def model (frame-model 100 30))
  (def was commands/snapshot-names)
  (def was-admin commands/admin-call)
  (def asked @[])
  (set commands/snapshot-names (fn [] @["before-tests"]))
  (set commands/admin-call (fn [model op args then] (array/push asked op)))
  (each [new word] [["fresh" "fresh"] ["Fresh" "fresh"] ["HELP" "help"] ["restore" "restore"]]
    (def line (string "/snapshots rename before-tests " new))
    (run-line model line)
    (check (string/find (string word " is a word the snapshots keep for themselves") (string/ascii-lower (status-said model)))
           (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " stays on the line"))
    (history/replace-composer-text model ""))
  (check (empty? asked) "nothing sent")
  (set commands/admin-call was-admin)
  (set commands/snapshot-names was))

(deftest "/profile with a home's name misspelt names the home it nearly spells, as a profile or verb"
  (def model (frame-model 100 30))
  (each [line said] [["/profile defualt" "No profile or verb named “defualt”: did you mean “default”? /profile lists the homes, /profile help the verbs"]
                     ["/profile defaul" "No profile or verb named “defaul”: did you mean “default”? /profile lists the homes, /profile help the verbs"]
                     ["/profile nosuch" "No profile or verb named “nosuch”: /profile lists the homes, /profile help the verbs"]
                     # A verb's help takes a verb, not a home: that word stays a verb.
                     ["/profile -h defualt" "No verb named “defualt”: /profile help lists them"]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " stays on the line"))
    (history/replace-composer-text model ""))
  (check (string/has-prefix? "Usage: /profile [NAME|VERB] · " (slash/usage-text "profile")) (slash/usage-text "profile")))

(deftest "/snapshots list with words after it refuses those words, as /snapshots fresh x does"
  (def model (frame-model 100 30))
  (each [line said] [["/snapshots list x" "/snapshots list takes nothing after it (not “x”)"]
                     ["/snapshots fresh x" "/snapshots fresh takes nothing after it (not “x”)"]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " keeps the line"))
    (history/replace-composer-text model "")))

(deftest "/gc with a word that is no choice names that word, and says bare /gc offers both"
  (def model (frame-model 100 30))
  (each [line said] [["/gc nope" "No choice named “nope”: /gc takes show or reset; /gc alone offers both"]
                     ["/gc list x" "No choice named “list”: /gc takes show or reset; /gc alone offers both"]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " keeps the line"))
    (history/replace-composer-text model "")))

(deftest "/import with a slip on an agent's name names the agent it nearly spells, and where the agents are listed"
  (def model (frame-model 100 30))
  (each [line said] [["/import codx" "No agent or folder named “codx”: did you mean “codex”? /import alone lists the agents found here"]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " keeps the line"))
    (history/replace-composer-text model "")))

(deftest "/profile with a home's name in another case is that home, as a verb is in any case"
  (def model (frame-model 100 30))
  (defn rows-of [line]
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (run-line model line)
    (def d (dialog/current model))
    (check d (string line " opens what the home takes, not: " (status-said model)))
    (def labels (when d (map |($ :label) (d :rows))))
    (history/replace-composer-text model "")
    (dialog/set-dialog model nil)
    labels)
  (def want (rows-of "/profile default"))
  (check (and want (not (empty? want))) "the home's actions")
  (check (deep= want (rows-of "/profile Default")) "/profile Default opens default's actions")
  (check (deep= want (rows-of "/profile DEFAULT")) "/profile DEFAULT opens default's actions")
  (run-line model "/profile Default extra")
  (check (= "/profile default takes nothing after it (not “extra”)" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/import with a word near no agent's name lists the agents it takes, not only those found here"
  (def model (frame-model 100 30))
  (run-line model "/import nosuchagent")
  (def said (status-said model))
  (check (string/has-prefix? "No agent or folder named “nosuchagent”: /import takes an agent (" said) said)
  (each name (worlds/world-names) (check (string/find name said) (string name " is named: " said)))
  (check (string/has-suffix? "), a folder or OWNER/REPO; /import alone lists the agents found here" said)
         (string "names the repository form /import -h does: " said))
  (check (= "/import nosuchagent" (editor/value (model :editor))) "the line stays")
  (history/replace-composer-text model "")
  # A slip names the agent it nearly spells, and no list.
  (run-line model "/import codx")
  (check (= "No agent or folder named “codx”: did you mean “codex”? /import alone lists the agents found here" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/export Somewhere else: Enter on an empty Path is refused in the field, nothing written"
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/export")
  (press model :down) (press model :enter)
  (def field (dialog/current model))
  (check (= "Path" (field :input-label)) "the path field")
  (press model :enter)
  (check (= field (dialog/current model)) "the field stays open")
  (check (= "Type a folder or a file first, or Esc to go back" (field :input-context)) (string (field :input-context)))
  (check (= :danger (field :input-context-tone)) "said as a refusal")
  (put model :dialog nil))

(deftest "/context history offers Enter only on a turn it evicts through, not on the newest"
  (stub)
  (def data (merge context-data
                   {"parts" @[@{"key" "history" "label" "history" "tone" "thought" "tokens" 900 "items" @[]}]
                    "units" @[@{"turn_id" "t-1" "number" 1 "tokens" 447 "prompt" "Say the word blue"}
                              @{"turn_id" "t-2" "number" 2 "tokens" 453 "prompt" "Say the word teal" "terminal" true}]}))
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "history" "context" data "part" "history"})})
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/context history")
  (defn footer [] (or (find |(string/find "esc" $) (map mouse/plain-frame-row (frame/compose-frame model))) ""))
  (check (string/find "enter" (footer)) (string "t1 evicts: " (footer)))
  (press model :down)
  (check (not (string/find "enter" (footer))) (string "t2 is kept: " (footer)))
  (check (string/find "esc" (footer)) (footer))
  (put model :dialog nil)
  (set answers @{}))

(deftest "/import with a slip on an agent's name and more words names the agent, not a path"
  (def model (frame-model 100 30))
  (run-line model "/import cladue code")
  (check (= "No agent or folder named “cladue code”: did you mean “claude code”? /import alone lists the agents found here" (status-said model))
         (string "the whole line is near a label /import takes: " (status-said model)))
  (check (= "/import cladue code" (editor/value (model :editor))) "the line stays")
  (history/replace-composer-text model "")
  (run-line model "/import hermse agnet")
  (check (string/find "did you mean “hermes agent”?" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/import cladue xyz")
  (check (= "No agent or folder named “cladue xyz”: did you mean “claude”? /import claude takes nothing after it" (status-said model))
         (string "words that are no label's are more than an agent takes: " (status-said model)))
  (history/replace-composer-text model "")
  (run-line model "/import nosuchagent at all")
  (def said (status-said model))
  (check (string/has-prefix? "No agent or folder named “nosuchagent at all”: /import takes an agent (" said) said)
  (history/replace-composer-text model "")
  # A path is still read as a path.
  (run-line model "/import ./no such folder")
  (check (not (string/find "No agent or folder named" (or (status-said model) ""))) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/undo on a session with no prompt says so as /fork and /export do, and asks the gateway nothing"
  (def model (frame-model 100 30))
  (def lane-was commands/lane-call)
  (def asked @[])
  (set commands/lane-call (fn [model cmd then &] (array/push asked cmd) (then model @{"status" "rejected" "code" "noop"})))
  (run-line model "/undo")
  (check (= "Nothing to undo yet: the session has no prompt" (status-said model)) (status-said model))
  (check (empty? asked) (string/format "the gateway is not asked: %q" asked))
  (history/replace-composer-text model "")
  # /redo stays the gateway's: a head rewound to its start may bring turns back.
  (run-line model "/redo")
  (check (= 1 (length asked)) "redo asks the gateway")
  (set commands/lane-call lane-was))

(deftest "/export's notice is laid out again at the width a resize gives it"
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (def buf @"")
                              (while (and (not (string/find "\r\n\r\n" buf)) (net/read conn 4096 buf)))
                              (def body "# the session\n")
                              (net/write conn (string "HTTP/1.1 200 OK\r\nContent-Type: text/markdown\r\n"
                                                      "Content-Disposition: attachment; filename=\"s-home.md\"\r\n"
                                                      "Content-Length: " (length body) "\r\nConnection: close\r\n\r\n" body))))))
  (def model (frame-model 40 16))
  (put (model :client) :port (in (net/localname server) 1))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def rel "exp-resize-test/deep/folder/name/with/a/path/file-name.md")
  (run-line model (string "/export " (os/cwd) "/" rel))
  (def narrow (status-shown model))
  (check (string/find "\n" narrow) (string "at 40 columns it takes two rows: " narrow))
  (frame/update model (msg/window-size 100 30))
  (def wide (status-shown model))
  (check (= (string "Exported to ./" rel) (string/trim wide)) (string "at 100 columns the whole path on one row: " wide))
  (net/close server)
  (util/rm-rf (string (os/cwd) "/exp-resize-test")))

(deftest "/evict with a slip on a session with no prompt or an unsent fork says nothing can go, naming no turn it lacks"
  (stub)
  (def model (frame-model))
  (each args ["3/4" "halff" "through" "through t5" "t1" "200"]
    (editor/reset (model :editor))
    (run-line model (string "/evict " args))
    (check (= "Nothing to evict yet: the session has no prompt" (status-said model)) (string "/evict " args ": " (status-said model)))
    (check (= (string "/evict " args) (editor/value (model :editor))) "the line typed is kept"))
  (editor/reset (model :editor))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (put model :standby-fork @{"id" "s-home" "parent_id" "s-up" "message_count" 0 "unsent" true})
  (each args ["3/4" "through"]
    (editor/reset (model :editor))
    (run-line model (string "/evict " args))
    (check (string/has-prefix? "Nothing to evict yet: " (status-said model)) (string "an unsent fork, /evict " args ": " (status-said model)))
    (check (not (string/find "t1" (status-said model))) "no example names a turn"))
  (check (empty? calls) "and the gateway is not asked"))

(deftest "/import: Esc in the folder field goes back to the list of agents, after a refusal too"
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then] (then model "no home at /nonexist/x" true)))
  (def model (frame-model 60 24))
  (run-line model "/import")
  (press model :up) (press model :enter)
  (check (= "enter read  esc back" ((dialog/current model) :hint)) ((dialog/current model) :hint))
  (type-string model "/nonexist/x") (press model :enter)
  (check (= "Folder" ((dialog/current model) :input-label)) "refused under the field")
  (press model :escape)
  (def d (dialog/current model))
  (check (and d (nil? (d :input-label)) (= :folder (dialog/picker-highlighted-value d))) "back on the list, A folder… highlighted")
  (press model :escape)
  (check (nil? (dialog/current model)) "and Esc there puts /import away")
  (set home/admin-call was))

(deftest "/import with an agent's name then a slip on the rest of its label names the label, not the extra words"
  (def model (frame-model 100 30))
  (run-line model "/import claude cod")
  (check (= "No agent or folder named “claude cod”: did you mean “claude code”? /import alone lists the agents found here" (status-said model))
         (status-said model))
  (check (= "/import claude cod" (editor/value (model :editor))) "the line stays")
  (history/replace-composer-text model "")
  (run-line model "/import claude extra words")
  (check (string/find "/import claude takes nothing after it" (status-said model)) (string "words no label's are still refused: " (status-said model)))
  (history/replace-composer-text model ""))

(deftest "/import with empty quotes reads no folder and says the quotes hold no path"
  (def was home/admin-call)
  (def asked @[])
  (set home/admin-call (fn [model op args then] (array/push asked (get-in args [0 "source"]))))
  (each line ["/import ''" "/import \"\"" "/import ' '"]
    (array/clear asked)
    (def model (frame-model 100 30))
    (run-line model line)
    (check (empty? asked) (string line ": the session's folder is not read: " (string/format "%j" asked)))
    (check (= "/import: the quotes hold no path: type the path between them" (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays to fix")))
  (set home/admin-call was))

(deftest "/evict and /export on a stored session that holds no turn say so before any menu"
  (stub)
  (def model (frame-model))
  # A fork rewound to its start: its screen shows a note, no turn.
  (ig/ingest-system-notice (model :state) "Rewound to the start · /redo goes forward, /tree lists every turn" :retention :live-only)
  (run-line model "/evict")
  (check (nil? (dialog/current model)) "no Evict menu opens")
  (check (= "Nothing to evict yet: the session has no turn" (status-said model)) (status-said model))
  (run-line model "/evict half")
  (check (= "/evict half" (string/trim (editor/value (model :editor)))) "a typed amount keeps its line")
  (history/replace-composer-text model "")
  (run-line model "/export")
  (check (nil? (dialog/current model)) "no Export menu opens")
  (check (= "Nothing to export yet: the session has no turn" (status-said model)) (status-said model))
  (check (empty? calls) (string/format "the gateway is not asked: %j" calls)))

(deftest "every text field's key row offers ctrl+u clear: /rename, /profile's New profile"
  (with-home (fn []
    (def model (frame-model 100 30))
    (defn key-row []
      (find |(string/find "esc" $) (reverse (map mouse/plain-frame-row (frame/compose-frame model)))))
    (run-line model "/rename")
    (check (= "Rename session" ((dialog/current model) :title)) "the rename field opens")
    (check (peg/find '(* "esc" :s+ "cancel" :s+ "ctrl+u" :s+ "clear") (key-row)) (string "/rename: " (key-row)))
    (press model :escape)
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
    (check (peg/find '(* "ctrl+u" :s+ "clear") (key-row)) (string "New profile: " (key-row)))
    (press model :escape) (press model :escape))))

(deftest "a session opened with no turn on its head, spent before, shows its occupancy as a rewind to its start does"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] @{"context" @{"total" 3200 "estimated" true "window" 1000000}}})
  (def model (frame-model 100 30))
  # A fork rewound to its start, opened from the list: its replay has no
  # turn, but the session spent in rounds since undone.
  (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                        "accumulated_frames" []
                                        "session_usage" @{"input_tokens" 20 "cached_input_tokens" 5000 "output_tokens" 3
                                                          "total_tokens" 5023 "cost_known" true "cost_usd" 0.0004}}})
  (def parts (map first (or (paint/header-status-parts model) [])))
  (check (find |(= "~0.3%/1M" $) parts) (string/format "the header's share of the window: %j" parts))
  (check (paint/context-gauge-segs model 20) "the footer's meter"))

(deftest "/export's This folder is cut where painted: a resize keeps the folder's end, a wider window shows more"
  (stub)
  (defn folder-row [model]
    (find |(string/find "This folder" $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (def there "/srv/s/277907002467/scratchpad/agents/r52b/home/work")
  (each [[w h] [w2 h2]] [[[100 30] [50 20]] [[40 16] [100 30]]]
    (def model (frame-model w h))
    (frame/note-session-cwd model there)
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (run-line model "/export")
    (frame/update model (msg/window-size w2 h2))
    (def r (string/trimr (or (folder-row model) "")))
    (check (string/has-suffix? "/home/work/" r) (string w " then " w2 " columns, the folder's end: " r))
    (when (= w2 100)
      (check (string/find there r) (string "at 100 columns the whole folder: " r)))))

(deftest "a rewind to the start says how its turns come back in words true of one undone turn or of three, and of the session opened again"
  (def lane-was commands/lane-call)
  (defn ev [type payload turn] {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (each n [1 3]
    (def said "Rewound to the start · /redo goes forward, /tree lists every turn")
    (def model (frame-model 100 30))
    (set commands/lane-call (fn [model cmd then &]
                              (then model @{"status" "accepted"
                                            "response" @{"turn_id" "" "undone_prompt" "say hi" "redo_available" true
                                                         "conflicts" 0 "undone_turns" n}})))
    (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                          "title" "Main"
                                          "accumulated_frames"
                                          [{"event" (ev "turn.input_committed" {"content" "say hi" "role" "user"} "t1")}
                                           {"event" (ev "turn.started" {"input" "say hi"} "t1")}
                                           {"event" (ev "turn.completed" {} "t1")}]}})
    (run-line model "/undo")
    (put model :resync-pending true)
    (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
                                          "title" "Main" "accumulated_frames" []}})
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find said screen) (string n ": " screen)))
  (set commands/lane-call lane-was))

(deftest "words after a choice that takes nothing are refused in one clause, not said twice"
  (check (= "/usage 7 days takes nothing after it (not “x”)"
            (verbs/extra-words-text "7 days" ["x"] "/usage 7 days takes nothing after it" :command "usage"))
         "the usage clause alone, the words after it named")
  (check (= "/context history takes nothing after it (not “x” “y”)"
            (verbs/extra-words-text "history" ["x" "y"] "/context history takes nothing after it" :command "context"))
         "every word named")
  (check (= "/gateway: setup does not take “x”: /gateway setup takes one channel"
            (verbs/extra-words-text "setup" ["x"] "/gateway setup takes one channel" :command "gateway"))
         "a usage saying what it does take keeps both clauses"))

(deftest "/status names the default model /settings shows, and this session's model beside it when a pin moved it"
  (def screen (status-screen 100 30 "" :default "claude-haiku-x" :session "claude-fable-x"))
  (check (peg/find '(* "Default model" :s+ "claude-haiku-x · anthropic") screen) screen)
  (check (peg/find '(* "Session model" :s+ "claude-fable-x · anthropic") screen) screen)
  (check (not (peg/find '(* "Default model" :s+ "claude-fable-x") screen)) "the session's model is not called the default")
  (def same (status-screen 100 30 "" :default "claude-haiku-x"))
  (check (peg/find '(* "Default model" :s+ "claude-haiku-x · anthropic") same) same)
  (check (not (string/find "Session model" same)) "no second row when the session runs on the default"))

(deftest "/status names the session's model row whole at 56 and 40 columns"
  (each [w h] [[56 18] [40 16]]
    (def screen (status-screen w h "" :default "claude-haiku-x" :session "claude-fable-x"))
    (check (peg/find '(* "Session model" :s+ "claude") screen) (string w ": " screen))))

(deftest "/profile Export refuses a file already there, as /export does, and ! replaces it"
  (def name "exp-over")
  (profiles/create-profile name)
  (def dir (util/path-join home-dir "exp-over-dir"))
  (util/mkdirp dir)
  (def notes (util/path-join dir "notes.tar.gz"))
  (spit notes "important notes")
  (def model (frame-model 100 30))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) name)
  (press model :right)
  (dialog/picker-reseat-selection (dialog/current model) :export)
  (press model :enter)
  (type-string model (string dir "/../exp-over-dir/notes.tar.gz")) (press model :enter)
  (check (string/has-suffix? "file named notes.tar.gz is already there; end the path with ! to replace it" ((dialog/current model) :input-context))
         ((dialog/current model) :input-context))
  (check (= "important notes" (string (slurp notes))) (string "the file is kept: " (slurp notes)))
  (press model :escape) (press model :escape)
  (history/replace-composer-text model "")
  (run-line model (string "/profile export " name " " notes))
  (check (= "important notes" (string (slurp notes))) "typed, the file is kept too")
  (check (string/find "is already there" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model (string "/profile export " name " " dir "/../exp-over-dir/notes.tar.gz!"))
  (check (= (string "Exported " name " to ~/exp-over-dir/notes.tar.gz") (status-said model)) (status-said model))
  (check (not= "important notes" (string (slurp notes))) "! replaces it")
  (history/replace-composer-text model ""))

(deftest "/profile Export into a folder writes a dated archive in it, and a bare name gets .tar.gz"
  (def name "exp-dir")
  (profiles/create-profile name)
  (def dir (util/path-join home-dir "exp-dir-out"))
  (util/mkdirp dir)
  (def d (os/date (os/time) true))
  (def dated (string/format "nodecode-profile-exp-dir-%04d-%02d-%02d" (d :year) (inc (d :month)) (inc (d :month-day))))
  (each [typed file] [[(string dir "/") (string dated ".tar.gz")] [dir (string dated "-2.tar.gz")]
                      [(util/path-join dir "bare") "bare.tar.gz"]]
    (def model (frame-model 100 30))
    (run-line model (string "/profile export " name " " typed))
    (check (util/file? (util/path-join dir file)) (string typed ": " (status-said model)))
    (check (= (string "Exported " name " to ~/exp-dir-out/" file) (status-said model)) (status-said model))
    (history/replace-composer-text model ""))
  (def model (frame-model 100 30))
  (run-line model (string "/profile export " name " " (util/path-join dir "bare.tar.gz" "x.tar.gz")))
  (check (= "~/exp-dir-out/bare.tar.gz is a file, not a folder" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/profile's fields say a refusal as the typed command does, capitalised"
  (def model (frame-model 100 30))
  (spit (util/path-join home-dir "plain.md") "# not an archive\n")
  (each [path] [[(util/path-join home-dir "plain.md")] [(util/path-join home-dir "nothere.tgz")]]
    (run-line model (string "/profile import " path))
    (def typed (status-said model))
    (history/replace-composer-text model "")
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) :import)
    (press model :enter)
    (type-string model path) (press model :enter)
    (def said ((dialog/current model) :input-context))
    (check (= typed said) (string/format "%q / %q" typed said))
    (check (peg/match ~(range "AZ") said) said)
    (press model :escape) (press model :escape)
    (history/replace-composer-text model "")))

(deftest "/profile export says the archive's name in full, from the working folder when the path typed was relative, at 60 columns and in its field"
  (def name "exp-rel")
  (profiles/create-profile name)
  (def out (util/path-join home-dir "exp-rel-out"))
  (def work (util/path-join home-dir "exp-rel-work"))
  (util/mkdirp out) (util/mkdirp work)
  (def d (os/date (os/time) true))
  (def dated (string/format "nodecode-profile-exp-rel-%04d-%02d-%02d" (d :year) (inc (d :month)) (inc (d :month-day))))
  (def was (os/cwd))
  (os/cd work)
  (defer (os/cd was)
    (def model (frame-model 60 24))
    (run-line model (string "/profile export " name " ../exp-rel-out"))
    (def want (string "Exported " name " to ../exp-rel-out/" dated ".tar.gz"))
    (check (= want (status-said model)) (status-said model))
    (def [lines _ _ cut] (composer/composer-status-lines model 60))
    (check (not cut) (string/format "not cut: %j" lines))
    (check (string/find (string dated ".tar.gz") (string/join (map string/trim lines) "")) (string/format "the name whole: %j" lines))
    (history/replace-composer-text model "")
    # The roster's field says it too, a path broken between its folders.
    (run-line model "/profile")
    (dialog/picker-reseat-selection (dialog/current model) name)
    (press model :right)
    (dialog/picker-reseat-selection (dialog/current model) :export)
    (press model :enter)
    (type-string model "../exp-rel-out") (press model :enter)
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find (string dated "-2.tar.gz") screen) screen)))

(deftest "/profile export to a place it cannot write says where it was asked, not the hidden folder it packs in"
  # /proc is there and takes no new folder: the packing folder beside the
  # archive cannot be made.
  (when (os/stat "/proc")
    (def model (frame-model 100 30))
    (run-line model "/profile export default /proc/x.tar.gz")
    (def said (status-said model))
    (check (string/has-prefix? "Could not write the archive to /proc/x.tar.gz: " said) said)
    (check (not (string/find ".making" said)) said)
    (check (get-in model [:composer-status :error-p]) "said as a refusal")))

(deftest "/profile help export says how PATH is read: a folder, a file given .tar.gz, and ! to replace one"
  (def model (frame-model 100 30))
  (run-line model "/profile help export")
  (def help (string/join (labels model) " "))
  (each words ["nodecode-profile-NAME-DATE.tar.gz" ".tar.gz is added" "ends in !"]
    (check (string/find words help) (string words ": " help)))
  (press model :escape))

(deftest "/import of a URL that names no repository says the URL once, then the shape it takes"
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then]
                         (then model "https://example.invalid/x.git names no repository: https://HOST/OWNER/REPO, or a GitHub /tree/REF/FOLDER URL" true)))
  (def model (frame-model 100 30))
  (run-line model "/import https://example.invalid/x.git")
  (check (= "“https://example.invalid/x.git” names no repository: https://HOST/OWNER/REPO, or a GitHub /tree/REF/FOLDER URL" (status-said model))
         (status-said model))
  (check (= "/import https://example.invalid/x.git" (editor/value (model :editor))) "the line stays to fix")
  (set home/admin-call was))

(deftest "/profile New promises a folder only for a name Enter makes: another is told the rule as it is typed"
  (def model (frame-model 60 24))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
  (def d (dialog/current model))
  (type-string model "Bad Name!")
  (check (= "Names take a-z, 0-9, _ and -, 64 at most, starting with a letter or digit" (d :input-context))
         (d :input-context))
  (check (not= :danger (d :input-context-tone)) "said in the field's own tone while typing")
  (repeat 9 (press model :backspace))
  (type-string model "Work")
  (check (= "Names are lower case, as in “work”" (d :input-context)) (d :input-context))
  (repeat 4 (press model :backspace))
  (type-string model "workbench")
  (check (string/has-suffix? "/workbench/" (d :input-context)) (d :input-context))
  (press model :escape) (press model :escape))

(deftest "/profile verbs take a home named in capitals as that home; a new name in capitals is told its lower case"
  (def model (frame-model 100 30))
  (profiles/create-profile "capsy")
  (def archive (util/path-join home-dir "capsy-caps.tar.gz"))
  (run-line model (string "/profile export CAPSY " archive))
  (check (util/file? archive) (status-said model))
  (check (string/has-prefix? "Exported capsy to " (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/profile use Capsy")
  (check (= "capsy" (paths/sticky-profile)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/profile use default")
  (history/replace-composer-text model "")
  (run-line model "/profile create Newcaps")
  (check (= "“Newcaps” is not a profile name: names are lower case, as in “newcaps”" (status-said model)) (status-said model))
  (check (not (util/dir? (paths/profile-home "newcaps"))) "nothing is made")
  (history/replace-composer-text model "")
  (util/rm-rf (paths/profile-home "capsy"))
  (os/rm archive))

(deftest "/doctor marks what needs doing and puts it first: a problem is never drawn as a passing check"
  (stub)
  (set answers @{["POST" "/api/gateway/doctor"]
                 @{"facts" @[@{"label" "cells" "detail" "4 loaded, none failed" "tone" "ok"}
                             @{"label" "gateway" "detail" "off — nothing keeps this organism running once its last shell closes" "tone" "warn" "remedy" "nodecode gateway on keeps it running"}
                             @{"label" "git" "detail" "/usr/bin/git" "tone" "ok" "remedy" "never said"}
                             @{"label" "session store" "detail" "unreadable" "tone" "danger" "remedy" "the log does not read back whole"}]}})
  (each [w h] [[100 50] [60 24]]
    (def model (frame-model w h))
    (run-line model "/doctor")
    (def d (dialog/current model))
    (check (= "Doctor" (get d :title)) (string/format "%q" (get d :title)))
    (def rows (d :rows))
    (check (deep= @["gateway" "session store" "cells" "git"] (map |($ :key) rows)) "problems first, in their order")
    (check (deep= @["✗" "✗" "✓" "✓"] (map |($ :mark) rows)) "a problem marked, a passing check marked")
    (check (deep= @[:warn :danger :success :success] (map |($ :mark-tone) rows)) "each mark in its tone")
    (check (deep= @[:warn :danger nil nil] (map |($ :tone) rows)) "a problem's words in its tone")
    (check (= "/usr/bin/git" ((rows 3) :label)) "a passing check carries no remedy")
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "✗" screen) screen)
    (check (string/find "keeps it running" screen) (string "the remedy is shown at " w ":\n" screen))
    (check (not (peg/find ~(* "\n" (some " ") "gateway  ") screen)) (string "a wrapped detail's rows do not say the label again at " w ":\n" screen))
    (check (< (string/find "✗ gateway" screen) (string/find "✓ cells" screen)) (string "the problem is drawn first at " w ":\n" screen))
    (press model :escape)))

(deftest "/fork's note never wraps one word onto a row: at 40-41 columns the short form, at 44 the instruction whole"
  (stub)
  (def was-switch home/switch-to)
  (set home/switch-to (fn [model sid] (prompt-stash/end-move model)))
  (set answers @{["POST" "/api/gateway/sessions"] (fn [body] @{"session_id" (body "session_id")})})
  (defn forked [w]
    (def model (frame-model w 16))
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (put model :session-title "A rather long session name")
    (run-line model "/fork")
    (def rows (map string/trim (string/split "\n" (status-shown model))))
    [(length rows) (string/join rows " ")])
  (each w [40 41]
    (check (deep= [1 "Forked: send to keep"] (forked w)) (string/format "%d: %j" w (forked w))))
  (check (deep= [1 "Forked: send a prompt to keep it"] (forked 44)) (string/format "44: %j" (forked 44)))
  (set home/switch-to was-switch)
  (stub))

(deftest "/context: on a part's page and over time, ← goes back to /context's list as Esc does, and the footer says so"
  (stub)
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [body] (if (= "/context time" (body "line"))
                              @{"text" "round 1  5.2k\nround 2  6.0k"}
                              @{"text" "context" "context" context-data}))})
  (def model (frame-model 80 24))
  (run-line model "/context")
  (press model :down) (press model :enter)
  (check (= "Context / tools" ((dialog/current model) :title)))
  (def rows (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "esc/←  back" rows) rows)
  (press model :left)
  (check (= "Context" ((dialog/current model) :title)) "← went back")
  (check (not (string/find "takes no typing" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")))
         "and no note on typing")
  (press model :end) (press model :enter)
  (check (= "Context / over time" ((dialog/current model) :title)))
  (check (string/find "esc/←  back" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")))
  (press model :left)
  (check (= "Context" ((dialog/current model) :title)) "← went back from over time")
  (press model :escape))

(deftest "/profile: a home's actions page says enter select, as the other single-choice pickers do"
  (with-home (fn []
    (def model (frame-model 100 30))
    (home/open-profile-actions model "default")
    (def d (dialog/current model))
    (check (string/has-prefix? "enter select" (d :hint)) (d :hint))
    (press model :escape))))

(deftest "/doctor's search field names what it searches, as every picker's does"
  (stub)
  (set answers @{["POST" "/api/gateway/doctor"]
                 @{"facts" @[@{"label" "git" "detail" "missing" "tone" "warn" "remedy" "install git"}]}})
  (def model (frame-model 100 30))
  (run-line model "/doctor")
  (def text (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Type to search checks…" text) text)
  (press model :escape))

(deftest "/profile New promises no folder for a reserved name or a home already there"
  (def model (frame-model 60 24))
  (profiles/create-profile "taken")
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
  (def d (dialog/current model))
  (type-string model "default")
  (check (not (string/has-prefix? "enter makes" (d :input-context))) (d :input-context))
  (check (string/find "reserved" (d :input-context)) (d :input-context))
  (repeat 7 (press model :backspace))
  (type-string model "taken")
  (check (string/find "already exists" (d :input-context)) (d :input-context))
  (repeat 5 (press model :backspace))
  (type-string model "fresh")
  (check (string/has-suffix? "/fresh/" (d :input-context)) (d :input-context))
  (press model :escape) (press model :escape)
  (profiles/delete-profile "taken"))

(deftest "/status lists under Needs a look the health facts /doctor marks ✗, with what to do"
  (def lane commands/lane-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" "channel-kit 0.1.0 peripheral LOADED\n"}})))
  (set commands/api-call
       (fn [model method path body then]
         (then model (if (= path "/api/gateway/health")
                       @[@{"key" "model" "label" "default model" "detail" "acme/rocket" "tone" "ok"}
                         @{"key" "cells" "label" "cells" "detail" "cron did not start" "tone" "danger" "remedy" "see why in /cells"}
                         @{"key" "section" "label" "channels.slack" "detail" "still needed: bot token" "tone" "warn"
                           "remedy" "/settings sets it"}]
                       @{}))))
  (def model (frame-model 120 36))
  (commands/open-status-dialog model)
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/api-call api)
  (check (string/find "Needs a look" screen) screen)
  (check (string/find "channels.slack" screen) screen)
  (check (string/find "still needed: bot token — /settings sets it" screen) screen)
  (check (not (string/find "cron did not start" screen)) "the cells' fact is left to the failed cells' own rows")
  (check (not (string/find "acme/rocket — " screen)) "a fact that is fine is no problem"))

(deftest "a short status cut to a short window's one row keeps its key word over a read hint"
  # ctrl+o on a 30x10 window: the view's name alone, where the sentence
  # does not fit; the sentence again on a wider window.
  (def model (frame-model 30 10))
  (frame/toggle-tool-detail model :developer)
  (frame/toggle-tool-detail model)
  (check (= "Standard view" (string/trim (status-shown model))) (status-shown model))
  (frame/toggle-tool-detail model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (some |(string/find "Developer view" $) rows) (string/join rows "\n"))
  (check (not (some |(string/find "… read" $) rows)) (string/join rows "\n"))
  (put model :term-width 80)
  (check (= "Switched to Developer view" (string/trim (status-shown model))) (status-shown model))
  # A short note the row nearly holds keeps its words, not a read hint.
  (put model :term-width 40)
  (composer/show-status model "Already a fresh session: nothing to clear")
  (check (= "Already a fresh session:…" (string/trim (status-shown model))) (status-shown model))
  # A note on the 30-column row keeps its words, cut at a word, with no
  # read hint taking them; a failure still says a click reads it.
  (put model :term-width 30)
  (each [said want] [["Already in this session" "Already in this…"]
                     ["Already a fresh session: nothing to clear" "Already a fresh…"]
                     ["Nothing saved: channel-discord is off again" "Nothing saved:…"]]
    (composer/show-status model said)
    (check (= want (string/trim (status-shown model))) (status-shown model)))
  (composer/show-status model "Nothing saved: channel-discord is off again" :error-p true)
  (check (string/has-suffix? "… read" (status-shown model)) (status-shown model))
  (put model :composer-status nil))

(deftest "/status's health problems leave every other row at the panel's left edge"
  # A long check name (channels.telegram) once sized a key column every
  # row below sat past, 21 columns of blank on each.
  (def lane commands/lane-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then] (then model {"response" {"version" "1" "pid" 1 "cells" "channel-kit 0.1.0 peripheral LOADED\n"}})))
  (set commands/api-call
       (fn [model method path body then]
         (then model (if (= path "/api/gateway/health")
                       @[@{"key" "section" "label" "channels.telegram" "detail" "still needed: token" "tone" "warn"
                           "remedy" "/settings sets it"}]
                       @{}))))
  (def model (frame-model 100 30))
  (commands/open-status-dialog model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/api-call api)
  (def screen (string/join rows "\n"))
  (defn col [word] (some |(string/find word $) rows))
  (check (string/find "channels.telegram: still needed: token — /settings sets it" screen) screen)
  (check (= (col "channels.telegram") (col "Needs a look") (col "Version") (col "Runtime")) screen))

(deftest "a heading row given a tone is drawn in it"
  (def r (dialog/picker-row :label "Needs a look" :heading true :tone :danger))
  (check (= :danger ((first (dialog/dialog-entry-segs r false)) :tone)) (dialog/dialog-entry-segs r false))
  (def plain (dialog/picker-row :label "Runtime" :heading true))
  (check (= :muted ((first (dialog/dialog-entry-segs plain false)) :tone)) "a heading is muted otherwise"))

(deftest "/import github:OWNER/REPO that cannot be read names the repository once"
  (def was home/admin-call)
  (set home/admin-call (fn [model op args then]
                         (then model "https://github.com/nope/deeper could not be read: no such repository, or it is private" true)))
  (def model (frame-model 100 30))
  (run-line model "/import github:nope/deeper")
  (check (= "“https://github.com/nope/deeper” could not be read: no such repository, or it is private" (status-said model))
         (status-said model))
  (set home/admin-call was))

(deftest "/import OWNER/REPO that is no folder names the folder looked in as the footer does, at 60 columns"
  (def was home/admin-call)
  (def folder "/tmp/claude-0/s/277907002467/scratchpad/agents/r58b/home/work")
  (set home/admin-call (fn [model op args then]
                         (then model (string "no folder at “nope/deeper” in " folder
                                             ", and https://github.com/nope/deeper could not be read: no such repository, or it is private") true)))
  (def model (frame-model 60 24))
  (run-line model "/import nope/deeper")
  (def said (status-said model))
  (check (string/has-prefix? "No folder at “nope/deeper” in /…/" said) said)
  (check (string/find "home/work, and https://github.com/nope/deeper could not be read" said) said)
  (check (not (string/find "scratchpad" said)) said)
  (set home/admin-call was))

(deftest "a turn-running refusal goes when the turn ends, and the line it refused stays to send"
  (def model (frame-model))
  (def lane-was commands/lane-call)
  (set commands/lane-call (fn [model cmd then &] nil))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (each [line end] [["/evict half" "turn.cancelled"] ["/undo" "turn.cancelled"] ["/redo" "turn.failed"] ["/fork" "turn.failed"]]
    (put model :turn-in-flight "t-run")
    (run-line model line)
    (check (= (string "A turn is running: Esc stops it, then " line) (status-said model)) (status-said model))
    (frame/fold-event model @{"type" end "payload" @{} "metadata" @{"turn_id" "t-run" "occurred_at" "2026-12-11T00:00:00Z"}})
    (check (nil? (model :turn-in-flight)) "the turn is over")
    (check (= "" (status-said model)) (string line ": " (status-said model)))
    (check (= line (string/trim (editor/value (model :editor)))) "the line typed is kept")
    (history/replace-composer-text model ""))
  # Any other word said over a draft is left alone by the turn's end.
  (put model :turn-in-flight "t-run")
  (composer/show-status model "Something else" :held true)
  (frame/fold-event model @{"type" "turn.cancelled" "payload" @{} "metadata" @{"turn_id" "t-run" "occurred_at" "2026-12-11T00:00:00Z"}})
  (check (= "Something else" (status-said model)) (status-said model))
  (set commands/lane-call lane-was))

(deftest "header: beside a lone context share the title keeps the same two blank columns as beside the wider lane forms"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 100 20))
  (def title "Markdown formatting test with lists, table, code")
  (put model :session-title title)
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (put (model :state) :session-usage @{:input 7300 :output 0 :cached 0 :cost-known true :cost 0.03})
  (put (model :state) :context-usage @{:input 7000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
  (var first-whole nil)
  (each w (range 56 70)
    (frame/update model (msg/window-size w 20))
    (def h (or (find |(string/find "/1M" $) (array/slice (map mouse/plain-frame-row (frame/compose-frame model)) 0 3)) ""))
    (when (and (nil? first-whole) (string/find title h))
      (set first-whole w)
      (check (string/find (string title "  0.7%/1M") h) (string/format "%d: two blank columns before the lane: %q" w h))))
  (check (= 62 first-whole) (string/format "the whole title first shows at 62 columns, not %q" first-whole))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "/snapshots with a word it does not take lists its actions with one final or, as its usage line does"
  (def model (frame-model 100 20))
  (run-line model "/snapshots zz")
  (check (= "No action named “zz”: /snapshots takes switch NAME, fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them"
            (status-said model))
         (status-said model)))

(deftest "a session named with /rename before its first prompt says so when left with nothing kept"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title") "pending" true})})
  (def model (frame-model 100 30))
  (run-line model "/rename Empty named")
  (check (= "Named: Empty named · kept once you send a prompt" (status-said model)) (status-said model))
  (set commands/api-call was)
  (commands/switch-to model "s-other" |(composer/show-status $ "Opened “Sleepy parent”"))
  (check (= "Left “Empty named”: nothing was kept" (status-said model)) (status-said model))
  # With a draft typed it waits in the list by its draft: nothing is said.
  (def model (frame-model 100 30))
  (set commands/api-call home/api-call)
  (run-line model "/rename Empty named")
  (set commands/api-call was)
  (type-string model "half a thought")
  (commands/switch-to model "s-other" |(composer/show-status $ "Opened “Sleepy parent”"))
  (check (= "Opened “Sleepy parent”" (status-said model)) (status-said model))
  # A name the gateway kept (no prompt needed) is no loss.
  (def model (frame-model 100 30))
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (set commands/api-call home/api-call)
  (run-line model "/rename Kept name")
  (set commands/api-call was)
  (commands/switch-to model "s-other" |(composer/show-status $ "Opened “Sleepy parent”"))
  (check (= "Opened “Sleepy parent”" (status-said model)) (status-said model)))

(deftest "/doctor under 40 columns puts a check's name on its own row and its words under it, never a strip of bare '…'"
  (stub)
  (set answers @{["POST" "/api/gateway/doctor"]
                 @{"facts" @[@{"label" "channels.slack" "detail" "still needed: bot token · app token" "tone" "warn"}
                             @{"label" "channels.telegram" "detail" "off" "tone" "ok"}
                             @{"label" "cells" "detail" "4 loaded, none failed" "tone" "ok"}]}})
  (each [w h] [[30 12] [36 12]]
    (def model (frame-model w h))
    (run-line model "/doctor")
    (def screen (map mouse/plain-frame-row (frame/compose-frame model)))
    (def body (string/join screen "\n"))
    (check (not (find |(peg/match ~(* (any " ") "…" (any (set " │█▐▌"))  -1) $) screen))
           (string w ": no row of a bare …:\n" body))
    (check (find |(peg/find ~(* "✗ channels.slack" (any " ") (+ -1 (set "│█▐▌"))) $) screen)
           (string w ": the name stands alone on its row:\n" body))
    (def read (string/join (map |(string/trim (string/replace-all "█" "" $)) screen) " "))
    (check (string/find "✗ channels.slack still needed: bot token · app token" read)
           (string w ": the words read whole under it:\n" body))
    (press model :escape))
  # Wide enough, the names stay a column beside their words.
  (def model (frame-model 80 16))
  (run-line model "/doctor")
  (def screen (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(peg/find ~(* "✗ channels.slack" (some " ") "still needed") $) screen)
         (string "80: beside it:\n" (string/join screen "\n"))))

(deftest "/doctor at 43 to 46 columns stacks a check's words under its name rather than split a name such as allowed_channels beside the name column"
  (stub)
  (set answers @{["POST" "/api/gateway/doctor"]
                 @{"facts" @[@{"label" "channels.slack" "detail" "still needed: bot token · app token · allowed_channels or allowed_users" "tone" "warn"}
                             @{"label" "channels.telegram" "detail" "off" "tone" "ok"}]}})
  (each w [43 44 46]
    (def model (frame-model w 14))
    (run-line model "/doctor")
    (def screen (map mouse/plain-frame-row (frame/compose-frame model)))
    (def body (string/join screen "\n"))
    (check (find |(string/find "allowed_channels" $) screen) (string w ": the name reads whole on one row:\n" body))
    (check (find |(peg/find ~(* "✗ channels.slack" (any " ") (+ -1 (set "│█▐▌"))) $) screen)
           (string w ": the check's name stands alone on its row:\n" body))
    (press model :escape)))

(deftest "/doctor in a one-row list shows every word of a check's words as Down steps through them, none lost to an …"
  (stub)
  (def words "still needed: bot token · app token · allowed_channels or allowed_users — /settings sets it or set it in config.jsonc and restart its cell")
  (set answers @{["POST" "/api/gateway/doctor"]
                 @{"facts" @[@{"label" "channels.slack" "detail" words "tone" "warn"}
                             @{"label" "channels.telegram" "detail" "off" "tone" "ok"}]}})
  (def model (frame-model 30 6))
  (run-line model "/doctor")
  (def seen @{})
  (repeat 14
    (each row (map mouse/plain-frame-row (frame/compose-frame model))
      (each word (string/split " " (string/trim (string/replace-all "█" "" row))) (put seen word true)))
    (press model :down))
  (each word (string/split " " words)
    (check (seen word) (string/format "%q shows on some row: %q" word (sorted (keys seen)))))
  (press model :escape))

(deftest "the Rename field takes a typed `/rename NAME' as NAME, not as a name starting /rename"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 100 30))
  (commands/rename-session model "s-home" "")
  (type-string model "/rename Fork branch one")
  (press model :enter)
  (check (= "Fork branch one" (get-in (last calls) [2 "title"])) (string/format "%q" (last calls)))
  (check (= "Named: Fork branch one" (status-said model)) (status-said model))
  # Quoted as /rename takes it, the quotes go too.
  (commands/rename-session model "s-home" "Fork branch one")
  (each _ (range 20) (press model :backspace))
  (type-string model "/rename \"Second name\"")
  (press model :enter)
  (check (= "Second name" (get-in (last calls) [2 "title"])) (string/format "%q" (last calls)))
  # A name that only mentions the command is kept whole.
  (commands/rename-session model "s-home" "")
  (type-string model "Why /rename fails")
  (press model :enter)
  (check (= "Why /rename fails" (get-in (last calls) [2 "title"])) (string/format "%q" (last calls)))
  (set commands/api-call was))

(deftest "the Rename field takes a typed `/rename' alone as the command, opening the field again, not as an empty name"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 100 30))
  (def before (length calls))
  (commands/rename-session model "s-home" "Via name")
  (each _ (range 20) (press model :backspace))
  (type-string model "/rename")
  (press model :enter)
  (check (= before (length calls)) (string/format "nothing saved: %q" (slice calls before)))
  (def d (dialog/current model))
  (check (and d (= "Rename session" (d :title))) "the Rename field is open again")
  (check (= "Via name" (get d :input)) (string/format "pre-filled as it was: %q" (get d :input)))
  (check (not (string/find "cleared" (string (status-said model)))) (string (status-said model)))
  # A quoted empty name still clears it, as `/rename \"\"' does.
  (each _ (range 20) (press model :backspace))
  (type-string model "/rename \"\"")
  (press model :enter)
  (check (= "" (get-in (last calls) [2 "title"])) (string/format "%q" (last calls)))
  (press model :escape)
  (set commands/api-call was))

(deftest "the Rename field of a session named by its first prompt shows that name, muted, while it is empty"
  (def model (frame-model 100 30))
  (commands/rename-session model "s-other" "Run sleep 8 then say eight" nil :prompt "Run sleep 8 then say eight")
  (def d (dialog/current model))
  (check (= "" (d :input)) "the field still opens empty")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(and (string/find "Name" $) (string/find "Run sleep 8 then say eight" $)) rows) (string/join rows "\n"))
  (check (not (find |(string/find "(empty)" $) rows)) "no bare (empty)")
  (press model :escape)
  # Unnamed in the list (no title, only its prompt): the same.
  (commands/rename-session model "s-other" nil nil :prompt "Run ls\nthen say done")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Run ls then say done" $) rows) (string/join rows "\n"))
  (press model :escape)
  # A prompt longer than the field is cut at a word with an …, where the field ends.
  (def narrow (frame-model 40 14))
  (commands/rename-session narrow "s-other" nil nil :prompt "Run a very long first prompt that goes on and on well past forty columns")
  (def rows (map mouse/plain-frame-row (frame/compose-frame narrow)))
  (check (find |(string/find "Name  Run a very long first…" $) rows) (string/join rows "\n"))
  (press narrow :escape))

(deftest "/import CLAUDE names the agent by its label, as the /import list does, in its status, its refusal and its preview"
  (def was home/admin-call)
  (var later nil)
  (set home/admin-call (fn [model op args then] (set later [then model])))
  (def model (frame-model 60 24))
  (run-line model "/import CLAUDE")
  (check (= "Reading Claude Code…" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/import ./nowhere")
  (check (= "Still reading Claude Code: run this /import once that one answers" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  ((later 0) (later 1) "[providers] would import 1\nsummary: 1 to import · 0 skipped · 0 conflicts · 0 errors" false)
  (def shown (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Import  Claude Code" shown) (string "the preview's title:\n" shown))
  (check (not (string/find "CLAUDE" shown)) (string "not as typed:\n" shown))
  (press model :escape)
  (set home/admin-call was))

(deftest "a click on the quit note cut at 40x7 reads it in a sheet titled Note, with no answer search"
  (def model (frame-model 40 7))
  (put model :turn-in-flight true)
  (frame/update model (msg/key "q" :mod msg/mod-ctrl))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "A turn is running" $) rows))
  (check y (string "the note stands over the composer:\n" (string/join rows "\n")))
  (frame/update model (msg/mouse :click 10 (inc y) :button :left))
  (def sheet (dialog/current model))
  (check sheet "a click on the note opens it whole")
  (check (= "Note" (get sheet :title)) (string/format "titled Note: %j" (get sheet :title)))
  (check (not (get sheet :searchable)) "the note is read, not searched")
  (def sheet-rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (not (some |(or (string/find "Answer" $) (string/find "search the answer" $)) sheet-rows))
         (string "no Answer title or answer search:\n" (string/join sheet-rows "\n")))
  (press model :escape)
  (put model :turn-in-flight nil)
  (put model :exit-armed-at nil))

(deftest "/profile: Esc on a field a home's actions opened goes back to those actions, seated on that action"
  (with-home (fn []
    (def model (frame-model 100 30))
    (each [action context] [[:export " Export default"] [:export-whole " Export default whole"] [:from " New from default"]]
      (home/open-profile-actions model "default")
      (dialog/picker-reseat-selection (dialog/current model) action)
      (press model :enter)
      (check (= context ((dialog/current model) :context)) (string/format "%j" ((dialog/current model) :context)))
      (press model :escape)
      (def d (dialog/current model))
      (check (= " default" (d :context)) (string/format "%j: back on %j, not the actions" action (d :context)))
      (check (index-of "Export its home…" (labels model)) (string/format "%j" (labels model)))
      (check (= action (dialog/picker-highlighted-value d)) (string/format "%j: seated on %j" action (dialog/picker-highlighted-value d)))
      (press model :escape))
    (press model :escape))))

(deftest "/snapshots with an unknown action quotes the word as typed, case and all"
  (def model (frame-model 100 24))
  (run-line model "/snapshots ZZZ qq")
  (check (string/has-prefix? "No action named “ZZZ”: /snapshots takes switch NAME" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (run-line model "/snapshots LIST x")
  (check (string/has-prefix? "/snapshots list takes nothing after it" (status-said model)) (string "a verb in capitals still names it: " (status-said model))))

(deftest "letters typed into /privacy or /status call it a panel, not a list: neither has a row to pick"
  (def lane commands/lane-call)
  (def admin commands/admin-call)
  (def api commands/api-call)
  (set commands/lane-call (fn [model msg then & _] (then model {"response" {"version" "1" "pid" 1 "cells" ""}})))
  (set commands/admin-call (fn [model verb args then] (then model "" nil)))
  (set commands/api-call (fn [model method path body then] (then model @{})))
  (each open [commands/open-privacy-dialog commands/open-status-dialog]
    (def model (frame-model 120 36))
    (open model)
    (press model "x")
    (check (string/has-prefix? "This panel takes no typing: esc closes it" (status-said model)) (status-said model))
    (press model :escape))
  # A list with rows to pick keeps its word.
  (def model (frame-model 120 36))
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1) (dialog/picker-row :label "Two" :value 2)]
                             (fn [m v] nil))
  (press model "x")
  (check (string/has-prefix? "This list takes no typing" (status-said model)) (status-said model))
  (press model :escape)
  (set commands/lane-call lane)
  (set commands/admin-call admin)
  (set commands/api-call api))

(deftest "a help request is said in the plain status tone, a wrong word in the refusal's"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (= method "GET") @{"efforts" @["low" "high"]} @{}))))
  (def model (frame-model 100 24))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (each line ["/think -h" "/rename -h" "/models help" "/clear ?"]
    (history/replace-composer-text model "")
    (run-line model line)
    (check (string/has-prefix? "Usage: /" (status-said model)) (string line ": " (status-said model)))
    (check (not (get-in model [:composer-status :error-p])) (string line " is no refusal"))
    (check (string/has-prefix? (string/slice line 0 (string/find " " line)) (editor/value (model :editor)))
           (string line ": the command stays to type on")))
  (history/replace-composer-text model "")
  (run-line model "/think zzz")
  (check (get-in model [:composer-status :error-p]) "a wrong word is still a refusal")
  (history/replace-composer-text model "")
  (set commands/api-call was))

(deftest "/profile VERB NAME -h opens the verb's help, as VERB -h does"
  (def model (frame-model 100 30))
  (each line ["/profile create my-home -h" "/profile create my-home --help"]
    (run-line model line)
    (check (= "/profile help create" (get (dialog/current model) :title)) (string line ": " (status-said model)))
    (dialog/set-dialog model nil)))

(deftest "/profile install clones off the loop: it says so, takes typing, and Esc stops the clone"
  # A server that takes the connection and never answers, as a slow clone's.
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (def held @[])
  (var hang-up false)
  (ev/go (fn [] (try (forever (let [c (net/accept server)] (if hang-up (ev/close c) (array/push held c)))) ([_] nil))))
  (def url (string "http://127.0.0.1:" port "/x/y.git"))
  # The shell's loop, folding what lands in its mailbox.
  (def box (mailbox/new))
  (defn shell []
    (def model (frame-model 100 30))
    (put model :program @{:running true :mailbox box})
    model)
  (defn until [model done?]
    (for _ 0 400
      (while (pos? (mailbox/depth box)) (frame/update model (mailbox/take! box)))
      (when (done?) (break))
      (ev/sleep 0.01))
    (done?))
  (def model (shell))
  (run-line model (string "/profile install " url))
  (check (= (string "Cloning " url " · Esc stops it") (status-said model)) (status-said model))
  (check (until model |(pos? (length held))) "git is at the server")
  (def proc (get-in model [:under-way :proc]))
  (type-string model "typed")
  (check (= "typed" (editor/value (model :editor))) "the composer takes typing meanwhile")
  (history/replace-composer-text model "")
  (run-line model (string "/profile install " url))
  (check (string/has-prefix? "Still cloning http" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (type-string model "more")
  (press model :escape)
  (check (= "Stopped cloning" (string/slice (string/trim (string/join (or (first (composer/composer-status-lines model 90)) @[]) " ")) 0 15))
         "said under the draft too")
  (history/replace-composer-text model "")
  (check (= (string "Stopped cloning " url) (status-said model)) (status-said model))
  (check (nil? (model :under-way)))
  (check (until model |(not (util/pid-live? (proc :pid)))) "git has ended")
  (ev/sleep 0.1)
  (until model |true)
  (check (not (get-in model [:composer-status :error-p])) "its failure is no news after the stop")
  # Ctrl+C on an empty composer stops it too, and the next one does not quit.
  (run-line model (string "/profile install " url))
  (frame/update model (msg/key "c" :mod msg/mod-ctrl))
  (check (string/has-prefix? "Stopped cloning" (status-said model)) (status-said model))
  # The Repository field: closed while it clones; a refusal brings it back
  # with the URL still in it.
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :install) (press model :enter)
  (type-string model url)
  (press model :enter)
  (check (nil? (dialog/current model)) "the field is out of the way")
  (check (string/has-prefix? "Cloning http" (status-said model)) (status-said model))
  (set hang-up true)
  (each c held (try (ev/close c) ([_] nil)))
  (check (until model |(dialog/current model)) "the refusal brings the field back")
  (check (= url (get-in model [:dialog :input])) (string/format "%j" (get-in model [:dialog :input])))
  (check (= :danger (get-in model [:dialog :input-context-tone])))
  (check (string/find url (get-in model [:dialog :input-context])) (get-in model [:dialog :input-context]))
  (check (nil? (model :under-way)))
  (ev/close server)
  (press model :escape) (press model :escape))

(deftest "a slash command's words are split as a shell splits them"
  (each [text want] [["a  b\tc" @["a" "b" "c"]] ["" @[]]
                     ["x \"a b\" 'c d' “e f”" @["x" "a b" "c d" "e f"]]
                     ["it's z" @["it's" "z"]]
                     ["\"a b\"!" @["a b!"]]]
    (check (deep= want (get (verbs/typed-words text) 0)) (string/format "%s: %j" text (verbs/typed-words text))))
  (unless util/windows?
    (check (deep= @["my dir" "b"] (get (verbs/typed-words "my\\ dir b") 0)) (string/format "%j" (verbs/typed-words "my\\ dir b"))))
  (check (deep= [nil "/x: the quote before “b c” is never closed: close it after the word"] (verbs/typed-words "a \"b c" "x"))
         (string/format "%j" (verbs/typed-words "a \"b c" "x")))
  # Quotes round nothing hold no word to look for.
  (check (deep= [nil "/x: the quotes hold no word: type the word between them"] (verbs/typed-words "it's \"\" z" "x"))
         (string/format "%j" (verbs/typed-words "it's \"\" z" "x"))))

(deftest "/profile and /snapshots read a quoted or backslashed word as one word, and refuse a quote never closed"
  (def model (frame-model 100 30))
  (defn said [line]
    (history/replace-composer-text model "")
    (run-line model line)
    (def t (status-said model))
    (history/replace-composer-text model "")
    t)
  (check (string/has-prefix? "Created wordy at " (said "/profile create wordy --description \"for my day job\"")) (status-said model))
  (check (= "for my day job" (get (profiles/read-manifest (paths/profile-home "wordy")) "description")))
  (def archive (util/path-join home-dir "a b.tar.gz"))
  (check (string/has-prefix? "Exported wordy to " (said (string "/profile export wordy \"" archive "\""))) (status-said model))
  (check (util/file? archive) "the archive's name keeps its space")
  (check (string/has-prefix? "Imported wordytwo from " (said (string "/profile import '" archive "' --name wordytwo"))) (status-said model))
  (unless util/windows?
    (check (string/has-prefix? "Imported wordythree from "
                               (said (string "/profile import " (string/replace-all " " "\\ " archive) " --name wordythree")))
           (status-said model)))
  (check (= "/profile: the quote before “a” is never closed: close it after the word" (said "/profile import \"a")) (status-said model))
  (check (= "No snapshot named “a b”: /snapshots lists them" (said "/snapshots rename \"a b\" c")) (status-said model))
  (check (= "/snapshots: the quote before “a b” is never closed: close it after the word" (said "/snapshots delete \"a b")) (status-said model))
  # The Archive field takes the path as a shell pastes it, too.
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :import) (press model :enter)
  (type-string model (string "\"" home-dir "/no such.tgz\"")) (press model :enter)
  (check (= (string "No archive at " home-dir "/no such.tgz") (get-in model [:dialog :input-context])) (get-in model [:dialog :input-context]))
  (press model :escape) (press model :escape)
  (each n ["wordy" "wordytwo" "wordythree"] (util/rm-rf (paths/profile-home n))))

(deftest "/profile help takes a verb begun as that verb, as /profile itself does"
  (def model (frame-model 100 30))
  (each [line verb] [["/profile help del" "delete"] ["/profile help swi" "switch"] ["/profile -h exp" "export"]]
    (run-line model line)
    (check (= (string "/profile help " verb) (get (dialog/current model) :title)) (string line ": " (status-said model)))
    (dialog/set-dialog model nil))
  (run-line model "/profile help i")
  (check (string/find "did you mean “import” or “install”?" (status-said model)) (status-said model))
  (history/replace-composer-text model ""))

(deftest "/profile: Run it here, now in a home's menu asks first, and Esc and Cancel go back to the menu"
  (set home/relaunch-profile nil)
  (def model (frame-model))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) "default")
  (press model :right)
  (check (= "Run it here, now" (first (labels model))) (string/format "%j" (labels model)))
  (each back [:escape :enter]
    (press model :enter)
    (check (nil? home/relaunch-profile) "one Enter switches nothing")
    (check (deep= @["Cancel" "Run default here, now"] (labels model)) (string/format "%j" (labels model)))
    (press model back)
    (check (= :switch (dialog/picker-highlighted-value (dialog/current model))) (string/format "%j goes back to the menu, on its row" back)))
  (press model :enter) (press model :down) (press model :enter)
  (check (= "default" home/relaunch-profile) "the yes moves it")
  (set home/relaunch-profile nil))

(deftest "/profile delete names the folder it removes, and no new home takes the name of the one running here"
  (def model (frame-model 100 30))
  (profiles/create-profile "gone")
  (run-line model "/profile delete gone")
  (check (= "Removes its store, layer and secrets, all of ~/.nodecode/profiles/gone." (get (dialog/current model) :subtitle))
         (string/format "%j" (get (dialog/current model) :subtitle)))
  (press model :escape) (press model :escape)
  # A home run from outside the roster, whose folder is called `outside'.
  (def was (paths/home))
  (def out (util/path-join home-dir "elsewhere" "outside"))
  (util/mkdirp out)
  (defer (paths/set-home! was)
    (paths/set-home! out)
    (run-line model "/profile create outside")
    (check (= "The home running here is named outside too: pick another name" (status-said model)) (status-said model))
    (check (not (util/dir? (paths/profile-home "outside"))) "nothing is made")
    (history/replace-composer-text model "")
    (def archive (util/path-join home-dir "gone.tar.gz"))
    (profiles/export "gone" archive)
    (check (= "the home running here is named outside too; --name NAME picks another"
              (try (profiles/import-archive archive :name "outside") ([e] e)))))
  (util/rm-rf (paths/profile-home "gone")))

(deftest "/profile New on a small window says the rule a name breaks, not the name again"
  (def model (frame-model 30 10))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
  (type-string model "a very long name indeed that goes on and on past the end")
  (def shown (string/join (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)) " "))
  (check (string/find "Names take a-z, 0-9, _ and -" shown) shown)
  (check (not (string/find "“a very" shown)) shown)
  (press model :escape) (press model :escape))

(deftest "an unsent fork's name cleared: it is Fork of its parent again, and leaving it names nothing"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  # The gateway answers a cleared name with the one the fork goes by.
  (set answers @{["POST" "/api/gateway/sessions/s-home/title"]
                 (fn [body] @{"title" (if (= "" (body "title")) "Fork of say one" (body "title")) "pending" true})})
  (def model (frame-model 100 30))
  (put model :standby-fork {"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
  (put model :session-label "Fork of say one")
  (run-line model "/rename foo")
  (run-line model "/rename \"\"")
  (check (= "Name cleared: now “Fork of say one” · kept once you send a prompt" (status-said model)) (status-said model))
  (check (= "Fork of say one" (paint/session-display-title model nil)) (paint/session-display-title model nil))
  (commands/switch-to model "s-up")
  (check (= "Left the unsent fork: nothing was kept" (status-said model)) (status-said model))
  # Sent a prompt instead, the header takes that prompt's line, not the cleared name.
  (def model (frame-model 100 30))
  (put model :standby-fork {"id" "s-home" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
  (put model :session-label "Fork of say one")
  (run-line model "/rename foo")
  (run-line model "/rename \"\"")
  (type-string model "say two")
  (press model :enter)
  (check (= "say two" (paint/session-display-title model nil)) (paint/session-display-title model nil))
  (set commands/api-call was))

(deftest "/fork in a session rewound to its start is refused with the way back"
  (stub)
  (def model (frame-model 100 30))
  (put model :rewound-to-start true)
  (frame/note-rewound-start model)
  (check (not (paint/home-screen? model)) "the note is on the screen")
  (run-line model "/fork")
  (check (= "Nothing to fork: the session is rewound to its start · /redo goes forward, /tree lists every turn" (status-said model))
         (status-said model))
  (check (empty? calls) (string/format "no fork is made: %j" calls))
  # Too narrow for all of it, what to do stays whole.
  (def model (frame-model 40 16))
  (put model :rewound-to-start true)
  (frame/note-rewound-start model)
  (run-line model "/fork")
  (check (string/find "/redo goes forward, /tree lists every turn" (string/join (map string/trim (string/split "\n" (status-shown model))) " "))
         (status-shown model))
  # A stored fork opened at its start: no count of what it left is known.
  (def model (frame-model 100 30))
  (ig/ingest-system-notice (model :state) "A note" :retention :live-only)
  (run-line model "/fork")
  (check (= "Nothing to fork yet: the session has no turn" (status-said model)) (status-said model))
  (check (empty? calls) (string/format "no fork is made: %j" calls)))

(deftest "a clone under way keeps its `Esc stops it' line: back after a dialog closes and another answer goes, and under a draft"
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (def held @[])
  (ev/go (fn [] (try (forever (array/push held (net/accept server))) ([_] nil))))
  (def url (string "http://127.0.0.1:" port "/a/b"))
  (def line (string "Cloning " url " · Esc stops it"))
  (def box (mailbox/new))
  (def model (frame-model 100 36))
  (put model :program @{:running true :mailbox box})
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (run-line model (string "/profile install " url))
  (check (string/find line (screen)) (screen))
  (run-line model "/profile help")
  (check (dialog/current model) "a dialog opens over it")
  (press model :escape)
  (check (string/find line (screen)) (string "back once the dialog closes: " (screen)))
  (check (model :under-way) "that Esc closed the dialog alone")
  (type-string model "a draft")
  (check (string/find line (screen)) (string "under a draft too: " (screen)))
  (history/replace-composer-text model "")
  (composer/show-status model "Created yy")
  (check (string/find "Created yy" (screen)) "another answer is said over it")
  (put (model :composer-status) :born (- (os/clock :monotonic) 6))
  (frame/update model @{:type :tick})
  (check (string/find line (screen)) (string "and back once that answer goes: " (screen)))
  (press model :escape)
  (check (string/find (string "Stopped cloning " url) (screen)) (screen))
  (composer/show-status model nil)
  (check (not (string/find "Cloning http" (screen))) "nothing is left of it once stopped")
  # Its answer, taken off the loop, is folded before the next test's.
  (for _ 0 50
    (while (pos? (mailbox/depth box)) (frame/update model (mailbox/take! box)))
    (ev/sleep 0.01))
  (each c held (try (ev/close c) ([_] nil)))
  (ev/close server))

(deftest "with a turn running too, Esc stops the turn and the clone's line says it is next"
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (def held @[])
  (ev/go (fn [] (try (forever (array/push held (net/accept server))) ([_] nil))))
  (def url (string "http://127.0.0.1:" port "/x/y.git"))
  (def box (mailbox/new))
  (each stop [(fn [model] (press model :escape)) (fn [model] (frame/update model (msg/key "c" :mod msg/mod-ctrl)))]
    (def model (frame-model 100 30))
    (put model :program @{:running true :mailbox box})
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (run-line model (string "/profile install " url))
    (check (string/find (string "Cloning " url " · Esc stops it") (screen)) (screen))
    (put model :turn-in-flight "t-run")
    (check (string/find (string "Cloning " url " · Esc stops it after the turn") (screen)) (screen))
    (stop model)
    (check (model :under-way) "the clone goes on")
    (check (model :stopping) "the turn is what stops")
    (put model :turn-in-flight nil) (put model :stopping nil)
    # Ctrl+C's own hint gives the row back.
    (composer/show-status model nil)
    (check (string/find "Esc stops it" (screen)) (screen))
    (check (not (string/find "after the turn" (screen))) "the turn gone, Esc is the clone's")
    (press model :escape)
    (check (nil? (model :under-way)) "and stops it")
    (for _ 0 50
      (while (pos? (mailbox/depth box)) (frame/update model (mailbox/take! box)))
      (ev/sleep 0.01)))
  (each c held (try (ev/close c) ([_] nil)))
  (ev/close server))

(deftest "/import's preview never opens over a line being typed: it waits, and /import opens it"
  (def was home/admin-call)
  (def asked @[])
  (set home/admin-call (fn [model op args then] (array/push asked [args then])))
  (defn screen [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def plan "import: ~/big (dry run)\nsummary: 2 to import · 0 skipped · 0 conflicts · 0 errors")
  (def model (frame-model 100 36))
  (run-line model "/import ~/big")
  (type-string model "what is this repo")
  (check (string/find "Reading ~/big…" (screen model)) (string "said under the draft: " (screen model)))
  (((first asked) 1) model plan false)
  (check (nil? (dialog/current model)) "no panel over the draft")
  (check (= "what is this repo" (editor/value (model :editor))) "the draft stands")
  (type-string model "?")
  (check (string/find "Preview of ~/big is ready: /import opens it" (screen model)) (screen model))
  (check (not (string/find "Reading ~/big" (screen model))) "the reading is over")
  (history/replace-composer-text model "")
  (run-line model "/import")
  (check (deep= @["Import" "Not now"] (labels model)) (string/format "%j" (labels model)))
  (check (= 1 (length asked)) "the plan read is the one shown")
  (press model :up) (press model :enter)
  (check (deep= [true "~/big"] [(get-in asked [1 0 1]) (get-in asked [1 0 0 "source"])]) "its Import lands it")
  (run-line model "/import")
  (check (= :folder (last (map |($ :value) ((dialog/current model) :rows)))) "the next /import asks where to read from")
  (press model :escape)
  # Esc takes the note away.
  (run-line model "/import ~/other")
  (type-string model "x")
  ((last (last asked)) model plan false)
  (press model :escape)
  (check (not (string/find "is ready" (screen model))) (screen model))
  (set home/admin-call was))

(deftest "/btw in a session rewound to its start is refused with the way back, the question kept"
  (stub)
  # In an ordinary session, and in a fork, whose line is on the screen.
  (each fork [false true]
    (each [w h] [[100 30] [40 16]]
      (def model (frame-model w h))
      (when fork (ig/ingest-fork-point (model :state) :title "say one" :parent "s-up" :turns 3))
      (put model :rewound-to-start true)
      (frame/note-rewound-start model)
      (run-line model "/btw hello")
      (check (nil? (dialog/current model)) "no pane opens")
      (check (empty? calls) (string/format "the organism is not asked: %j" calls))
      (check (= "/btw hello" (editor/value (model :editor))) "the question stays in the composer")
      (def said (string/join (map string/trim (string/split "\n" (status-shown model))) " "))
      (check (string/has-prefix? "Nothing to ask about: " said) said)
      (check (string/find "/redo goes forward, /tree lists every turn" said) (string w " columns: " said))
      (when (= w 100)
        (check (= "Nothing to ask about: the session is rewound to its start · /redo goes forward, /tree lists every turn" (status-said model))
               (status-said model)))
      (history/replace-composer-text model "")))
  # A stored fork opened at its start, where no way back is known.
  (def model (frame-model 100 30))
  (ig/ingest-fork-point (model :state) :title "say one" :parent "s-up" :turns 3)
  (run-line model "/btw hello")
  (check (nil? (dialog/current model)) "nor there")
  (check (= "Nothing to ask about yet: /btw answers over this session's turns, and it has none" (status-said model)) (status-said model)))

(deftest "a fork rewound to its start says so under its line, live and opened again, and names no earlier turn"
  (stub)
  (def lane-was commands/lane-call)
  (def api-was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model @{})))
  (def from {"session_id" "s-up" "title" "say one" "turn_id" "t2" "turns" 2})
  (defn ev [sid type payload turn]
    {"session_id" sid "event" {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}}})
  (defn turn-evs [sid id text]
    [(ev sid "turn.input_committed" {"content" text "role" "user"} id) (ev sid "turn.started" {"input" text} id) (ev sid "turn.completed" {} id)])
  (def born [(ev "s-up" "session.created" {} nil)])
  (defn replay [model own & frames]
    (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "session_id" "s-home" "replay_chunk_index" 0 "replay_chunk_final" true
                                          "rewound_to_start" (when (and (empty? frames) (= 1 (length own))) @{"name" "Fork of say one"})
                                          "forked_from" from "accumulated_frames" [;born ;frames ;own]}}))
  (def own-born [(ev "s-home" "session.created" {} nil)])
  (defn screen [model] (map string/trim (map mouse/plain-frame-row (frame/compose-frame model))))
  (defn count-of [model s] (count |(string/find s $) (screen model)))
  (def fork-line "◆ Forked from “say one” after turn 2 · /tree marks the fork point")
  # The move's answer and its replay come in either order.
  (each replay-first [false true]
    (def model (frame-model 120 36))
    (replay model own-born ;(turn-evs "s-up" "t1" "one") ;(turn-evs "s-up" "t2" "two"))
    (defn head-replay [] (put model :resync-pending true) (replay model own-born))
    (set commands/lane-call (fn [model cmd then &]
                              (when replay-first (head-replay))
                              (then model @{"status" "accepted"
                                            "response" @{"turn_id" "" "undone_turns" 2 "redo_available" true "conflicts" 0}})))
    (run-line model "/undo")
    (unless replay-first (head-replay))
    (def shown (string/format "replay first %q: %q" replay-first (screen model)))
    (check (= 1 (count-of model fork-line)) shown)
    (check (= 1 (count-of model "Rewound to the start · /redo goes forward, /tree lists every turn")) shown)
    (check (= 1 (count-of model "Rewound to the start")) (string "said once: " shown))
    (check (< (find-index |(string/find fork-line $) (screen model)) (find-index |(string/find "Rewound to the start" $) (screen model)))
           (string "under the fork line: " shown)))
  # Opened again, the replay alone says the head is at the start.
  (def model (frame-model 120 36))
  (replay model own-born)
  (def shown (string/format "opened again: %q" (screen model)))
  (check (= 1 (count-of model fork-line)) shown)
  (check (= 1 (count-of model "Rewound to the start · /redo goes forward, /tree lists every turn")) shown)
  # Moved to an earlier turn, not the start: the line names that, and no note.
  (def model (frame-model 120 36))
  (replay model own-born ;(turn-evs "s-up" "t1" "one"))
  (def shown (string/format "at turn 1: %q" (screen model)))
  (check (= 1 (count-of model "after turn 2 · continued from an earlier turn")) shown)
  (check (= 0 (count-of model "Rewound to the start")) shown)
  # Its own first prompt from the start on: no note, and no earlier turn named.
  (def model (frame-model 120 36))
  (replay model [;own-born ;(turn-evs "s-home" "t3" "three")])
  (def shown (string/format "gone on from the start: %q" (screen model)))
  (check (= 1 (count-of model fork-line)) shown)
  (check (= 0 (count-of model "Rewound to the start")) shown)
  (set commands/api-call api-was)
  (set commands/lane-call lane-was))

(deftest "a stored fork opened with no prompt of its own on its path is named by its parent till its next prompt, and follows the parent's rename"
  (stub)
  (def was commands/api-call)
  (set commands/api-call home/api-call)
  (set answers @{["GET" "/api/gateway/sessions/s-FORK0001"] (fn [&] @{"title" "Fork of say one"})
                 ["POST" "/api/gateway/sessions/s-up/title"] (fn [body] @{"title" (body "title")})})
  (def model (frame-model 100 30))
  (defn turn [sid id text]
    (map (fn [[type payload]] @{"session_id" sid
                                "event" {"type" type "payload" payload
                                         "metadata" {"turn_id" id "occurred_at" "2026-01-01T10:00:00.000Z"}}})
         [["turn.started" {"model" "m1" "provider" "mock"}]
          ["turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"}]
          ["turn.completed" {"rounds" 1}]]))
  (defn replay [& turns]
    (fold model {"type" "session_stream_resumed" "session_id" "s-FORK0001" "replay_chunk_index" 0 "replay_chunk_final" true
                 "forked_from" {"session_id" "s-up" "title" "say one" "turn_id" "t1" "turns" 1}
                 "accumulated_frames" (mapcat identity turns)}))
  (defn named [] (paint/session-display-title model nil))
  (defn rename-parent [to]
    (commands/rename-session model "s-up" "")
    (type-string model to)
    (press model :enter))
  (run-line model "/sessions s-FORK0001")
  (replay (turn "s-up" "t1" "say one"))
  (check (= "Fork of say one" (named)) (named))
  # The parent renamed from inside it: the header follows, as the list does.
  (rename-parent "Parent renamed")
  (check (= "Fork of Parent renamed" (named)) (named))
  (check (string/find "Fork of Parent renamed" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")) "the header redrawn")
  # Its next prompt names it, and the parent's name no longer does.
  (type-string model "say two")
  (press model :enter)
  (check (= "say two" (named)) (named))
  (rename-parent "Parent again")
  (check (= "say two" (named)) (named))
  # A fork whose own first prompt begins `Fork of' keeps that name.
  (put answers ["GET" "/api/gateway/sessions/s-FORK0001"] (fn [&] @{"title" "Fork of a repo: how"}))
  (commands/switch-to model "s-home")
  # A command waits for the session on its way: its replay lands first.
  (fold model {"type" "session_stream_resumed" "session_id" "s-home" "replay_chunk_index" 0 "replay_chunk_final" true
               "accumulated_frames" @[]})
  (run-line model "/sessions s-FORK0001")
  (replay (turn "s-up" "t1" "say one") (turn "s-FORK0001" "t2" "Fork of a repo: how"))
  (rename-parent "Parent third")
  (type-string model "and then")
  (press model :enter)
  (check (= "Fork of a repo: how" (named)) (named))
  (set commands/api-call was))

(deftest "`This list takes no typing' goes with the list it speaks of"
  (each last-key ["c" :enter]
    (def model (frame-model 120 36))
    (dialog/open-picker-dialog model "Changes" [(dialog/picker-row :label "One" :value 1)] (fn [m v] nil))
    (each k ["a" "b" last-key] (press model k))
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "This list takes no typing: esc closes it" (screen)) (screen))
    (press model :escape)
    (check (nil? (dialog/current model)) "Esc closed the list")
    (check (not (string/find "takes no typing" (screen))) (screen))))

(deftest "/profile's New step at 30 columns leads with the name rule, and PgDn shows the rest"
  (with-home (fn []
    (each h [10 12]
      (def model (frame-model 30 h))
      (run-line model "/profile")
      (dialog/picker-reseat-selection (dialog/current model) :new) (press model :enter)
      (defn rows [] (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
      (def first-rows (string/join (rows) "\n"))
      (check (string/find "a-z, 0-9, _ and -" first-rows) (string "the name rule shows:\n" first-rows))
      (var seen first-rows)
      (for _ 0 5 (press model :page-down) (set seen (string seen "\n" (string/join (rows) "\n"))))
      (check (string/find "copied" seen) (string "PgDn reads what it carries to its end:\n" seen))
      (type-string model "ab")
      (check (= "ab" ((dialog/current model) :input)) "the field still types")
      (press model :escape) (press model :escape)))))

(deftest "a line under a field breaks a path wider than its row between its folders"
  (def model (frame-model 30 24))
  (def d (dialog/picker-dialog :title "T" :input-label "Name" :input "" :input-context "enter makes ~/.nodecode/profiles/<name>/"))
  (dialog/set-dialog model d)
  (def shown (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
  (check (index-of "~/.nodecode/profiles/" shown) (string/join shown "\n"))
  (check (index-of "<name>/" shown) (string/join shown "\n"))
  (dialog/set-dialog model nil))

(deftest "/context history on a short, narrow window says its line whole, where PgUp and PgDn page the turns"
  (stub)
  (def data (merge context-data
                   {"units" (seq [i :range [1 9]] @{"turn_id" (string "t-" i) "number" i "tokens" 447 "prompt" "Say the word blue"})}))
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "history" "context" data "part" "history"})})
  (each [w h running] [[30 9 false] [30 10 false] [40 9 false] [60 8 false] [30 11 true]]
    (def model (frame-model w h))
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (run-line model "/context history")
    (put model :turn-in-flight running)
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "oldest turns go first" screen) (string/format "%dx%d: the short line:\n%s" w h screen))
    (check (not (peg/find '(* "… " :d+ " more") screen)) (string/format "%dx%d: nothing cut:\n%s" w h screen))
    (def was ((dialog/current model) :selection))
    (press model :page-down)
    (check (> ((dialog/current model) :selection) was) "PgDn pages the turns")
    (press model :escape) (press model :escape))
  # A window with the rows for it says it all.
  (def model (frame-model 30 14))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/context history")
  (def text (string/join (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)) " "))
  (check (string/find "eviction line" (string/replace-all "  " " " text)) text)
  (press model :escape) (press model :escape))

(deftest "a quote typed with nothing after it is refused saying so, no empty quotes named"
  (def model (frame-model 100 30))
  (each [line said] [["/rename \"" "/rename: nothing follows the quote: type the name after it and close it"]
                     ["/think \"" "/think: nothing follows the quote: type the word after it and close it"]
                     ["/export '" "/export: nothing follows the quote: type the path after it and close it"]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " stays on the line"))
    (history/replace-composer-text model ""))
  (check (deep= [nil "nothing follows the quote: type the word after it and close it"] (verbs/typed-words "pair \"  "))
         "a blank after it is nothing too"))

(deftest "/snapshots names the snapshots a slip nearly spells or begins, and the name a rename cannot take"
  (def model (frame-model 120 30))
  (def was commands/snapshot-names)
  (def was-admin commands/admin-call)
  (def asked @[])
  (set commands/snapshot-names (fn [] @["2026-12-22-0553" "2026-12-22-0550" "2026-12-22-0548" "2026-12-22-0101" "before-tests"]))
  (set commands/admin-call (fn [model op args then] (array/push asked op)))
  (def rule " is not a snapshot name: names take letters, digits, . _ and -, start with a letter or a digit, 64 at most")
  (each [line said] [["/snapshots delete 2026-12-22-0554" "No snapshot named “2026-12-22-0554”: did you mean “2026-12-22-0553” or “2026-12-22-0550”? /snapshots lists them"]
                     ["/snapshots switch before" "No snapshot named “before”: did you mean “before-tests”? /snapshots lists them"]
                     ["/snapshots delete 2026-12-22"
                      "No snapshot named “2026-12-22”: did you mean “2026-12-22-0553”, “2026-12-22-0550” or “2026-12-22-0548”? /snapshots lists them"]
                     ["/snapshots rename before-tests \"a b\"" (string "“a b”" rule)]
                     ["/snapshots rename before-tests a/b" (string "“a/b”" rule)]
                     ["/snapshots rename before-tests -a" (string "“-a”" rule)]]
    (run-line model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line " stays on the line"))
    (history/replace-composer-text model ""))
  (check (empty? asked) "nothing sent")
  (set commands/admin-call was-admin)
  (set commands/snapshot-names was))

(deftest "/profile: → on a home found by a search opens its actions, and Esc comes back with the search typed"
  (with-home (fn []
    (def model (frame-model 80 24))
    (run-line model "/profile")
    (type-string model "def")
    (check (string/find "→ more" (((dialog/current model) :hint-for) (dialog/current model))) "the key row offers it")
    # Inside the query the arrow still moves its caret.
    (press model :left) (press model :right)
    (check (= "def" (get (dialog/current model) :search)) "→ short of the query's end edits it")
    (press model :right)
    (check (= " default" ((dialog/current model) :context)) (string/format "its actions: %j" (labels model)))
    (check (index-of "Export its home…" (labels model)) (string/format "%j" (labels model)))
    (defn back? [step]
      (def d (dialog/current model))
      (check (= "def" (d :search)) (string/format "%s keeps the search, not %j" step (d :search)))
      (check (= "default" (dialog/picker-highlighted-value d)) (string step " is back on the home's row")))
    # A field opened from the actions comes back through them.
    (dialog/picker-reseat-selection (dialog/current model) :export)
    (press model :enter)
    (check ((dialog/current model) :input-label) "the export's field")
    (press model :escape)
    (check (= :export (dialog/picker-highlighted-value (dialog/current model))) "back on Export")
    (press model :escape)
    (back? "Esc")
    (press model :right) (press model :left)
    (back? "←")
    # So does the switch it asks first.
    (press model :enter)
    (check (= "Switch profile" ((dialog/current model) :title)) "Enter asks")
    (press model :escape)
    (back? "Esc from the switch")
    # A row that is no home has nothing more: the roster stays on it.
    (press model :escape)
    (dialog/picker-reseat-selection (dialog/current model) :new)
    (press model :right)
    (check (= :new (dialog/picker-highlighted-value (dialog/current model))) "→ on New profile changes nothing")
    (press model :escape))))

(deftest "/profile: a new profile's field on a narrow panel shows the last letters typed, its label cut for them"
  (with-home (fn []
    (each [w h] [[28 12] [30 10]]
      (def model (frame-model w h))
      (run-line model "/profile")
      (dialog/picker-reseat-selection (dialog/current model) :new-blank)
      (press model :enter)
      (check (find |(string/find "(empty)" $) (map mouse/plain-frame-row (frame/compose-frame model)))
             (string w "x" h ": the empty field says so whole"))
      (var typed "")
      (each c "abcdefghi"
        (press model (string/from-bytes c))
        (set typed (string typed (string/from-bytes c)))
        (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
        (def tail (string/slice typed (- (max 0 (- (length typed) 5)) 0)))
        (def [x y] (dialog/dialog-cursor model))
        (def row (rows y))
        (check (string/find (string tail " ") (string row " ")) (string/format "%dx%d: %j typed shows %j" w h typed row))
        # The caret stands right after the last letter.
        (check (= x (text/display-width (string/slice row 0 (+ (string/find tail row) (length tail)))))
               (string/format "%dx%d: the caret at %d in %j" w h x row)))
      (dialog/set-dialog model nil)))))

(deftest "/export, /evict and /compact in a session rewound to its start say how its turns come back, as /fork does"
  (stub)
  (def back ": the session is rewound to its start · /redo goes forward, /tree lists every turn")
  (each [line verb] [["/export" "export"] ["/evict" "evict"] ["/compact" "compact"] ["/evict half" "evict"] ["/export notes.md" "export"]]
    (def model (frame-model 100 30))
    (put model :rewound-to-start true)
    (frame/note-rewound-start model)
    (run-line model line)
    (check (nil? (dialog/current model)) (string line " opens no menu"))
    (check (= (string "Nothing to " verb back) (status-said model)) (string line ": " (status-said model)))
    (when (string/find " " line)
      (check (= line (string/trim (editor/value (model :editor)))) "a typed word keeps its line")))
  (check (empty? calls) (string/format "the gateway is not asked: %j" calls)))

(deftest "a session rewound to its start and opened again is that session, not a new one: its line, its name, /tree, /export"
  (stub)
  (defn ev [type payload turn] {"event" {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}}})
  (def note "Rewound to the start · /redo goes forward, /tree lists every turn")
  (defn opened [start]
    (def model (frame-model 100 30))
    (frame/fold-frame model @{"payload" @{"type" "session_stream_resumed" "session_id" "s-home" "replay_chunk_index" 0 "replay_chunk_final" true
                                          "accumulated_frames" [(ev "session.created" {} nil)] "rewound_to_start" start}})
    model)
  (defn screen [model] (map mouse/plain-frame-row (frame/compose-frame model)))
  (def model (opened @{"name" "say one"}))
  (check (not (paint/home-screen? model)) "no landing")
  (check (find |(string/find note $) (screen model)) (string/format "%q" (screen model)))
  (def above (array/slice (screen model) 0 (find-index |(string/find note $) (screen model))))
  (check (find |(string/find "say one" $) above) (string/format "the header names it: %q" above))
  (run-line model "/tree")
  (check (dialog/current model) (string "/tree opens: " (status-said model)))
  # A new session's replay names no rewind: the landing shows.
  (check (paint/home-screen? (opened nil)) "a new session lands on the landing screen"))

(deftest "a turn started from a session's start takes the rewound line away: /redo has nothing to go forward to"
  (stub)
  (defn ev [type payload turn] {"type" type "payload" payload "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (def model (frame-model 100 30))
  (defn stream [event] (frame/fold-frame model @{"payload" @{"type" "session_stream_event" "frame" @{"event" event}}}))
  (put model :rewound-to-start true)
  (frame/note-rewound-start model)
  (defn noted? []
    (frame/render-state model)
    (truthy? (find |(string/find "Rewound to the start" $) (map mouse/plain-frame-row (frame/compose-frame model)))))
  (check (noted?) "the line stands at the start")
  # Not yet started, the prompt may still be refused: the line stays true.
  (ig/ingest-submitted-prompt (model :state) "say green" :prompt-id "c-1")
  (check (noted?) "and until the turn starts")
  (stream (ev "turn.started" {"input" "say green"} "t9"))
  (check (not (noted?)) "the turn started: the line is gone")
  (check (nil? (model :rewound-to-start)) "and nothing says the session is at its start")
  (stream (ev "turn.completed" {} "t9"))
  (frame/note-rewound-start model)
  (check (not (noted?)) "nor comes back"))

(deftest "/profile's actions name the home on a narrow panel, cut with its mark rather than left out"
  (profiles/create-profile "client-research")
  (def model (frame-model 30 10))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) "client-research")
  (press model :right)
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (peg/find '(* "Profiles" (some " ") "client-" (some (if-not (set " \n") 1))) (screen)) (screen))
  (frame/update model (msg/window-size 34 12))
  (check (peg/find '(* "Profiles" (some " ") "client-research") (screen)) (screen))
  (dialog/set-dialog model nil)
  (util/rm-rf (paths/profile-home "client-research")))

(deftest "/profile delete at 30x10 says the store, layer and secrets go before it can be confirmed, and PgDn shows the rest"
  (profiles/create-profile "client-research-archive")
  (def model (frame-model 30 10))
  (run-line model "/profile delete client-research-archive")
  (defn screen [] (string/join (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)) " "))
  (check (string/find "Removes its store, layer and secrets" (screen)) (screen))
  (def first-screen (screen))
  (var seen (screen))
  (repeat 6 (press model :page-down) (set seen (string seen " " (screen))))
  (check (string/find "research-archive." seen) (string "the folder's end is read: " seen))
  (check (not (string/find "taller window" seen)) first-screen)
  (press model :escape) (press model :escape)
  (util/rm-rf (paths/profile-home "client-research-archive")))

(deftest "/context names the model whole on a narrow window: the provider goes first, then the word Model"
  (defn named [room]
    (def model (frame-model 80 24))
    (put model :target @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "high"})
    (string/join (map |($ :text) (first (home/context-summary-rows model context-data room)))))
  (check (string/has-prefix? "Model anthropic/claude-sonnet-5-5 · thinking high" (named 60)) (named 60))
  (check (string/has-prefix? "Model claude-sonnet-5-5 ·" (named 30)) (named 30))
  (check (string/has-prefix? "claude-sonnet-5-5 ·" (named 22)) (named 22))
  (stub)
  (set answers @{["POST" "/api/gateway/slash"] (fn [body] @{"text" "context" "context" context-data})})
  (each w [30 32 36 40 44 50 56]
    (def model (frame-model w 16))
    (put model :target @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "high"})
    (run-line model "/context")
    (def panel (take-while |(not (string/find "standing prompt" $)) (map mouse/plain-frame-row (frame/compose-frame model))))
    (check (find |(string/find "claude-sonnet-5-5" $) panel) (string w " columns:\n" (string/join panel "\n")))
    (press model :escape)))

(deftest "/context's tools of one size stand by name, the same however the answer lists them"
  (def tools [["channel_post_file" 139] ["eval" 2000] ["channel_board_promote" 139] ["channel_react" 139]])
  (each order [tools (reverse tools) [(tools 2) (tools 3) (tools 0) (tools 1)]]
    (def model (frame-model))
    (def items (seq [[name n] :in order] @{"text" name "tokens" n}))
    (home/open-context-part model (merge context-data {"parts" @[@{"key" "tools" "label" "tools" "tone" "context-tools" "tokens" 2417 "items" items}]}) "tools")
    (check (deep= @["eval" "channel_board_promote" "channel_post_file" "channel_react"] (labels model)) (string/format "%j" (labels model)))
    (dialog/set-dialog model nil)))

(deftest "/context's header says a window is unknown once, on the tokens' line"
  (def model (frame-model 80 30))
  (defn rows [data]
    (map |(string/join (map (fn [s] (s :text)) $))
         (home/context-summary-rows model (merge @{"total" 1200 "trigger_ratio" 0.8 "summary_tone" "muted"} data))))
  # As the server says it (context-view/context-summary), without the model and with it.
  (check (deep= @["1.2k tokens · window unknown" "nothing evicts until a window is known"]
                (rows {"window_line" "window unknown · nothing evicts until a window is known"}))
         (string/format "%q" (rows {"window_line" "window unknown · nothing evicts until a window is known"})))
  (def named (rows {"summary" "mock/m1 · window unknown · nothing evicts until a window is known"}))
  (check (= 1 (length (string/find-all "window unknown" (string/join named "\n")))) (string/format "%q" named))
  (def known (rows {"window" 200000 "window_line" "learned window · evicts at 80% (160k), down to 50%"}))
  (check (string/has-suffix? "learned window" (last known)) (string/format "a known one keeps its grade: %q" known)))

(deftest "/profile: homes with nothing said of them have their folders start at one column, the details' own"
  (each n ["client-research" "qa-two" "ops"] (profiles/create-profile n :clone :blank))
  (defer (each n ["client-research" "qa-two" "ops"] (profiles/delete-profile n))
    (each [w h] [[120 36] [100 30] [80 24] [64 24]]
      (def model (m/make-model :session-id "s-prof-col"))
      (frame/update model (msg/window-size w h))
      (home/open-profiles model)
      (def shown (map mouse/plain-frame-row (frame/compose-frame model)))
      (defn column-of [name what]
        (when-let [r (find |(string/has-prefix? (string name " ") (string/triml $)) shown) i (string/find what r)]
          (text/display-width (string/slice r 0 i))))
      (def at (map |(column-of $ "~/") ["client-research" "qa-two" "ops"]))
      (check (and (at 0) (= ;at)) (string/format "%d columns: %j\n%s" w at (string/join shown "\n")))
      (when (>= w 100) (check (= (at 0) (column-of "+ New fork" "your own cells")) (string/format "%d columns: the gestures' details stand there too\n%s" w (string/join shown "\n"))))
      (dialog/set-dialog model nil))))

(deftest "/context history with no turns says No turns yet, as Enter on its row does"
  (stub)
  (def empty-data (merge context-data {"units" @[] "total" 10000
                                       "parts" @[;(array/slice (context-data "parts") 0 2)
                                                 @{"key" "history" "label" "history" "tone" "thought" "tokens" 0 "items" @[]}]}))
  (set answers @{["POST" "/api/gateway/slash"]
                 (fn [_] @{"text" "history" "context" empty-data "part" "history"})})
  (def model (frame-model))
  (run-line model "/context history")
  (check (= "Context / history" (get (dialog/current model) :title)) "the page opens")
  (def shown (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "No turns yet" shown) shown)
  (check (not (string/find "Nothing here" shown)) shown)
  (dialog/set-dialog model nil))

(deftest "/profile: the note after New empty profile names the folder from ~, as its row does, so its way forward reads whole"
  (def model (frame-model 100 30))
  (run-line model "/profile")
  (dialog/picker-reseat-selection (dialog/current model) :new-blank)
  (press model :enter)
  (type-string model "noted")
  (press model :enter)
  (def said (status-said model))
  (check (= said (string "Created noted at " (util/home-abbreviated (string/trimr (paths/profile-home "noted") "/"))
                         " — enter takes this shell there")) said)
  (check (string/has-prefix? "Created noted at ~/" said) said)
  (def shown (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "enter takes this shell there" shown) shown)
  (profiles/delete-profile "noted")
  (dialog/set-dialog model nil)
  # The typed create says the folder the same way.
  (run-line model "/profile create noted")
  (check (string/has-prefix? "Created noted at ~/" (status-said model)) (status-said model))
  (profiles/delete-profile "noted")
  (history/replace-composer-text model ""))

(import /nodecode/tui/tree)

(import /nodecode/tui/sheet)

(deftest "a blank typed first into the search of any list leaves the list whole and drawn, and the words typed after it still search"
  (stub)
  (def was [commands/api-call tree/http-get])
  (def sessions (seq [i :range [0 3]] @{"id" (string "s-" i) "title" (string "Say done " i) "parent_id" :null "depth" 0 "message_count" 2
                                        "updated_at" "2026-08-03T12:00:00.000Z" "working_directory" (os/cwd)}))
  (def turns [@{"kind" "user_message" "turn_id" "t1" "log_position" 1 "on_head_chain" true "is_head" true "turn_number" 1
                "prompt" "say done" "parent_turn_id" :null "depth" 0 "lanes" @[true] "fork" false
                "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:05.000Z" "ending" "completed"}])
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions" path) (map table/clone sessions) @{}))))
  (set tree/http-get (fn [model path then] (then model [200 @{"checkpoints" (array ;turns)}])))
  (set answers @{["POST" "/api/gateway/doctor"] @{"facts" @[@{"label" "home" "detail" "fine: done" "tone" "ok"}]}})
  (defer (do (set commands/api-call (was 0)) (set tree/http-get (was 1)))
    (each [name open]
      [["answer" (fn [model] (composer/show-status model (string/join [;(map string (range 20)) "done"] "\n")))]
       ;(map (fn [line] [line (fn [model] (run-line model line))])
             ["/help" "/history" "/sessions" "/tree" "/themes" "/snapshots" "/doctor" "/profile" "/settings" "/cells"])]
      (def model (frame-model 100 30))
      (ig/ingest-system-notice (model :state) "earlier turns" :retention :live-only)
      (history/note-submitted-prompt model "all done")
      (open model)
      (def d (dialog/current model))
      (check d (string name " opens a list: " (status-said model)))
      (when d
        (defn shown [] (if (dialog/sheet? d) (sheet/list-sheet-visible d) (dialog/picker-visible-rows d)))
        (def before (map |($ :label) (shown)))
        (check (not (empty? before)) (string name " has rows"))
        (def [ok e] (try [true (do (press model " ") (frame/compose-frame model))] ([e] [false e])))
        (check ok (string name ": a blank raises nothing: " (if ok "" e)))
        (when ok
          (check (deep= before (map |($ :label) (shown))) (string/format "%s: every row still stands: %j" name (map |($ :label) (shown))))
          (type-string model "done")
          (frame/compose-frame model)
          (when (index-of name ["answer" "/history" "/sessions" "/tree" "/doctor"])
            (check (some |(string/find "done" (string/ascii-lower (string ($ :label) ($ :detail)))) (shown))
                   (string/format "%s: the words after it search: %j" name (map |($ :label) (shown))))
            (check (not (find |(= "7" ($ :label)) (shown))) "and leave out what they miss")))))))

(deftest "/snapshots switch NAME and fresh while a turn runs: the whole answer is read, to the switch it replaces"
  (def was-names commands/snapshot-names)
  (def was-admin commands/admin-call)
  (def said "switching to snapshot before-the-long-refactor once no turn is running, instead of snapshot after-the-morning-tests")
  (set commands/snapshot-names (fn [&] ["before-the-long-refactor"]))
  (set commands/admin-call (fn [model op args then] (then model said false)))
  (defer (do (set commands/snapshot-names was-names) (set commands/admin-call was-admin))
    (each line ["/snapshots switch before-the-long-refactor" "/snapshots fresh"]
      (def model (frame-model 60 24))
      (run-line model line)
      (def shown (string/join (filter |(not (empty? $)) (string/split " " (string/join (map mouse/plain-frame-row (frame/compose-frame model)) " "))) " "))
      (check (string/find "instead of snapshot after-the-morning-tests" shown) (string line ": " shown)))))

(deftest "/snapshots switch, restore, delete and rename take a snapshot's name in any case"
  (def was-names commands/snapshot-names)
  (def was-admin commands/admin-call)
  (var asked nil)
  (var names ["Before-Tests" "after"])
  (set commands/snapshot-names (fn [&] names))
  (set commands/admin-call (fn [model op args then] (set asked [op ;args]) (then model "done" false)))
  (defer (do (set commands/snapshot-names was-names) (set commands/admin-call was-admin))
    (def model (frame-model 100 30))
    (each [line ask] [["/snapshots switch before-tests" ["image-switch" "Before-Tests"]]
                      ["/snapshots restore BEFORE-TESTS" ["image-restore" "Before-Tests"]]
                      ["/snapshots rename before-tests kept" ["image-rename" "Before-Tests" "kept"]]]
      (set asked nil)
      (run-line model line)
      (check (deep= ask asked) (string line ": " (string/format "%q" asked) " " (status-said model)))
      (history/replace-composer-text model ""))
    (run-line model "/snapshots delete before-tests")
    (check (= "Delete Before-Tests?" (get (dialog/current model) :title)) "the question names it as it is")
    (dialog/set-dialog model nil)
    (set asked nil)
    (run-line model "/snapshots switch befo")
    (check (nil? asked) "one only begun is asked about, never taken")
    (history/replace-composer-text model "")
    # Two that differ by case alone: the one written, and neither for a third way.
    (set names ["one" "ONE"])
    (run-line model "/snapshots switch ONE")
    (check (deep= ["image-switch" "ONE"] asked) (string/format "%q" asked))
    (set asked nil)
    (run-line model "/snapshots switch One")
    (check (nil? asked) (string/format "%q" asked))))

(deftest "/btw with only quotes round nothing asks for the question, and makes no call"
  (def was home/api-call)
  (def called @[])
  (set home/api-call (fn [model & args] (array/push called args) [model nil]))
  (defer (set home/api-call was)
    (def model (frame-model))
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (each line ["/btw \"\"" "/btw “ ”" "/btw ''"]
      (put model :composer-status nil)
      (run-line model line)
      (check (= "/btw takes a QUESTION: /btw what did we decide?" (status-said model)) (string line ": " (status-said model)))
      (check (nil? (dialog/current model)) (string line ": no pane opens"))
      (check (empty? called) (string line ": nothing is asked of the model"))
      (dialog/set-dialog model nil)
      (history/replace-composer-text model ""))))

(import /nodecode/checkpoint)

(deftest "/context keeps the prompt's and the tools' figures when the head goes back to the start, and takes the model's ratio in a new session"
  (def st (store/open (util/path-join home-dir "ctx-start.jsonl")))
  (def system (string/repeat "s" 8000))
  (def tools [{"name" "eval" "description" (string/repeat "d" 4000)}])
  (defn answer [sid] ((context/context-answer st sid "" :system system :tools tools
                                              :target {"provider" "mock" "model" "ctx-start"}) "context"))
  (defn size [data key] ((find |(= key ($ "key")) (data "parts")) "tokens"))
  (defn near? [a b] (< (math/abs (- a b)) (* 0.03 b)))
  (def sid "s-ctx-start")
  (store/append st sid "session.created" @{"cwd" home-dir})
  (def before (answer sid))
  (check (near? (before "total") 3000) (string "nothing measured: four characters a token, " (before "total")))
  (store/append st sid "turn.started" @{"input" "one" "parent-turn-id" nil} :turn-id "t-1" :schema-version 2)
  (store/append st sid "turn.input_committed" @{"role" "user" "content" [@{"type" "text" "text" "one"}]} :turn-id "t-1")
  # A long reply is no part of the request its round measured, and is part
  # of the next one.
  (store/append st sid "turn.assistant_message_completed" @{"blocks" [@{"type" "text" "text" (string/repeat "y" 20000)}]} :turn-id "t-1")
  (store/append st sid "turn.usage" @{"input-tokens" 6000 "output-tokens" 4500 "voided" false} :turn-id "t-1")
  (store/append st sid "turn.completed" @{} :turn-id "t-1")
  (def one (answer sid))
  (check (= 10500 (one "total")) (string "the round's own count, and the reply it wrote: " (one "total")))
  (check (not (one "estimated")) "both counted by the provider")
  (check (near? (size one "prompt") 4000) (string "the prompt at twice its estimate: " (size one "prompt")))
  (checkpoint/move-head st sid nil)
  (def start (answer sid))
  (check (start "estimated") "no round on the head's line")
  (check (= (size one "prompt") (size start "prompt")) (string/format "the prompt as before: %q, %q" (size one "prompt") (size start "prompt")))
  (check (= (size one "tools") (size start "tools")) (string/format "the tools as before: %q, %q" (size one "tools") (size start "tools")))
  # Another session of the model, no round in it yet.
  (def fresh "s-ctx-fresh")
  (store/append st fresh "session.created" @{"cwd" home-dir})
  (context/observe-estimate "mock" "ctx-start" 100 150)
  (check (near? ((answer fresh) "total") 4500) (string "scaled as the model's rounds measured: " ((answer fresh) "total")))
  (context/forget-estimate "mock" "ctx-start")
  (store/close st))

(deftest "/btw: a long follow-up reaches the model whole, and one past what a question holds says it was cut"
  (stub)
  (set home/api-call (fn [model method path body then & o] (array/push calls [method path body]) (then model @{"text" "ok"})))
  (each [piece n held] [["a word " 143 1000] ["日本語 " 250 999] ["a word " 1000 4000]]
    (def model (frame-model 100 30))
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (run-line model "/btw what did we change?")
    (def question (string/trim (string/repeat piece n)))
    (frame/update model (msg/paste question))
    (def d (dialog/current model))
    (check (= (= held 4000) (truthy? (string/find "Pasted text cut: this field holds at most 4,000 characters" (screen)))) (screen))
    (put model :composer-status nil)
    (check (and (string/find "esc  clear" (screen)) (not (string/find "clear search" (screen)))) (string "it is no search: " (screen)))
    (def asked (d :search))
    (check (= held (util/char-count asked)) (string (util/char-count asked)))
    (check (string/has-prefix? asked question))
    (press model :enter)
    (check (= (string/trim asked) (get-in (last calls) [2 "question"])) "sent as it stood in the field")))

(deftest "/profile: every step on a home deleted meanwhile goes back to the roster, which says it is gone"
  (with-home (fn []
    (def model (frame-model 80 24))
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (defn on-roster [what]
      (def d (dialog/current model))
      (check (and d (find |(= :new ($ :value)) (d :rows)) (nil? (d :input-label))) (string what " is back on the roster"))
      (check (= "" (get d :search)) (string what ": the search that named it is cleared"))
      (check (string/find "No profile named “gone-d” any more" (screen)) (string what " says so:\n" (screen)))
      (composer/show-status model nil))
    (defn roster-on [name]
      (dialog/set-dialog model nil)
      (profiles/create-profile name)
      (run-line model "/profile")
      (type-string model name)
      (check (= name (dialog/picker-highlighted-value (dialog/current model))) "the search finds it"))
    (defn gone [] (util/rm-rf ((profiles/resolve-profile "gone-d") :home)))
    (each action [:export :export-whole :from :switch]
      (roster-on "gone-d")
      (press model :right)
      (dialog/picker-reseat-selection (dialog/current model) action)
      (press model :enter)
      (gone)
      (press model :escape)
      (on-roster (string "Esc in " action)))
    # Right on a row that is gone, and Cancel in the switch's question.
    (roster-on "gone-d")
    (gone)
    (press model :right)
    (on-roster "Right")
    (roster-on "gone-d")
    (press model :right)
    (dialog/picker-reseat-selection (dialog/current model) :switch)
    (press model :enter)
    (gone)
    (dialog/picker-reseat-selection (dialog/current model) :cancel)
    (press model :enter)
    (on-roster "Cancel"))))

(deftest "/context opens at once and fills when it is answered: closed or left meanwhile, it stays so"
  (stub)
  (def was home/api-call)
  (def late @[])
  (set home/api-call (fn [model method path body then] (array/push late [(body "line") then])))
  (defn answer [model]
    (def asked (array/slice late))
    (array/clear late)
    (each [line then] asked
      (then model (if (= line "/context time") @{"over_time" true "text" "round 1  5.2k"}
                    @{"text" "context" "context" context-data
                      "part" (when (= line "/context history") "history")}))))
  (defn shown [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defer (set home/api-call was)
    (def model (frame-model 80 24))
    (run-line model "/context")
    (def d (dialog/current model))
    (check (= "Context" (get d :title)) "open before the answer")
    (check (string/find "Reading…" (shown model)) (shown model))
    (press model :enter)
    (check (= d (dialog/current model)) "Enter on nothing yet opens nothing")
    (answer model)
    (check (= d (dialog/current model)))
    (check (= "prompt" (dialog/picker-highlighted-value d)) "filled, at its top")
    (check (not (string/find "Reading…" (shown model))) (shown model))
    # Over time opens at once too, over the list.
    (press model :end) (press model :enter)
    (check (= "Context / over time" (get (dialog/current model) :title)))
    (check (string/find "Reading…" (shown model)) (shown model))
    (answer model)
    (check (string/find "round 1" (shown model)) (shown model))
    (press model :escape)
    (check (= d (dialog/current model)))
    (press model :escape)
    # Closed early: stays closed.
    (run-line model "/context")
    (press model :escape)
    (answer model)
    (check (nil? (dialog/current model)) "closed early, it stays closed")
    # A field opened since keeps its place and its text.
    (run-line model "/context")
    (press model :escape)
    (def field (dialog/open-picker-dialog model "New profile" [] nil :input-label "Name" :input "mywork"))
    (answer model)
    (check (= field (dialog/current model)) "nothing opens over the field")
    (dialog/set-dialog model nil)
    # No answer: said in it.
    (run-line model "/context")
    ((get-in late [0 1]) model @{:error "the gateway did not answer"})
    (array/clear late)
    (check (string/find "the gateway did not answer" (shown model)) (shown model))
    (press model :escape)
    # A part's name needs the answer: said while it is read, never over a draft.
    (run-line model "/context history")
    (check (= "Reading the context…" (status-said model)) (status-said model))
    (answer model)
    (check (= "Context / history" (get (dialog/current model) :title)))
    (dialog/set-dialog model nil)
    (run-line model "/context history")
    (type-string model "fix it")
    (answer model)
    (check (nil? (dialog/current model)) "nothing opens over the draft")
    (check (= "fix it" (editor/value (model :editor))) (editor/value (model :editor)))
    (check (= "The context is read: /context history opens it" (status-said model)) (status-said model))))

(deftest "/export never writes on a named pipe, which would hold the whole screen until it is read"
  (unless (not-on-windows "/export onto a named pipe" "there is no mkfifo")
    (def dir (util/path-join home-dir (string "export-pipe-" (os/getpid))))
    (util/mkdirp dir)
    (def pipe (util/path-join dir "pipe.md"))
    (os/execute ["mkfifo" pipe] :p)
    (each typed ["pipe.md!" "pipe.md"]
      (check (deep= [nil "pipe.md is not a regular file: name another"] (commands/export-target typed "s.md" dir))
             (string/format "%s: %j" typed (commands/export-target typed "s.md" dir))))
    # A name the export chose steps past it, as past any file there.
    (check (deep= [(util/path-join dir "pipe-2.md") nil] (commands/export-target "" "pipe.md" dir))
           (string/format "%j" (commands/export-target "" "pipe.md" dir)))
    (def plain (util/path-join dir "plain.md"))
    (spit plain "x")
    (check (deep= [plain nil] (commands/export-target "plain.md!" "s.md" dir)) "a file is replaced with !")
    (check (get (commands/export-target "plain.md" "s.md" dir) 1) "and kept without")
    (os/rm pipe) (os/rm plain) (os/rmdir dir)))

(deftest "/btw past what a question holds is refused before the pane opens, the line and its paste marker kept"
  (stub)
  (set home/api-call (fn [model method path body then & _] (array/push calls [method path body]) (then model @{"text" "ok"})))
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def text (string/trim (string/repeat "a line of a log 日\n" 300)))
  (type-string model "/btw ")
  (frame/update model (msg/paste text))
  (def typed (string/trim (editor/value (model :editor))))
  (check (string/has-prefix? "/btw [Paste #" typed) typed)
  (press model :enter)
  (check (nil? (dialog/current model)) "no pane opens")
  (check (empty? calls) "nothing is asked")
  (check (= (string "/btw takes at most 4,000 characters: this is " (util/grouped (util/char-count text))) (status-said model))
         (status-said model))
  (check (= typed (string/trim (editor/value (model :editor)))) (editor/value (model :editor)))
  # One character fewer than too many is asked.
  (run-line (do (history/replace-composer-text model "") model) (string "/btw " (string/repeat "x" 4000)))
  (check (= 4000 (length (get-in (last calls) [2 "question"] ""))) "a question of 4,000 characters is asked"))

(deftest "/rename with a name copied with its colour codes names the session by its words alone"
  (def was commands/api-call)
  (def named @[])
  (set commands/api-call (fn [model method path body then & _] (array/push named (body "title")) (then model body)))
  (def model (frame-model 100 30))
  (each [pasted name] [["\e[31mred \e[0mname" "red name"] ["a\tb\0c\ad\e]0;title\ae" "a bcde"]
                       ["\e日本 \xC2\x9bé" "日本 é"]
                       # Cut by what it reads, not by its codes.
                       [(string (string/repeat "\e[1m" 30) "short") "short"]]
    (type-string model "/rename ")
    (frame/update model (msg/paste pasted))
    (press model :enter)
    (check (= name (last named)) (string/format "%q is named %q" pasted (last named)))
    (check (= (string "Named: " name) (status-said model)) (status-said model)))
  (set commands/api-call was))

(deftest "/btw: Enter on a follow-up while the answer is still coming says what it waits for, the text kept"
  (stub)
  (def held @[])
  (set home/api-call (fn [model method path body then & _] (array/push calls [method path body]) (array/push held then)))
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (run-line model "/btw first?")
  (type-string model "and then?")
  (press model :enter)
  (check (= 1 (length held)) "not sent yet")
  (check (string/find "The answer is still coming: Enter sends this once it is here" (screen)) (screen))
  (check (= "and then?" ((dialog/current model) :search)) "the text stays")
  ((last held) model @{"text" "First."})
  (check (not (string/find "still coming" (screen))) "the word goes as the answer lands")
  (check (string/find "follow up" (screen)) "and the key is offered")
  (press model :enter)
  (check (= 2 (length held)) "Enter now sends it")
  (check (= "and then?" (get-in (last calls) [2 "question"]))))

(deftest "/btw says how long it has thought, and which retry it waits for and why"
  (stub)
  (var answer nil)
  (set home/api-call (fn [model method path body then &] (array/push calls [method path body]) (set answer |(then model $))))
  (def model (frame-model 60 24))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (defn screen [] (frame/update model (msg/tick)) (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defn retry [ask said] (frame/fold-frame model {"payload" {"type" "side_retry" "session_id" (m/session-id model) "ask" ask "retry" said}}))
  (run-line model "/btw is the sky blue")
  (check (string/find "thinking… · 0s" (screen)) (screen))
  (def ask (get-in (last calls) [2 "ask"]))
  (def said {"attempt" 2 "limit" 4 "delay_seconds" 2 "status" 503 "provider" "mock" "reason" "the model is overloaded"})
  (retry "ask-of-another" said)
  (check (string/find "thinking…" (screen)) "another question's retry is not this one's")
  (retry ask said)
  (check (string/find "retry 2 of 4 in 2s · mock 503 · 0s" (screen)) (screen))
  (check (string/find "the model is overloaded" (screen)) (screen))
  (check (not (string/find "thinking…" (screen))) (screen))
  (retry ask nil)
  (check (string/find "thinking… · " (screen)) "another model asked, it thinks again")
  (answer @{"text" "Yes, it is."})
  (check (and (string/find "Yes, it is." (screen)) (not (string/find "thinking…" (screen)))) (screen)))

(deftest "/export to a name longer than a file system takes says the name is too long, and blames permissions for theirs alone"
  (def body "# the session\n")
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (def buf @"")
                              (while (and (not (string/find "\r\n\r\n" buf)) (net/read conn 4096 buf)))
                              (net/write conn (string "HTTP/1.1 200 OK\r\nContent-Length: " (length body) "\r\nConnection: close\r\n\r\n" body))))))
  (def model (frame-model))
  (put (model :client) :port (in (net/localname server) 1))
  (put model :session-cwd home-dir)
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (def long (string/repeat "n" 300))
  (each [path said] [[(string "./" long) "Could not export: the file name is too long (303 bytes, at most 255): give a shorter one"]
                     [(string "./" long "/x.md") "Could not export: the folder name is too long (300 bytes, at most 255): give a shorter one"]]
    (history/replace-composer-text model "")
    (run-line model (string "/export " path))
    (check (= said (status-said model)) (status-said model)))
  (net/close server)
  (def path (util/path-join home-dir "x.md"))
  (check (string/find "cannot be written (no permission, or a read-only place): /export PATH"
                      (commands/export-write-refusal path (string "failed to open file " path ": Permission denied"))))
  (check (string/find "x.md cannot be written: /export PATH"
                      (commands/export-write-refusal path (string "failed to open file " path ": No space left on device")))))

(deftest "/profile export and import in a deleted folder say it is gone; made again, a relative path is read from it"
  (when (not-on-windows "a shell whose folder is deleted" "it lets nobody delete a folder a program stands in") (break))
  (def name "gone-exp")
  (profiles/create-profile name)
  (def was (os/cwd))
  (def folder (util/path-join home-dir "gone-folder"))
  (util/mkdirp folder)
  (defer (do (os/cd was) (m/shell-folder) (util/rm-rf folder) (profiles/delete-profile name))
    (os/cd folder)
    (m/shell-folder)
    (os/rmdir folder)
    (def model (frame-model 100 30))
    (def gone "gone-folder is gone: give a full path, or start nodecode in another one")
    (each line [(string "/profile export " name " ./p") "/profile import nofile"]
      (history/replace-composer-text model "")
      (run-line model line)
      (check (and (string/has-prefix? "The folder " (status-said model)) (string/has-suffix? gone (status-said model)))
             (string line ": " (status-said model)))
      (check (= line (string/trim (editor/value (model :editor)))) "the line is kept"))
    (util/mkdirp folder)
    (history/replace-composer-text model "")
    (run-line model (string "/profile export " name " ./p"))
    (check (= (string "Exported " name " to p.tar.gz") (status-said model)) (status-said model))
    (check (util/file? (util/path-join folder "p.tar.gz")) "written there")
    (history/replace-composer-text model "")
    (run-line model "/profile import nofile")
    (check (string/find "gone-folder/nofile" (status-said model)) (status-said model))))

(deftest "a refusal names three of the words a command does not take, and counts the rest, its usage in sight"
  (defn said [tail usage] (verbs/extra-words-text "pair" tail usage :command "channels"))
  (check (= "/channels: pair does not take “a” “b” “c” “d”: /channels pair takes one code" (said ["a" "b" "c" "d"] "/channels pair takes one code"))
         (said ["a" "b" "c" "d"] "/channels pair takes one code"))
  (def many (said (array/new-filled 600 "word") "/channels pair takes one code"))
  (check (= "/channels: pair does not take “word” “word” “word” and 597 more: /channels pair takes one code" many) many)
  (check (= "/usage takes nothing after it (not “for” “my” “family” and 2 more)"
            (verbs/extra-words-text "usage" ["for" "my" "family" "and" "me"] "/usage takes nothing after it"))
         "the other form too"))

(deftest "/execs lists the execs that ended here after another session was opened, and after an undo"
  (def model (frame-model))
  (fold model (frame-of 31 "exited" "tick\n" 0 {"exit_code" 130}))
  (frame/switch-session model "s-elsewhere")
  (prompt-stash/end-move model)
  (check (= "No exec of this session has run in this window yet" (do (run-line model "/execs") (status-said model))) (status-said model))
  (frame/switch-session model "s-home")
  (defn listed [] (map |($ :id) (or ((model :state) :ended-band-rows) [])))
  (check (deep= @[31] (listed)) (string/format "back: %j" (listed)))
  # The replay an undo asks for starts the fold over.
  (put model :resync-pending true)
  (frame/update model @{:type :gateway-frame :frame @{"payload" @{"type" "session_stream_resumed" "session_id" "s-home" "accumulated_frames" @[]
                                                                  "replay_chunk_index" 0 "replay_chunk_final" true "pending_prompts" @[]}}})
  (check (deep= @[31] (listed)) (string/format "after an undo: %j" (listed)))
  (run-line model "/execs")
  (check (= "Exec 31" (get (dialog/current model) :title)) (string/format "%j" (get (dialog/current model) :title))))

(deftest "a path that holds a line break is refused, not made a file of"
  (each line ["notes\nsummary.md" "'notes\nsummary.md'" "notes\r\nsummary.md!"]
    (check (= [nil "/export: the path holds a line break: put it on one line"] (commands/export-target line "s.md" home-dir))
           (string/format "%q" (commands/export-target line "s.md" home-dir))))
  (check (= "notes.md" (first (verbs/typed-path "notes.md\n"))) "one at its end is no part of it"))

(deftest "/btw: a follow-up that got no answer is in the field again, Enter asks it once more, and it is in the history"
  (stub)
  (def held @[])
  (set home/api-call (fn [model method path body then & o] (array/push calls [method path body]) (array/push held then)))
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defn field [] ((dialog/current model) :search))
  (run-line model "/btw what is 3+3")
  ((last held) model @{"text" "6"})
  (type-string model "and plus one")
  (press model :enter)
  (check (= "" (field)))
  ((last held) model @{:error "not connected: try again once reconnected"})
  (check (= "and plus one" (field)) (field))
  (check (string/find "› what is 3+3" (screen)) (string "the thread stays whole under it: " (screen)))
  (check (string/find "not connected: try again once reconnected" (screen)) (screen))
  (frame/update model @{:type :gateway-reattached})
  (check (string/find "the gateway was away, and is back: try again" (screen)) (screen))
  (check (= "and plus one" (field)) (field))
  (press model :enter)
  (def body (get (last calls) 2))
  (check (= "and plus one" (body "question")) (string/format "%q" body))
  (check (deep= @[{"question" "what is 3+3" "answer" "6"}] (body "history")) (string/format "%q" (body "history")))
  # What is typed while it is asked is left alone.
  (type-string model "next")
  ((last held) model @{:error "no model"})
  (check (= "next" (field)) (field))
  (check (= "/btw and plus one" (first (model :prompt-history))) (string/format "%q" (model :prompt-history)))
  (check (= 1 (count |(= "/btw and plus one" $) (model :prompt-history)))))

(import /nodecode/tui/gateway :as gw)

(deftest "/export and /web with the gateway away say so, and that it is back, never the system's words"
  # A port nobody listens on, and gateways that die before or part way into their answer.
  (def server (net/listen "127.0.0.1" "0"))
  (def dead (in (net/localname server) 1))
  (net/close server)
  (defn dying [said]
    (net/server "127.0.0.1" "0" (fn [conn] (defer (net/close conn) (net/read conn 4096) (net/write conn said)))))
  (def mute (dying ""))
  (def torn (dying "HTTP/1.1 200 OK\r\nContent-Length: 500\r\n\r\n# half of"))
  (def out (util/path-join home-dir "away.md"))
  (each port [dead (in (net/localname mute) 1) (in (net/localname torn) 1)]
    (def model (frame-model))
    (put (model :client) :port port)
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (run-line model (string "/export " out))
    (check (= (string "Could not export: " gw/away) (status-said model)) (status-said model))
    (check (= (string "/export " out) (editor/value (model :editor))) "the line goes back")
    (check (not (os/stat out)) "nothing half written")
    (check (= "Could not export: the gateway was away, and is back: try again" (gw/back-now (status-said model))) "once back")
    (check (deep= [gw/away true] (home/web-text port)) (string/format "%j" (home/web-text port))))
  (net/close mute) (net/close torn))

(deftest "/export never makes the session's own folder again once it is gone"
  (def root (util/path-join home-dir "gone-root"))
  (def work (util/path-join root "up" "work"))
  (util/mkdirp work)
  (def body "# the session\n")
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (net/read conn 4096)
                              (net/write conn (string "HTTP/1.1 200 OK\r\nContent-Disposition: attachment; filename=\"s-home.md\"\r\n"
                                                      "Content-Length: " (length body) "\r\n\r\n" body))))))
  (defn export [args]
    (def model (frame-model 160 30))
    (put (model :client) :port (in (net/localname server) 1))
    (put model :session-cwd work)
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (run-line model (string "/export " args))
    (status-said model))
  (os/rmdir work)
  (def refusal (string "Could not export: this session's folder is gone (" (util/home-abbreviated work)
                       "): export to a folder that is there, e.g. /export ~/notes.md"))
  (each args ["x.md" "notes/x.md" (string work "/x.md") (string work "/")]
    (check (= refusal (export args)) (string args ": " (export args)))
    (check (not (os/stat work)) (string args " made the folder")))
  (check (string/has-prefix? "Exported to " (export "../x.md")) "a file beside it, in a folder that is there")
  (check (string/has-prefix? "Exported to " (export (string root "/new/x.md"))) "a new folder elsewhere is still made")
  (check (= body (util/slurp-or (util/path-join root "new" "x.md"))))
  (util/rm-rf (util/path-join root "up"))
  (check (= refusal (export "../y.md")) "nor the folder above it, gone too")
  (check (not (os/stat (util/path-join root "up"))) "which stays gone")
  (net/close server))

(deftest "/export says where the file went under a draft typed before it was written"
  (def typed (ev/chan 1))
  (def body "# the session\n")
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (def buf @"")
                              (while (and (not (string/find "\r\n\r\n" buf)) (net/read conn 4096 buf)))
                              (ev/take typed)
                              (net/write conn (string "HTTP/1.1 200 OK\r\nContent-Length: " (length body) "\r\nConnection: close\r\n\r\n" body))))))
  (def box (mailbox/new))
  (def model (frame-model 100 30))
  (put (model :client) :port (in (net/localname server) 1))
  (put model :program @{:running true :mailbox box})
  (put model :session-cwd home-dir)
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (run-line model "/export late/one.md")
  (type-string model "typed on")
  (ev/give typed true)
  (def file (util/path-join home-dir "late/one.md"))
  (for _ 0 200
    (while (pos? (mailbox/depth box)) (frame/update model (mailbox/take! box)))
    (unless (string/find "Exported" (status-said model)) (ev/sleep 0.01)))
  (check (= body (util/slurp-or file)) "the file is written")
  (type-string model " still")
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "typed on still" screen) screen)
  (check (string/find "Exported to ./late/one.md" screen) screen)
  (net/close server))

(deftest "/evict and /backup say what they came to under a draft typed meanwhile"
  (def was home/api-call)
  (var job nil)
  (def held @[])
  (set home/api-call (fn [model method path body then & _]
                       (cond (= method "POST") (array/push held (fn [] (then model @{"evicted_turn_count" 2})))
                             (string/has-suffix? "/backups" path) (then model @{"job" job}))))
  (defer (set home/api-call was)
    (each [begin state said]
      [[(fn [model] (array/push held |(home/evicted model @{"evicted_turn_count" 2}))) nil "Evicted 2 turns from the context"]
       [home/run-backup @{"state" "failed" "error" "the disk is full"} "Could not back up this home: the disk is full"]]
      (set job state)
      (array/clear held)
      (def model (frame-model 100 30))
      (begin model)
      (type-string model "typed on")
      (each answer (array/slice held) (answer))
      (type-string model " still")
      (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
      (check (string/find "typed on still" screen) screen)
      (check (string/find said screen) (string said ":\n" screen)))))

(deftest "/exit and ctrl+q while a backup is being made ask first, and quit at once when it is done"
  (def model (frame-model 90 24))
  (def ed (model :editor))
  (defn quits? [cmd] (and (function? cmd) (msg/is? (cmd) :quit)))
  (def was home/api-call)
  (var answer nil)
  (defer (set home/api-call was)
    (set home/api-call
         (fn [model method path body then]
           # The job's start is answered, and how it went once it is over.
           (if (= method "POST") (then model @{}) (set answer then))))
    (run-line model "/backup")
    (editor/insert ed "/exit")
    (check (not (quits? ((frame/update model (msg/key :enter)) 1))) "the first /exit does not quit")
    (def said (get-in model [:composer-status :text]))
    (check (= "A backup is being made: /exit again to quit, and it is finished all the same" said) said)
    (check (quits? ((frame/update model (msg/key :enter)) 1)) "Enter on it again quits")
    (put model :exit-armed-at nil)
    (editor/reset ed)
    (check (not (quits? ((frame/update model (msg/key "q" :mod msg/mod-ctrl)) 1))) "nor does ctrl+q")
    (check (string/find "A backup is being made: press ctrl+q again" (get-in model [:composer-status :text]))
           (get-in model [:composer-status :text]))
    (put model :exit-armed-at nil)
    (answer model @{"folder" "/h/backups" "job" @{"state" "done" "verb" "backup" "text" "nodecode-x.tar.gz · 2 MB"}
                    "backups" @[@{"name" "nodecode-x.tar.gz" "left_out" @["link" "nodecode.log" "snapshots"]}]})
    (check (= (string "Backed up (2 MB); it leaves out link, nodecode.log and snapshots, and holds this home's keys, "
                      "so keep it where you keep passwords:\n/h/backups/nodecode-x.tar.gz") (status-said model)) (status-said model))
    (editor/insert ed "/exit")
    (check (quits? ((frame/update model (msg/key :enter)) 1)) "done, /exit quits at once")))

(deftest "/export $HOME/x.md writes in the home folder, as ~/x.md does, and makes no folder named $HOME"
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (def buf @"")
                              (while (and (not (string/find "\r\n\r\n" buf)) (net/read conn 4096 buf)))
                              (net/write conn "HTTP/1.1 200 OK\r\nContent-Length: 4\r\nConnection: close\r\n\r\nhere")))))
  (def root (util/path-join home-dir "dollar"))
  (util/mkdirp root)
  (defn export [typed]
    (def box (mailbox/new))
    (def model (frame-model 100 30))
    (put (model :client) :port (in (net/localname server) 1))
    (put model :program @{:running true :mailbox box})
    (put model :session-cwd root)
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    (run-line model (string "/export " typed))
    (for _ 0 200
      (while (pos? (mailbox/depth box)) (frame/update model (mailbox/take! box)))
      (unless (string/find "xport" (status-said model)) (ev/sleep 0.01))
      (when (= "Writing the export…" (status-said model)) (ev/sleep 0.01)))
    (status-said model))
  (def was (os/getenv "HOME"))
  (os/setenv "HOME" home-dir)
  (defer (do (os/setenv "HOME" was) (net/close server))
    (each [typed file] [["$HOME/dollar-1.md" "dollar-1.md"] ["${HOME}/dollar-2.md" "dollar-2.md"] ["\"$HOME/dollar 3.md\"" "dollar 3.md"]]
      (def said (export typed))
      (check (= (string "Exported to ~/" file) said) said)
      (check (= "here" (string (util/slurp-or (util/path-join home-dir file)))) (string file " is in the home folder")))
    (check (empty? (os/dir root)) (string/format "nothing made in the folder worked in: %q" (os/dir root))))
  (each [typed path] [["$HOME" "~"] ["$HOMELY/x" "$HOMELY/x"] ["'$HOME/x'" "$HOME/x"] ["a/$HOME/x" "a/$HOME/x"]]
    (check (= path (first (verbs/typed-path typed))) (string/format "%s: %q" typed (verbs/typed-path typed)))))

(deftest "/undo and /export answered at once are both said, whichever comes first; /undo's word stays under a line typed meanwhile"
  (def server (net/server "127.0.0.1" "0"
                          (fn [conn]
                            (defer (net/close conn)
                              (def buf @"")
                              (while (and (not (string/find "\r\n\r\n" buf)) (net/read conn 4096 buf)))
                              (net/write conn "HTTP/1.1 200 OK\r\nContent-Length: 4\r\nConnection: close\r\n\r\nhere")))))
  (def root (util/path-join home-dir "both"))
  (util/mkdirp root)
  (defn shell []
    (def box (mailbox/new))
    (def model (frame-model 100 30))
    (put (model :client) :port (in (net/localname server) 1))
    (put model :program @{:running true :mailbox box})
    (put model :session-cwd root)
    (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
    [model box])
  (def lane-was commands/lane-call)
  (var landed nil)
  (set commands/lane-call (fn [model cmd then & _] (set landed |(then model {"status" "accepted" "response" {"turn_id" "t0" "undone_prompt" "hi" "redo_available" true}})) nil))
  (defer (do (set commands/lane-call lane-was) (net/close server))
    (defn exported [model box file]
      (for _ 0 300
        (while (pos? (mailbox/depth box)) (frame/update model (mailbox/take! box)))
        (unless (string/find "Exported" (status-said model)) (ev/sleep 0.01)))
      (check (string/find (string "Exported to ./" file) (status-said model)) (status-said model)))
    (defn painted [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (each first-back [:undo :export]
      (def [model box] (shell))
      (def file (string first-back ".md"))
      (run-line model "/undo")
      (run-line model (string "/export " file))
      (if (= first-back :undo) (do (landed) (exported model box file)) (do (exported model box file) (landed)))
      (def screen (painted model))
      (each words ["your prompt is back in the composer" "Exported to" (string "./" file)]
        (check (string/find words screen) (string first-back " first: " screen)))
      (check (= "hi" (editor/value (model :editor)))))
    # Read by then (a key pressed since), the first gives way.
    (def [model box] (shell))
    (run-line model "/undo")
    (landed)
    (press model :right)
    (editor/reset (model :editor))
    (run-line model "/export later.md")
    (exported model box "later.md")
    (check (not (string/find "Rewound" (status-said model))) (status-said model))
    (def [model box] (shell))
    (run-line model "/undo")
    (type-string model "/exp")
    (landed)
    (type-string model "ort")
    (check (string/find "Rewound" (painted model)) (painted model))))

(finish)
