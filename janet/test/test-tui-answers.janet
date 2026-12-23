# test-tui-answers.janet -- a cell command's answer in the full-screen TUI:
# the catalog's trigger, reads and session, the effects an answer carries
# (the draft set, inserted or appended pictured, a dismissal, the
# clipboard, a session opened in a terminal tab), and the dialog it carries
# opened as a picker -- headings never chosen, a row's value into the draft
# at the caret in the trigger's place, a row's run lines run at the gateway
# with Enter and Space, Esc and a gesture's answer reading the dialog under
# it again, an ask in the field -- over a stubbed control surface.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream test/tui/ui-test.lisp
# (command-draft-effect-comes-in-pictured-with-its-blanks), bare-test.lisp
# (a-cells-heading-row-is-painted-never-chosen) and open-effect-test.lisp,
# and cell-control.lisp's own words where no upstream test carries them.

(use /test/harness)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/editor)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/slash)
(import /nodecode/tui/commands)
(import /nodecode/tui/composer)
(import /nodecode/tui/cell-control :as cc)
(import /nodecode/tui/open-effect :as oe)
(import /nodecode/util)
(import /nodecode/paths)
(import /nodecode/tui/gateway :as gw)
(import /nodecode/mailbox)
(import /nodecode/tui/mouse)
(import /nodecode/json)
(import /nodecode/tui/models)
(import /nodecode/tui/settings-sheet)
(import /nodecode/tui/cells-sheet)
(import /nodecode/tui/cell-panels)
(import /nodecode/tui/tree)
(import /nodecode/tui/account-login)
(import /nodecode/ui/text)
(import /nodecode/tui/transcript/ingest :as ig)

(def home (scratch-home "tui-answers"))
(os/setenv "HOME" home)
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)
# No terminal this shell could open a tab in: the effects are the three.
(each v ["TMUX" "ZELLIJ" "STY" "WEZTERM_PANE" "KITTY_LISTEN_ON" "WT_SESSION" "TERM_PROGRAM"] (os/setenv v nil))

(defn frame-model [&opt w h]
  (def model (m/make-model :session-id "s-ans"))
  (frame/update model (msg/window-size (or w 100) (or h 30)))
  model)
(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn type-string [model text] (each c text (press model (string/from-bytes c))))
(defn composer-value [model] (editor/value (model :editor)))
(defn status-said [model] (get-in model [:composer-status :text] ""))
(defn labels [d] (map |($ :label) (dialog/picker-visible-rows d)))

(defn stub-gateway
  "Answer POST /api/gateway/slash from ANSWERS (line -> answer table, or a
  function of the body); every body asked is kept in the array returned."
  [answers]
  (def asked @[])
  (set cc/api-call (fn [model method path body then & _]
                     (array/push asked body)
                     (def a (answers (body "line")))
                     (then model (cond (function? a) (a body) a a @{:error (string "no answer for " (body "line"))}))))
  asked)

(defn dialog-answer [title rows &opt more]
  @{"text" title "dialog" (merge @{"title" title "rows" rows} (or more {}))})

# ------------------------------------------------------------ the catalog

(deftest "answers: the catalog keeps a command's trigger, its reads and its session"
  (slash/set-gateway-commands [@{"name" "index" "description" "Name a definition" "trigger" "$" "reads" @["draft" "future"]}
                               @{"name" "cron" "description" "Jobs" "session" false}
                               @{"name" "help" "description" "a builtin's name"}])
  (def index (slash/find-gateway-command "index"))
  (check (= "$" (index :trigger)) "the trigger")
  (check (deep= [:draft] (index :reads)) "the reads this shell knows; a newer gateway's others drop")
  (check (index :session) "a session command by default")
  (check (= false ((slash/find-gateway-command "cron") :session)) "session false kept")
  (check (empty? ((slash/find-gateway-command "cron") :reads)))
  (check (nil? (slash/find-gateway-command "help")) "a builtin's name is dropped")
  (def model (frame-model))
  (editor/insert (model :editor) "half a prompt")
  (check (= "half a prompt" (cc/command-draft model index)) "a command that reads the draft is handed it")
  (check (nil? (cc/command-draft model (slash/find-gateway-command "cron"))) "one that did not ask is never sent it")
  (slash/set-gateway-commands []))

(deftest "answers: a cell command runs at the gateway, naming the effects and the draft it reads"
  (slash/set-gateway-commands [@{"name" "note" "reads" @["draft"]} @{"name" "ping"}])
  (def asked (stub-gateway @{"/note keep this" @{"text" "kept"} "/ping" @{"text" "pong"}}))
  (def model (frame-model))
  (editor/insert (model :editor) "draft text")
  (commands/execute-slash-command model "/note keep this")
  (check (= "kept" (status-said model)) "the answer's text is the notice")
  (check (= "draft text" ((asked 0) "draft")) "the draft rides a command that reads it")
  (check (= "s-ans" ((asked 0) "session_id")) "run in this session")
  (check (deep= ["clipboard" "draft" "dismiss"] ((asked 0) "effects")) "the effects this shell performs")
  (commands/execute-slash-command model "/ping")
  (check (nil? ((asked 1) "draft")) "a command that did not ask is sent no draft")
  (set cc/api-call (fn [model method path body then & _] (then model @{:error "the cell failed"})))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/ping now")
  (check (= "/ping: the cell failed" (status-said model)) "a refusal reads as a room says it")
  (check (get-in model [:composer-status :error-p]) "said as a refusal")
  (check (= "/ping now" (editor/value (model :editor))) "the line stays to fix")
  (slash/set-gateway-commands []))

# ------------------------------------------------------------ effects

(deftest "answers: a draft effect comes in pictured with its blanks, set, inserted or appended"
  (each how ["set" "insert" "append"]
    (def model (frame-model))
    (editor/insert (model :editor) "ab")
    (cc/perform-answer-effects model @{"effects" @[@{"draft" "\e[31m red " "how" how}]})
    (def value (composer-value model))
    (check (not (string/find "\e" value)) (string how ": no ESC in the composer"))
    (check (string/find "␛[31m red " value) (string how ": its picture, its blanks kept"))
    (case how
      "set" (check (= "␛[31m red " value) "set replaces the draft")
      "insert" (check (= "ab␛[31m red " value) "insert at the caret")
      "append" (check (= "ab␛[31m red " value) "append at the end")))
  (def model (frame-model))
  (editor/insert (model :editor) "one\ntwo")
  (put (model :editor) :row 0) (put (model :editor) :col 0)
  (cc/perform-answer-effects model @{"effects" @[@{"draft" "!" "how" "append"}]})
  (check (= "one\ntwo!" (composer-value model)) "append goes to the end of the last line, wherever the caret was"))

(deftest "answers: dismiss closes the picker without its on-cancel; the clipboard; an unknown effect passes"
  (def model (frame-model))
  (var cancelled false)
  (dialog/open-picker-dialog model "Open" [(dialog/picker-row :label "x")] nil :on-cancel (fn [_] (set cancelled true)))
  (def copied @[])
  (def writer cc/clipboard-writer)
  (set cc/clipboard-writer (fn [model text] (array/push copied text)))
  (cc/perform-answer-effects model @{"effects" @[@{"dismiss" true} @{"clipboard" "copied text"} @{"shrug" 1}]})
  (set cc/clipboard-writer writer)
  (check (nil? (dialog/current model)) "the picker is gone")
  (check (not cancelled) "its on-cancel never ran")
  (check (deep= @["copied text"] copied) "the clipboard writer took the text")
  (check (cc/answer-dismisses-dialog-p @{"effects" @[@{"dismiss" true}]}))
  (check (not (cc/answer-dismisses-dialog-p @{"effects" @[@{"draft" "x"}]})))
  (check (cc/answer-sets-draft-p @{"effects" @[@{"draft" "x"}]}))
  (check (not (cc/answer-sets-draft-p @{"text" "t"})))
  (cc/clipboard-writer model "no program")
  (check (string/find "Copy failed" (status-said model)) "with no live program, nothing was written, said"))

(deftest "answers: a dismissing answer's words are held under the untouched draft"
  (slash/set-gateway-commands [@{"name" "done"}])
  (stub-gateway @{"/done" @{"text" "Saved." "effects" @[@{"dismiss" true}]}})
  (def model (frame-model))
  (editor/insert (model :editor) "keep me")
  (commands/execute-slash-command model "/done")
  (check (= "Saved" (status-said model)) "a status: no full stop")
  (check (get-in model [:composer-status :held]) "held, as a several-line answer is")
  (check (= "keep me" (composer-value model)) "the draft untouched")
  (slash/set-gateway-commands []))

(deftest "answers: the open effect, in no terminal this shell drives, says the line by hand"
  (def model (frame-model))
  (cc/perform-answer-effects model @{"effects" @[@{"open" "s-1" "prompt" "go on"}]})
  (check (string/find "Open it in a terminal: `" (status-said model)) "the line to open it by hand")
  (check (string/find "resume s-1 -- 'go on'`" (status-said model)) "the prompt one word, quoted"))

# ------------------------------------------------------------ open effect (open-effect-test.lisp)

(defn env-under [vars] (fn [name] (get vars name)))
(defn tab-command-under [vars &opt argv]
  (oe/terminal-tab-command (or argv ["nodecode" "resume" "s1"]) :directory "/w" :getenv (env-under vars) :darwin false))

(deftest "open effect: the terminal's own new-tab verb, ARGV whole"
  (def argv ["nodecode" "resume" "s1"])
  (check (deep= [["tmux" "new-window" "-c" "/w" "-n" "nodecode" "--" ;argv] false] (tab-command-under {"TMUX" "/tmp/t,1,0"})) "tmux")
  (check (deep= [["zellij" "run" "--cwd" "/w" "--name" "nodecode" "--" ;argv] false] (tab-command-under {"ZELLIJ" "0"})) "zellij")
  (check (deep= [["screen" "-X" "screen" "-t" "nodecode" ;argv] false] (tab-command-under {"STY" "123.pts-1"})) "screen")
  (check (deep= [["wezterm" "cli" "spawn" "--cwd" "/w" "--" ;argv] false] (tab-command-under {"WEZTERM_PANE" "3"})) "wezterm")
  (check (deep= [["kitty" "@" "--to" "unix:/tmp/k" "launch" "--type=tab" "--cwd" "/w" "--tab-title" "nodecode" ;argv] false]
                (tab-command-under {"KITTY_LISTEN_ON" "unix:/tmp/k"})) "kitty through its socket")
  (check (deep= [["wt" "-w" "0" "new-tab" "-d" "/w" "--title" "nodecode" ;argv] false] (tab-command-under {"WT_SESSION" "abc"})) "Windows Terminal")
  (def [command detach] (tab-command-under {"TERM_PROGRAM" "ghostty"}))
  (check (deep= argv (tuple/slice command (- (length command) 3))) "Ghostty: ARGV closes the command whole")
  (check (index-of "-e" command) "through -e")
  (check detach "on Linux Ghostty's window lives as long as the program: detached"))

(deftest "open effect: the innermost terminal wins; none, no command and no open"
  (check (= "tmux" (first (first (tab-command-under {"TMUX" "/t,1,0" "KITTY_LISTEN_ON" "unix:/k" "TERM_PROGRAM" "ghostty"})))))
  (check (nil? (tab-command-under {"KITTY_WINDOW_ID" "1"})) "kitty without a socket")
  (check (nil? (tab-command-under {"TMUX" "" "TERM_PROGRAM" "xterm"})) "an empty variable is unset")
  (check (nil? (tab-command-under {})) "nothing")
  (check (deep= ["clipboard" "draft" "dismiss" "open"] (oe/shell-effect-names :getenv (env-under {"TMUX" "/t,1,0"}))))
  (check (deep= ["clipboard" "draft" "dismiss"] (oe/shell-effect-names :getenv (env-under {})))))

(deftest "open effect: a session opens as nodecode resume ID -- PROMPT"
  (def argv (oe/open-session-argv "s-42" "look at this"))
  (check (deep= ["resume" "s-42" "--" "look at this"] (tuple/slice argv (- (length argv) 4))))
  (check (deep= (oe/shell-resume-argv "s-42") (oe/open-session-argv "s-42" nil)) "no prompt, nothing after the id")
  (check (= "'it'\\''s'" (util/shell-word "it's")) "a quote closed, escaped, reopened")
  (check (= "plain-word_1.2" (util/shell-word "plain-word_1.2"))))

# ------------------------------------------------------------ the dialog

(deftest "answers: a heading row is painted, never chosen; tabs and the summary"
  (def model (frame-model))
  (def d (cc/open-answer-dialog
           model (dialog-answer "Side questions"
                                @[@{"key" "#" "label" "QUESTION" "detail" "STATUS" "heading" true}
                                  @{"key" "1" "label" "first" "detail" "answered" "value" "one"}
                                  @{"key" "2" "label" "second" "detail" "answering"}]
                                @{"summary" "2 side questions" "context" "btw"})
           :line "/btw"))
  (def rows (dialog/picker-visible-rows d))
  (check ((first rows) :heading) "the first row arrives as a heading")
  (check (not ((rows 1) :heading)))
  (check (= "first" ((rows (d :selection)) :label)) "the list opens on the first row that can be chosen")
  (check (= "2 side questions" (d :subtitle)))
  (check (= :answer (d :kind)))
  (check (string/find "Side questions" (string/join (frame/compose-frame model) "\n")) "painted")
  (def t (cc/open-answer-dialog
           model (dialog-answer "Tabs" @[@{"key" "a" "label" "in a"} @{"key" "b" "label" "in b"}]
                                @{"tabs" @[@{"label" "A" "value" "a" "count" 1} @{"label" "B" "value" "b"}]})))
  (check (deep= @["in a"] (labels t)) "the strip opens on its first tab")
  (check (= 1 (get-in t [:tabs 0 :count])))
  (check (nil? (cc/open-answer-dialog model @{"text" "words alone"})) "an answer with no dialog opens nothing"))

(deftest "answers: Enter puts a row's value in the draft at the caret, in the trigger's place"
  (slash/set-gateway-commands [@{"name" "index" "trigger" "$" "reads" @["draft"]}])
  (def asked (stub-gateway @{"/index" (dialog-answer "Index" @[@{"label" "parse" "value" "$parse"}
                                                               @{"label" "plain" "value" "word"}])}))
  (def model (frame-model))
  (type-string model "$")
  (check (= "/index" ((asked 0) "line")) "the trigger typed as the draft's first character runs its command")
  (check (= "$" ((asked 0) "draft")) "handed the draft it reads")
  (def d (dialog/current model))
  (check (= "Index" (d :title)) "its dialog opens over the draft")
  (press model :enter)
  (check (= "$parse" (composer-value model)) "a value that begins with the trigger takes its place")
  (check (nil? (dialog/current model)))
  (type-string model " and $")
  (check (= 1 (length asked)) "the trigger later in the draft is text")
  (def model (frame-model))
  (type-string model "$")
  (press model :down)
  (press model :enter)
  (check (= "$word" (composer-value model)) "a value not beginning with it leaves the trigger")
  (slash/set-gateway-commands []))

(deftest "answers: a row's run lines run at the gateway; Esc and a toast read the dialog under it again"
  (slash/set-gateway-commands [@{"name" "jobs"}])
  (def parent-rows @[@{"label" "first" "run" @{"enter" "/jobs show 1" "space" "/jobs toggle 1"}}
                     @{"label" "second" "run" @{"enter" "/jobs show 2" "space" "/jobs toggle 2"}}
                     @{"label" "inert"}])
  (def asked (stub-gateway @{"/jobs" (dialog-answer "Jobs" parent-rows)
                             "/jobs show 2" (dialog-answer "Job 2" @[@{"label" "its line"}])
                             "/jobs toggle 2" @{"text" "Job 2 paused"}
                             "/jobs toggle 1" @{"text" "Job 1 set" "effects" @[@{"draft" "/jobs edit 1"}]}}))
  (def model (frame-model))
  (commands/execute-slash-command model "/jobs")
  (press model :down)
  (press model :enter)
  (check (= "/jobs show 2" ((last asked) "line")) "Enter runs the row's enter line")
  (check (= "Job 2" ((dialog/current model) :title)) "the dialog it answers opens over the stack")
  (press model :escape)
  (check (= "/jobs" ((last asked) "line")) "Esc reads the dialog under it again")
  (def d (dialog/current model))
  (check (= "Jobs" (d :title)))
  (check (= "second" ((dialog/picker-highlighted-row d) :label)) "on the row it was left on")
  (press model " ")
  (check (= "/jobs toggle 2" ((asked (- (length asked) 2)) "line")) "Space runs the row's space line")
  (check (= "Job 2 paused" (status-said model)) "its words are the notice")
  (check (= "Jobs" ((dialog/current model) :title)) "and the stack is read again")
  (check (= "second" ((dialog/picker-highlighted-row (dialog/current model)) :label)))
  (press model :up)
  (def n (length asked))
  (press model " ")
  (check (= "/jobs edit 1" (composer-value model)) "an answer that sets the draft")
  (check (nil? (dialog/current model)) "leaves the stack closed: the composer is where the person goes")
  (check (= (inc n) (length asked)) "nothing read again")
  (commands/execute-slash-command model "/jobs")
  (press model :down) (press model :down)
  (press model :enter)
  (check (nil? (dialog/current model)) "Enter on a row that does neither reads the stack under it: here none")
  (slash/set-gateway-commands []))

(deftest "answers: a stack whose line answers no dialog now gives way to the one under it"
  (def asked (stub-gateway @{"/a" (dialog-answer "A" @[@{"label" "a1"}])
                             "/b" @{"text" "gone"}}))
  (def model (frame-model))
  (cc/reopen-answer-dialog model [["/b" 0 "x"] ["/a" 0 "a1"]])
  (check (deep= @["/b" "/a"] (map |($ "line") asked)) "read nearest first")
  (check (= "A" ((dialog/current model) :title)) "the one under it opens")
  (def a (dialog/current model))
  (cc/reopen-answer-dialog model [["/a" 0 nil]])
  (check (= a (dialog/current model)) "a reopen never opens over a dialog opened meanwhile")
  (dialog/set-dialog model nil)
  (cc/reopen-answer-dialog model [])
  (check (nil? (dialog/current model)) "an empty stack opens nothing"))

(deftest "answers: a dismissing gesture opens its dialog as a new root"
  (def asked (stub-gateway @{"/a" (dialog-answer "A" @[@{"label" "go" "run" @{"enter" "/a go"}}])
                             "/a go" (merge (dialog-answer "Next" @[@{"label" "n"}]) @{"effects" @[@{"dismiss" true}]})}))
  (def model (frame-model))
  (cc/open-answer-dialog model (dialog-answer "A" @[@{"label" "go" "run" @{"enter" "/a go"}}]) :line "/a")
  (press model :enter)
  (check (= "Next" ((dialog/current model) :title)))
  (press model :escape)
  (check (nil? (dialog/current model)) "nothing under it")
  (check (= 1 (length asked))))

(deftest "answers: a row that asks takes its text in the field and runs its line as typed"
  (def model (frame-model))
  (editor/insert (model :editor) "half a prompt $")
  (cc/open-answer-dialog model (dialog-answer "View" @[@{"label" "Type one" "ask" @{"label" "Viewport" "line" "/details" "verb" "set"}}]))
  (press model :enter)
  (def d (dialog/current model))
  (check (= "Viewport" (d :input-label)) "the field wears the ask's label")
  (press model :enter)
  (check (string/find "Type the viewport first" (status-said model)) "an empty one says what it waits for")
  (type-string model "developer")
  (press model :enter)
  (check (= :developer (model :tool-detail)) "its line ran as typed")
  (check (= "half a prompt $" (composer-value model)) "the draft untouched")
  (cc/open-answer-dialog model (dialog-answer "View" @[@{"label" "Type one" "ask" @{"label" "Viewport" "line" "/details"}}]))
  (press model :enter)
  (type-string model "standard")
  (check (string/find "esc back" ((dialog/current model) :hint)) "the field says Esc goes back")
  (press model :escape)
  (check (= :developer (model :tool-detail)) "Esc ran nothing")
  (check (= "View" ((dialog/current model) :title)) "Esc goes back to the rows it came from"))

(deftest "answers: a builtin's dialog here runs a row's line in this shell"
  (def model (frame-model))
  (cc/open-answer-dialog model (dialog-answer "Viewport" @[@{"label" "Developer" "run" @{"enter" "/details developer"}}]) :here true)
  (press model :enter)
  (check (= :developer (model :tool-detail))))

(deftest "a question put away comes back with /answer; a draft naming a choice says answer"
  (def model (frame-model))
  (put model :questions @[@{"question_id" "q1" "session_id" "s-ans" "title" "Go on?" "choices" @["yes" "no"]
                            "expires_at" (+ (os/time) 60)}])
  (type-string model "/answer")
  (press model :enter)
  (def d (dialog/current model))
  (check (and d (= :question (d :kind))) "/answer puts the oldest question up")
  (check (deep= @["1. yes" "2. no"] (labels d)) "its choices the rows")
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc puts it away again")
  (frame/compose-frame model)
  (check (find |(deep= [:command "answer"] ($ 2)) (or (model :status-line-links) [])) "the status line's count opens it")
  (put model :turn-in-flight "t-1")
  (type-string model "2")
  (def hint (string/join (map |($ :text) (composer/steer-key-segs model))))
  (check (string/find "answer" hint) hint)
  (check (not (string/find "steer" hint)) "no steer offered over an answer")
  (put model :questions @[])
  (editor/reset (model :editor))
  (type-string model "/answer")
  (press model :enter)
  (check (= "No question is waiting for an answer" (status-said model)) (status-said model)))

(deftest "answers: help, -h or --help after a cell command is its usage, never sent as a value"
  (slash/set-gateway-commands [@{"name" "index" "description" "Search what is kept"}])
  (def asked (stub-gateway @{}))
  (def model (frame-model))
  (each words ["help" "-h" "--HELP"]
    (editor/reset (model :editor))
    (commands/execute-slash-command model (string "/index " words))
    (check (= "Usage: /index · Search what is kept" (status-said model)) (string "/index " words ": " (status-said model)))
    (check (= "/index " (editor/value (model :editor))) "the command comes back to type on"))
  (check (empty? asked) "nothing reached the gateway")
  (slash/set-gateway-commands []))

(deftest "answers: a cell command's help word shows the words it takes and its choices, the line kept"
  (def asked @[])
  (def was cc/api-call)
  (set cc/api-call (fn [model method path body then & _] (array/push asked body) (then model @{"text" "ran"})))
  (slash/set-gateway-commands [@{"name" "voice" "description" "How answers come back" "args" "[on|tts|off|replies]"}
                               @{"name" "threads" "description" "Every open thread"}])
  (def model (frame-model 100 30))
  (each [line usage] [["/voice help" "Usage: /voice [on|tts|off|replies] · How answers come back"]
                      ["/threads -h" "Usage: /threads · Every open thread"]]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (= usage (status-said model)) (string line ": " (status-said model)))
    (check (= (string (first (string/split " " line)) " ") (editor/value (model :editor))) (string line ": the command comes back to type on")))
  (check (empty? asked) "nothing runs at the gateway")
  (set cc/api-call was)
  (slash/set-gateway-commands []))

(deftest "answers: a cell's refusal that names its command reads as a sentence, the name typed in lower case"
  (slash/set-gateway-commands [@{"name" "threads"}])
  (set cc/api-call (fn [model method path body then & _]
                     (then model @{:error "/threads takes no argument; /threads alone lists every open thread"})))
  (def model (frame-model))
  (commands/execute-slash-command model "/THREADS zz")
  (check (= "/threads takes no argument; /threads alone lists every open thread" (status-said model)) (status-said model))
  (check (= "/THREADS zz" (editor/value (model :editor))) "the line stays to fix")
  (slash/set-gateway-commands []))

(deftest "answers: a cell's one-line answer reads as the TUI's statuses do, capitalised with no full stop"
  (slash/set-gateway-commands [@{"name" "paired"} @{"name" "boards"} @{"name" "where"} @{"name" "list"}])
  (stub-gateway @{"/paired" @{"text" "nobody is paired and no code is waiting"}
                  "/boards" @{"text" "No board is running."}
                  "/where" @{"text" "channels.discord: off · /gateway setup discord sets it up"}
                  "/list" @{"text" "one.\ntwo."}})
  (def model (frame-model))
  (commands/execute-slash-command model "/paired")
  (check (= "Nobody is paired and no code is waiting" (status-said model)) (status-said model))
  (commands/execute-slash-command model "/boards")
  (check (= "No board is running" (status-said model)) (status-said model))
  (commands/execute-slash-command model "/where")
  (check (= "channels.discord: off · /gateway setup discord sets it up" (status-said model)) "a line opening on a name stays")
  (commands/execute-slash-command model "/list")
  (check (= "one.\ntwo." (status-said model)) "several lines stay as written")
  (slash/set-gateway-commands []))

(deftest "answers: a one-line row of columns keeps its first word as written, a job's id not capitalised"
  (slash/set-gateway-commands [@{"name" "cron"}])
  (stub-gateway @{"/cron jobs" @{"text" "wake  paused  wake, 15m-4h  never fired"}})
  (def model (frame-model))
  (commands/execute-slash-command model "/cron jobs")
  (check (= "wake  paused  wake, 15m-4h  never fired" (status-said model)) (status-said model))
  (slash/set-gateway-commands []))

(deftest "answers: a cell's refusal ends with no full stop, as the TUI's own refusals do; a question keeps its mark"
  (slash/set-gateway-commands [@{"name" "sethome"}])
  (set cc/api-call (fn [model method path body then & _]
                     (then model @{:error (if (= (body "line") "/sethome zz")
                                            "/sethome has no choice named “zz”: it takes here or off."
                                            "/sethome has no choice named “hre”: it takes here or off. Did you mean “here”?")})))
  (def model (frame-model))
  (commands/execute-slash-command model "/sethome zz")
  (check (= "/sethome has no choice named “zz”: it takes here or off" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/sethome hre")
  (check (= "/sethome has no choice named “hre”: it takes here or off. Did you mean “here”?" (status-said model)) (status-said model))
  (slash/set-gateway-commands []))

(deftest "answers: a cell's one-line answer wraps on a narrow window, its remedy kept, as a built-in note does"
  (def was cc/api-call)
  (stub-gateway {"/sethome" @{"text" "No channel adapter is running: /gateway setup sets one up"}})
  (slash/set-gateway-commands [@{"name" "sethome" "description" "Make this chat the home channel"}])
  (def model (frame-model 60 24))
  (commands/execute-slash-command model "/sethome")
  (def painted (string/join (frame/compose-frame model) "\n"))
  (check (string/find "sets one up" painted) (string "the remedy shows at 60 columns:\n" painted))
  (check (not (string/find "setup…" painted)) "and the note is not cut")
  (set cc/api-call was)
  (slash/set-gateway-commands []))

(deftest "while a turn runs, a command line's keys say it runs, and the /exit the guard put back says it quits"
  (def model (frame-model))
  (put model :turn-in-flight "t-1")
  (defn hint [] (string/join (map |($ :text) (composer/steer-key-segs model))))
  (each line ["/details developer" "/themes zzz" "!ls"]
    (editor/reset (model :editor))
    (type-string model line)
    (check (and (string/find "run" (hint)) (not (string/find "steer" (hint))) (not (string/find "queue" (hint))))
           (string line ": " (hint))))
  (editor/reset (model :editor))
  (type-string model "say more")
  (check (and (string/find "steer" (hint)) (string/find "queue" (hint))) (string "a prompt steers or queues: " (hint)))
  (editor/reset (model :editor))
  (type-string model "/exit")
  (press model :enter)
  (check (= "/exit" (composer-value model)) "the guard puts the line back")
  (check (and (string/find "quit" (hint)) (not (string/find "run" (hint)))) (string "Enter on it quits: " (hint))))

(deftest "answers: what came of a command that waited for the turn stands in the composer; other news is a toast"
  (def model (frame-model))
  (defn heard [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}))
  (heard @{"type" "organism.notice" "text" "Snapshot late taken in 0.1s" "level" "info" "answer" true})
  (check (= "Snapshot late taken in 0.1s" (status-said model)) (status-said model))
  (check (not (get-in model [:composer-status :error-p])))
  (check (empty? (model :toasts)) "said once, where the answer would stand")
  (type-string model "next")
  (heard @{"type" "organism.notice" "text" "Snapshot late was not taken: no room" "level" "danger" "answer" true})
  (check (= "Snapshot late was not taken: no room" (status-said model)) (status-said model))
  (check (get-in model [:composer-status :error-p]) "a failure in the refusal's tone")
  (check (= "next" (editor/value (model :editor))) "what was typed meanwhile stays")
  (heard @{"type" "organism.notice" "text" "a cell's news" "level" "info"})
  (check (= 1 (length (model :toasts))) "news nobody asked for is a toast"))

(deftest "answers: a command still running says so after half a second, and its late answer stays under what was typed meanwhile"
  (slash/set-gateway-commands [@{"name" "probe"}])
  (def box (mailbox/new))
  (def after 0.5)
  (def was cc/api-call)
  (var answer nil)
  (set cc/api-call (fn [model method path body then & _] (set answer (fn [v] (then model v)))))
  (defn fresh []
    (def model (frame-model))
    (put model :program @{:running true :mailbox box})
    model)
  (defn drain [model seconds]
    (ev/sleep seconds)
    (while (pos? (mailbox/depth box)) (frame/update model (mailbox/take! box)))
    (frame/update model @{:type :tick}))
  (defn run [model line] (type-string model line) (press model :enter))
  (defn painted [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def tall (string/join (map |(string "advisory " $) (range 40)) "\n"))
  # (a) nothing is said at once, then that it runs, until the answer.
  (def model (fresh))
  (run model "/probe all")
  (check (= "" (status-said model)) "a quick command says nothing first")
  (drain model (+ after 0.1))
  (check (= "Running /probe all…" (status-said model)) (status-said model))
  (type-string model "hello")
  (check (string/find "Running /probe all…" (painted model)) "still said under a draft")
  (answer @{"text" "Timed out after 10s"})
  (check (string/find "Timed out after 10s" (painted model)) "(b) the answer shows under what was typed")
  (type-string model " there")
  (check (string/find "Timed out after 10s" (painted model)) "and stays as the typing goes on")
  (check (= "hello there" (composer-value model)) "the draft untouched")
  (check (not (string/find "Running" (painted model))) "it runs no more")
  (press model :escape)
  (check (not (string/find "Timed out" (painted model))) "Esc takes it down")
  # (c) a refusal said while it runs stands, then the answer takes its place.
  (def model (fresh))
  (run model "/probe")
  (run model "/usage zz")
  (def refusal (status-said model))
  (check (get-in model [:composer-status :error-p]) (string "refused: " refusal))
  (drain model (+ after 0.1))
  (check (= refusal (status-said model)) (string "the running word leaves it be: " (status-said model)))
  (answer @{"text" "Timed out after 10s"})
  (check (string/find "Timed out after 10s" (painted model)) "the answer is read, not a blank")
  # The same line again meanwhile is refused, and its answer opens all the same.
  (each [late opened] [[(dialog-answer "Probes" [@{"label" "one"}]) "Probes"] [@{"text" "all well"} nil]]
    (def model (fresh))
    (run model "/probe")
    (run model "/probe")
    (check (= "/probe is still running: its answer comes here" (status-said model)) (status-said model))
    (answer late)
    (check (= opened (get (dialog/current model) :title)) (string/format "%q" (get (dialog/current model) :title)))
    (unless opened (check (= "All well" (status-said model)) (status-said model)))
    (check (= "" (composer-value model)) (string "the line refused is answered, and goes: " (composer-value model))))
  # (d) a tall answer opens over no typing: it waits for the line again.
  (each [name late opened] [["a tall answer" @{"text" tall} "/probe"] ["a panel" (dialog-answer "Probes" [@{"label" "one"}]) "Probes"]
                              ["an answer for the draft" @{"text" "set" "effects" @[@{"draft" "its words"}]}]]
    (def model (fresh))
    (run model "/probe")
    (type-string model "please look")
    (answer late)
    (check (nil? (dialog/current model)) (string name " opens nothing under the keys"))
    (check (string/find "/probe is done: run it again to read it" (painted model)) (painted model))
    (type-string model " at this")
    (check (= "please look at this" (composer-value model)) "every key goes to the draft")
    (editor/reset (model :editor))
    (set answer nil)
    (run model "/probe")
    (check (nil? answer) "run again, it asks nothing")
    (when (nil? opened) (check (= "its words" (composer-value model)) "its words come in then"))
    (editor/reset (model :editor))
    (check (= opened (get (dialog/current model) :title)) (string name " opens: " (get (dialog/current model) :title)))
    (press model :escape)
    (run model "/probe")
    (check answer "once read, the next run asks anew"))
  # A dialog opened meanwhile is not replaced; the answer is there once it closes.
  (def model (fresh))
  (run model "/probe")
  (run model "/help")
  (def help (dialog/current model))
  (answer @{"text" "All well here"})
  (check (= help (dialog/current model)) "the dialog stays")
  (press model :escape)
  (check (string/find "All well here" (painted model)) (painted model))
  (set cc/api-call was)
  (slash/set-gateway-commands []))

(deftest "answers: a late answer standing under a dialog leaves the dialog's key row to be clicked"
  (def model (frame-model))
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "one" :value 1)] (fn [&] nil) :hint "enter select  esc close")
  (composer/say-late model "All well here")
  (put (model :composer-status) :born (- (os/clock :monotonic) 6))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "esc  close" $) rows))
  (check y (string "the keys are back on their row:\n" (string/join rows "\n")))
  (when y
    (each kind [:click :release]
      (frame/update model (msg/mouse kind (inc (string/find "esc  close" (rows y))) (inc y) :button :left))))
  (check (nil? (dialog/current model)) "a click on esc closes it"))

(deftest "answers: what was pasted after a command goes with it, and a refused line keeps its paste"
  (def tall (string/join (map |(string "error line " $) (range 13)) "\n"))
  (def was commands/api-call)
  (def asked @[])
  (var refusal nil)
  (set commands/api-call (fn [model method path body then & _]
                           (array/push asked [path body])
                           (then model (if refusal @{:error refusal} @{"title" "named" "text" "answered"}))))
  (commands/put-handlers)
  (defn paste [model text] (frame/update model @{:type :paste :text text}))
  (defn sent [path] (last (filter |(string/has-suffix? path ($ 0)) asked)))
  (def model (frame-model))
  # /btw wants a session that holds a turn.
  (frame/fold-event model @{"type" "turn.input_committed" "payload" @{"content" "hi" "disposition" "started" "role" "user"} "metadata" @{"turn_id" "t1" "event_id" "e1"}})
  (frame/fold-event model @{"type" "turn.started" "payload" @{} "metadata" @{"turn_id" "t1" "event_id" "e2"}})
  (frame/fold-event model @{"type" "turn.completed" "payload" @{} "metadata" @{"turn_id" "t1" "event_id" "e3"}})
  (type-string model "/btw what is wrong here: ")
  (paste model tall)
  (check (= "/btw what is wrong here: [Paste #1] " (composer-value model)) (composer-value model))
  (press model :enter)
  (check (= (string "what is wrong here: " tall) (get-in (sent "/btw") [1 "question"])) (string/format "%j" (sent "/btw")))
  (check (= (string "/btw what is wrong here: " tall) (string/trim (first (model :prompt-history)))) "the history has the words")
  (press model :escape)
  # A refusal puts the marker back, not the thirteen lines, and names it so.
  (set refusal (string "no name like “" tall "”"))
  (type-string model "/rename ")
  (paste model tall)
  (def typed (string/trim (composer-value model)))
  (press model :enter)
  (check (string/has-prefix? "error line 0 error line 1" (get-in (sent "/title") [1 "title"])) (string/format "%j" (sent "/title")))
  (check (= typed (string/trim (composer-value model))) (composer-value model))
  (check (string/find "No name like “[Paste #2]”" (status-said model)) (status-said model))
  (set refusal nil)
  (press model :enter)
  (check (= 2 (length (filter |(string/has-suffix? "/title" ($ 0)) asked))) "sent again as it stands")
  (check (string/find "error line 0" (get-in (sent "/title") [1 "title"])) "with its paste")
  (set commands/api-call was)
  (commands/put-handlers))

(deftest "answers: a long command pasted whole into an empty composer is that command, not a prompt"
  (def words (string/join (map |(string "word" $) (range 300)) " "))
  (defn paste [text]
    (def model (frame-model))
    (frame/update model @{:type :paste :text text})
    [(composer-value model) (composer/expand-composer-pastes model (composer-value model))])
  (def [shown whole] (paste (string "/rename " words)))
  (check (= "/rename [Paste #1] " shown) shown)
  (check (= (string "/rename " words) whole) "whole, the word and what follows it, the blank after the marker no part of it")
  (check (= "![Paste #1] " ((paste (string "!cat <<EOF\n" (string/repeat "line\n" 20) "EOF")) 0)) "a local command too")
  (check (= "[Paste #1] " ((paste (string "/etc/hosts " words)) 0)) "a path is a prompt")
  (check (= "[Paste #1] " ((paste (string "/nosuchcommand " words)) 0)) "and so is a word that names no command")
  (check (= "[Paste #1] " ((paste words) 0)) "as any other text is")
  (def model (frame-model))
  (type-string model "see ")
  (frame/update model @{:type :paste :text (string "/rename " words)})
  (check (= "see [Paste #1] " (composer-value model)) "after words it is text"))

(deftest "answers: what was pasted after ! runs whole"
  (def model (frame-model))
  (type-string model "!")
  (frame/update model @{:type :paste :text (string "cat <<EOF\n" (string/join (map |(string "row " $) (range 13)) "\n") "\nEOF")})
  (check (= "![Paste #1] " (composer-value model)) (composer-value model))
  (press model :enter)
  (def d (dialog/current model))
  (check (and d (= :local-command (d :kind))) "the view opens")
  (when d
    (check (wait-until (fn [] ((or (d :on-tick) (fn [&])) model d) (nil? (d :on-tick))) 5) "it ends")
    (check (= "row 12" ((last (d :rows)) :label)) (string/format "%j" (map |($ :label) (d :rows))))
    (check (not (string/find "\n" (d :subtitle))) "its header is one line")
    (press model :escape)))

(deftest "answers: with the shell's folder deleted, /clear and ! say so and keep the line; made again, both work"
  (when (not-on-windows "a shell whose folder is deleted" "it lets nobody delete a folder a program stands in") (break))
  (def was (os/cwd))
  (def lane-was commands/lane-call)
  (def folder (util/path-join home "gone-work"))
  (util/mkdirp folder)
  (def asked @[])
  (set commands/lane-call (fn [model cmd then & _] (array/push asked cmd)))
  (commands/put-handlers)
  (defer (do (os/cd was) (set commands/lane-call lane-was) (commands/put-handlers))
    (os/cd folder)
    (def model (frame-model))
    # As the launch does: the folder is read while it stands.
    (m/session-directory model)
    # A session with a turn in it, so /clear has something to leave.
    (frame/fold-event model @{"type" "turn.input_committed" "payload" @{"content" "hi" "disposition" "started" "role" "user"} "metadata" @{"turn_id" "t1" "event_id" "e1"}})
    (os/rmdir folder)
    (each line ["/clear" "!echo hi"]
      (editor/reset (model :editor))
      (type-string model line)
      (press model :enter)
      (check (string/find "gone-work is gone: start nodecode in another one" (status-said model)) (string line ": " (status-said model)))
      (check (= line (string/trim (composer-value model))) (string line " is kept: " (composer-value model)))
      (check (nil? (dialog/current model)) "no view opens"))
    (check (empty? asked) "no session is asked for in no folder")
    (check (first (protect (m/session-directory model))) "the frame still names it")
    # The path again, another folder: the shell's own is still the deleted one.
    (util/mkdirp folder)
    (press model :enter)
    (def d (dialog/current model))
    (check (and d (= :local-command (d :kind))) "! runs there")
    (when d
      (wait-until (fn [] ((or (d :on-tick) (fn [&])) model d) (nil? (d :on-tick))) 5)
      (check (deep= @["hi"] (map |($ :label) (d :rows))) (string/format "%j" (map |($ :label) (d :rows))))
      (press model :escape))
    (type-string model "/clear")
    (press model :enter)
    (check (string/has-suffix? "gone-work" (get-in asked [0 "request" "cwd"] "")) (string/format "%j" asked))))

(deftest "answers: a command that raises says what went wrong and keeps its line, and so does /settings over a broken config"
  (def model (frame-model))
  (defn enter [model]
    (def f (fiber/new (fn [] (press model :enter)) :ei))
    (resume f)
    (check (= :error (fiber/status f)) "the program still gets the error, for its log"))
  (def was (m/slash-commands "status"))
  (put m/slash-commands "status" (fn [model args] (error "no such thing")))
  (type-string model "/status")
  (enter model)
  (check (= "/status did not work: no such thing" (status-said model)) (status-said model))
  (check (get-in model [:composer-status :error-p]) "as a failure")
  (check (= "/status" (composer-value model)) "the line is kept")
  (put m/slash-commands "status" was)
  # A home whose config never read: none from before stands in for it.
  (def broken (util/path-join home "never-read"))
  (util/mkdirp broken)
  (def home-was (paths/home))
  (paths/set-home! broken)
  (spit (util/path-join broken "config.jsonc") "{\"channels\": nope}")
  (def model (frame-model))
  (type-string model "/settings")
  (enter model)
  (check (string/find "/settings did not work: config.jsonc: malformed JSON" (status-said model)) (status-said model))
  (check (= "/settings" (composer-value model)) "the line is kept")
  (paths/set-home! home-was))

(defn waiting-shell
  "A shell over a lane whose gateway answers only when told: [MODEL SENT
  ANSWER DRAIN LANE], SENT the commands it was sent, ANSWER giving one its
  result, DRAIN folding what came for SECONDS."
  []
  (def sent @[])
  (def lane (gw/make-lane @{:send (fn [f] (array/push sent (f "command")))} "s-ans" 0))
  (def model (frame-model))
  (def box (mailbox/new))
  (put model :client lane)
  (put model :program @{:running true :mailbox box})
  # A session with a turn, so /undo, /clear and /fork have something to do.
  (each [kind payload] [["turn.input_committed" @{"content" "hi" "disposition" "started" "role" "user"}] ["turn.started" @{}] ["turn.completed" @{}]]
    (frame/fold-event model @{"type" kind "payload" payload "metadata" @{"turn_id" "t1" "event_id" kind}}))
  (put model :composer-status nil)
  (defn drain [&opt seconds]
    (ev/sleep (or seconds 0.02))
    (while (pos? (mailbox/depth box))
      (def [_ cmd] (frame/update model (mailbox/take! box)))
      (when (function? cmd) (cmd))
      (ev/sleep 0.001))
    (frame/update model @{:type :tick}))
  (defn answer [cmd result]
    (when-let [ch (get-in lane [:awaiting (cmd "command_id")])]
      (put (lane :awaiting) (cmd "command_id") nil)
      (ev/give ch (merge @{"command_id" (cmd "command_id") "status" "accepted"} result)))
    (drain))
  # The turn's end read the account's meter: no part of a test here.
  (drain)
  (array/clear sent)
  (table/clear (lane :awaiting))
  [model sent answer drain lane])

(defn painted-rows [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
(defn enter-line [model line] (type-string model line) ((frame/update model (msg/key :enter)) 1))

(deftest "waiting: a built-in command the gateway is slow to answer says it runs, and is not sent twice"
  (each line ["/rename Frozen name" "/undo" "/think high" "/snapshot"]
    (def [model sent answer drain] (waiting-shell))
    (enter-line model line)
    (drain)
    (check (= "" (status-said model)) (string line " answered quickly says nothing first"))
    (def asked (length sent))
    (check (pos? asked) (string line " is sent"))
    (drain 0.6)
    (check (= (string "Running " line "…") (status-said model)) (string line ": " (status-said model)))
    (enter-line model line)
    (drain)
    (check (= asked (length sent)) (string line " is not sent a second time"))
    (check (string/find "is still running" (status-said model)) (status-said model))
    (check (= line (string/trim (composer-value model))) "its line is kept"))
  # One that goes to another session says so at once, and holds what is
  # entered meanwhile for it, itself too.
  (each [line saying] [["/clear" "Starting a new session…"] ["/fork" "Forking the session…"]]
    (def [model sent answer drain] (waiting-shell))
    (enter-line model line)
    (drain 0.6)
    (check (= saying (status-said model)) (string line ": " (status-said model)))
    (def asked (length sent))
    (enter-line model line)
    (drain)
    (check (= asked (length sent)) (string line " is not sent a second time"))
    (check (= (string saying " · “" line "” waits for it") (status-said model)) (status-said model)))
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/undo")
  (drain 0.6)
  (answer (first sent) @{"response" @{"turn_id" ""}})
  (check (= "Moved to that turn" (status-said model)) (status-said model))
  (check (empty? (model :work-notes)) "it runs no more")
  (enter-line model "/undo")
  (drain)
  (check (= 2 (length (filter |(= "navigate_checkpoint" ($ "type")) sent))) "answered, the next one is sent"))

(deftest "waiting: a dialog that opened and says it reads needs no word under it, and may be asked again"
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/sessions")
  (check (dialog/current model) "the list opens")
  (drain 0.6)
  (press model :escape)
  (check (not (string/find "Running" (painted-rows model))) (painted-rows model))
  (enter-line model "/sessions")
  (check (dialog/current model) "and opens again"))

(deftest "waiting: the answer to a command that took a while stays until the draft changes"
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/snapshot")
  (drain 0.6)
  (answer (first sent) @{"response" @{"value" "Snapshot taken in 9s: /snapshots lists it"}})
  (put (model :composer-status) :born (- (os/clock :monotonic) 20))
  (frame/update model @{:type :tick})
  (check (string/find "Snapshot taken in 9s" (painted-rows model)) "read by one who looked back later")
  (type-string model "x")
  (check (not (string/find "Snapshot taken in 9s" (painted-rows model))) "typing takes it down")
  # A command with a word of its own for its work keeps it.
  (def [model sent answer drain] (waiting-shell))
  (each [line word] [["/cells on goal" "Turning goal on…"] ["/backup" "Backing up this home…"]]
    (enter-line model line)
    (drain 0.6)
    (check (= word (status-said model)) (string line ": " (status-said model))))
  # A quick one is news, as before.
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/snapshot")
  (drain)
  (answer (first sent) @{"response" @{"value" "Snapshot taken"}})
  (put (model :composer-status) :born (- (os/clock :monotonic) 20))
  (frame/update model @{:type :tick})
  (check (not (string/find "Snapshot taken" (painted-rows model))) "a quick answer goes"))

(deftest "waiting: a command given while disconnected is refused at once and its line kept"
  (each line ["/undo" "/fork" "/clear" "/snapshot" "/rename New name"]
    (def [model sent answer drain lane] (waiting-shell))
    (put lane :closed true)
    (enter-line model line)
    (drain)
    (check (string/find "ot connected: try again once reconnected" (status-said model)) (string line ": " (status-said model)))
    (check (= line (string/trim (composer-value model))) (string line " is kept: " (composer-value model)))
    (check (empty? (lane :awaiting)) "nothing waits on a lane that is gone")))

(deftest "waiting: with no answer in its time a command says it may still happen, and a late answer is taken"
  (def was gw/answer-seconds)
  (set gw/answer-seconds 0.2)
  (defer (set gw/answer-seconds was)
    (def [model sent answer drain] (waiting-shell))
    (enter-line model "/undo")
    (drain 0.3)
    (check (= "No answer from the gateway yet: /undo may still happen" (status-said model)) (status-said model))
    (check (= "/undo" (string/trim (composer-value model))) "the line is kept")
    (press model :enter)
    (drain)
    (check (= 1 (length sent)) "and Enter on it does not ask for a second one")
    (check (string/find "not sent twice" (status-said model)) (status-said model))
    (answer (first sent) @{"response" @{"turn_id" ""}})
    (check (= "" (composer-value model)) (string "done after all, the line goes: " (composer-value model)))
    (check (= "Moved to that turn" (status-said model)) (status-said model))
    # Something else begun: a session that came late does not take the screen.
    (def [model sent answer drain] (waiting-shell))
    (enter-line model "/clear")
    (drain 0.3)
    (editor/reset (model :editor))
    (type-string model "my next words")
    (answer (first sent) @{"response" @{"session_id" "s-late"}})
    (check (= "s-ans" (model :session-id)) "the session stays the one in view")
    (check (= "my next words" (composer-value model)) "and so do the words")
    (check (string/find "The gateway has now answered /clear" (status-said model)) (status-said model))))

(deftest "waiting: a /clear given up on gives back the line held for its session, and Enter is this one's again"
  (def was gw/answer-seconds)
  (set gw/answer-seconds 0.2)
  (defer (set gw/answer-seconds was)
    (def [model sent answer drain] (waiting-shell))
    (enter-line model "/clear")
    (drain)
    (enter-line model "for the new one")
    (check (= "" (composer-value model)) "held on the way")
    (drain 0.3)
    (check (= "for the new one" (composer-value model)) (string "back: " (composer-value model)))
    (check (nil? (model :move)) "no session is on its way any more")
    (check (= "No answer from the gateway yet: /clear may still happen" (status-said model)) (status-said model))
    # Nothing typed since: the session that comes late after all is opened.
    (def [model sent answer drain] (waiting-shell))
    (enter-line model "/clear")
    (drain 0.3)
    (check (= "/clear" (string/trim (composer-value model))) "the line is kept")
    (answer (first sent) @{"response" @{"session_id" "s-late"}})
    (check (= "s-late" (model :session-id)) (string "opened: " (model :session-id)))))

(deftest "waiting: a prompt the gateway says nothing of for a second says what it waits for"
  (def [model sent answer drain] (waiting-shell))
  ((enter-line model "say hi"))
  (drain 0.3)
  (check (= "" (status-said model)) "a quick gateway: nothing")
  (drain 0.9)
  (check (= "Waiting for the gateway…" (status-said model)) (status-said model))
  (frame/update model @{:type :gateway-frame :frame @{"payload" @{"type" "gateway_turn_command_result" "result" @{"status" "accepted" "command" "start_turn" "command_id" (get (last sent) "command_id")}}}})
  (check (= "" (status-said model)) "admitted, it waits no more")
  ((enter-line model "say more"))
  (frame/update model @{:type :gateway-lost})
  (drain 1.1)
  (check (not (string/find "Waiting" (status-said model))) (status-said model)))

(deftest "waiting: a rename's field stays open as it saves, reads its refusal, and left alone only says what came of it"
  (def [model sent answer drain lane] (waiting-shell))
  (var back 0)
  (defn begin [name]
    (commands/rename-session model "s-other" "" (fn [model _] (++ back) (commands/open-help-dialog model)))
    (type-string model name)
    (press model :enter))
  (begin "brand new name")
  (check (= "Rename session" (get (dialog/current model) :title)) "it stays")
  (check (string/find "Saving…" (painted-rows model)) (painted-rows model))
  (press model :enter)
  (drain)
  (check (= 1 (length sent)) "Enter again asks nothing more")
  (answer (first sent) @{"status" "rejected" "message" "no room for it"})
  (check (string/find "No room for it" (painted-rows model)) "the refusal is read in the field")
  (check (= "brand new name" (get (dialog/current model) :input)) "the name still in it")
  (press model :enter)
  (drain)
  (answer (last sent) @{"response" @{"value" "{\"title\":\"brand new name\"}"}})
  (check (= 1 back) "named, the list it came from is back")
  (press model :escape)
  # Left while it saves.
  (begin "slow name")
  (drain)
  (press model :escape)
  (press model :escape)
  (set back 0)
  (type-string model "draft while waiting")
  (answer (last sent) @{"response" @{"value" "{\"title\":\"slow name\"}"}})
  (check (nil? (dialog/current model)) "nothing opens over what is typed")
  (check (= 0 back))
  (check (= "draft while waiting" (composer-value model)))
  (check (string/find "Named: slow name" (painted-rows model)) (painted-rows model))
  # Left, then refused: the name is in the word of it.
  (editor/reset (model :editor))
  (begin "lost name")
  (drain)
  (press model :escape)
  (press model :escape)
  (answer (last sent) @{"status" "rejected" "message" "no room for it"})
  (check (string/find "Not named “lost name”: no room for it" (status-said model)) (status-said model)))

(defn late-shell
  "waiting-shell with ROUTES (path or op -> decoded answer) read as they are
  asked, and every other call, a POST included, held: [MODEL HELD ANSWER DRAIN LANE], HELD
  the commands out, ANSWER (path-or-op result &opt refused) answering the
  oldest that asks for it."
  [routes]
  (def [model sent answer drain lane] (waiting-shell))
  (def held @[])
  (defn named [cmd] (cond (= "api" (cmd "op")) (get-in cmd ["args" 1]) (cmd "op") (cmd "op") (cmd "type")))
  (defn give [cmd v refused]
    (answer cmd (cond refused @{"status" "rejected" "message" v}
                      (= "organism_report" (cmd "type")) @{"response" v}
                      @{"response" @{"value" (if (= "api" (cmd "op")) (string (json/encode v)) v)}})))
  (defn settle [&opt seconds]
    (drain seconds)
    (while (not (empty? sent))
      (def cmd (first sent))
      (array/remove sent 0)
      (def v (unless (= "POST" (get-in cmd ["args" 0])) (get routes (named cmd))))
      (if (nil? v) (array/push held cmd) (give cmd v false))))
  [model held
   (fn [name v &opt refused]
     (def i (find-index |(string/has-suffix? name (named $)) held))
     (def cmd (when i (held i)))
     (check cmd (string name " was asked: " (string/format "%q" (map named held))))
     (when cmd (array/remove held i) (give cmd v refused) (settle)))
   settle lane])

(def late-routes
  "Two models and what /models asks beside them."
  {"/api/gateway/models" {"models" [{"provider" "acme" "model" "m1" "name" "M One"} {"provider" "acme" "model" "m2" "name" "M Two"}]}
   "/api/gateway/failover" {"chain" [] "triggers" [{"id" "rate_limit" "label" "rate limit" "on" true} {"id" "outage" "label" "outage" "on" true}]}
   "/api/gateway/auxiliary-model" {"provider" :null}
   "/api/gateway/decider-model" {"provider" :null "deciders" [{"id" "dj" "name" "DJev" "model" "j1" "base_url" "http://127.0.0.1:1" "local" true}]}
   "/api/gateway/target?session_id=s-ans" {"provider" "acme" "model" "m1" "effort" "low" "efforts" ["low" "high"]}
   "/api/gateway/target" {"provider" "acme" "model" "m1" "effort" "low" "efforts" ["low" "high"]}})

(defn pick-row [model value]
  (dialog/picker-reseat-selection (dialog/current model) value)
  (press model :enter))

(defn open-name-field [model text]
  (def f (dialog/picker-dialog :title "New" :input-label "Name" :on-input (fn [&] nil)))
  (dialog/set-dialog model f)
  (type-string model text)
  f)

(deftest "late: a model picked in /models opens its effort view only over a free shell, and what was begun since keeps its text"
  (defn picked []
    (def shell (late-shell late-routes))
    (def [model _ _ settle] shell)
    (enter-line model "/models")
    (settle)
    (pick-row model ["acme" "m2"])
    (settle)
    shell)
  (def [model held answer settle] (picked))
  (check (= "" (status-said model)) "a quick gateway says nothing first")
  (settle 0.3)
  (check (string/find "Saving…" (painted-rows model)) (painted-rows model))
  (def field (open-name-field model "mywork"))
  (answer "/model" {"default_moved" true})
  (check (= field (dialog/current model)) "the field stays")
  (check (= "mywork" (field :input)) (field :input))
  (press model :escape)
  (dialog/set-dialog model nil)
  (check (string/find "Model: M Two, for new sessions too · /think sets its effort" (painted-rows model)) (painted-rows model))
  (def [model held answer settle] (picked))
  (type-string model "a draft")
  (answer "/model" {})
  (check (nil? (dialog/current model)) "nothing opens over a draft")
  (type-string model "zz")
  (check (= "a draftzz" (composer-value model)) (composer-value model))
  (check (string/find "Model: M Two" (painted-rows model)) (painted-rows model))
  (def [model held answer settle] (picked))
  (answer "/model" {})
  (check (= "Reasoning effort" (get (dialog/current model) :title)) "over a free shell it opens")
  # A draft /models stood over (a key opens it) is nothing begun since.
  (def [model held answer settle] (late-shell late-routes))
  (type-string model "kept words")
  (models/open-models-picker model)
  (settle)
  (pick-row model ["acme" "m2"])
  (settle)
  (answer "/model" {})
  (check (= "Reasoning effort" (get (dialog/current model) :title)) "over the draft it stood over too")
  (check (= "kept words" (composer-value model))))

(deftest "late: a pick the gateway refuses puts its list back on the row, the reason on it, and Reconnected does not wipe it"
  (def [model held answer settle lane] (late-shell late-routes))
  (enter-line model "/models")
  (settle)
  (def d (dialog/current model))
  (frame/update model @{:type :gateway-lost})
  (put lane :closed true)
  (pick-row model ["acme" "m2"])
  (settle)
  (check (= d (dialog/current model)) "the list is back")
  (check (deep= ["acme" "m2"] (dialog/picker-highlighted-value d)) "on the row picked")
  (check (string/find "not connected: try again once reconnected" (painted-rows model)) (painted-rows model))
  (put lane :closed false)
  (frame/update model @{:type :gateway-reattached})
  (check (string/find "the gateway was away, and is back: try again" (painted-rows model)) (painted-rows model))
  (check (not (string/find "not connected" (painted-rows model))) "it waits for nothing that has happened")
  # What was said of the outage itself goes.
  (press model :escape)
  (frame/update model @{:type :gateway-lost})
  (frame/update model @{:type :status :error-p true :text "the organism cannot be reached (31 s); still trying"})
  (frame/update model @{:type :gateway-reattached})
  (check (= "Reconnected" (status-said model)) (status-said model))
  # Refused with a draft begun: only said.
  (def [model held answer settle] (late-shell late-routes))
  (enter-line model "/think")
  (settle)
  (pick-row model "high")
  (type-string model "words")
  (settle)
  (answer "/effort" "no such rung" true)
  (check (nil? (dialog/current model)) "no ladder over the draft")
  (check (string/find "no such rung" (painted-rows model)) (painted-rows model)))

(deftest "late: every pick says it is being saved, and a backup switch pressed again meanwhile flips once"
  (each [line value tabs] [["/models" ["acme" "m2"] 0] ["/models" [:decider "dj"] 2] ["/think" "high" 0]]
    (def [model held answer settle] (late-shell late-routes))
    (enter-line model line)
    (settle)
    (repeat tabs (press model :tab))
    (pick-row model value)
    (settle 0.3)
    (check (= "Saving…" (status-said model)) (string/format "%s %q: %s" line value (status-said model))))
  (each [opens value] [[|(models/open-models-picker $ :lands :default) ["acme" "m2"]] [|(commands/open-effort-dialog $ :default true) "high"]]
    (def [model held answer settle] (late-shell late-routes))
    (settings-sheet/open-settings-sheet model @{:theme opens})
    (press model :enter)
    (settle)
    (pick-row model value)
    (settle 0.3)
    (check (dialog/sheet? (dialog/current model)) "Settings is back")
    (check (string/find "Saving…" (painted-rows model)) (painted-rows model)))
  (def [model held answer settle] (late-shell late-routes))
  (enter-line model "/models backup")
  (settle)
  (repeat 3 (pick-row model [:backup :toggle "rate_limit"]))
  (settle 0.3)
  (check (string/find "Saving…" (painted-rows model)) (painted-rows model))
  (pick-row model [:backup :toggle "outage"])
  (settle)
  (check (= 1 (length held)) "one is out")
  (check (deep= @["outage"] (array ;(get-in held [0 "args" 2 "on"]))) (string/format "%q" (held 0)))
  (answer "/failover" {"chain" [] "triggers" [{"id" "rate_limit" "label" "rate limit" "on" false} {"id" "outage" "label" "outage" "on" true}]})
  (check (= 1 (length held)) "then the other switch, and no third")
  (check (empty? (get-in held [0 "args" 2 "on"])) (string/format "%q" (held 0)))
  (answer "/failover" {"chain" [] "triggers" [{"id" "rate_limit" "label" "rate limit" "on" false} {"id" "outage" "label" "outage" "on" false}]})
  (check (empty? held) "the presses again asked nothing")
  (check (string/find "Outage no longer switches to a backup" (painted-rows model)) (painted-rows model)))

(deftest "late: /doctor opens at once and fills, and closed or left it opens nothing"
  (def facts {"facts" [{"label" "git" "detail" "missing" "tone" "warn" "remedy" "install git"}]})
  (def [model held answer settle] (late-shell {}))
  (enter-line model "/doctor")
  (check (= "Doctor" (get (dialog/current model) :title)) "it opens at once")
  (check (string/find "Looking…" (painted-rows model)) (painted-rows model))
  (settle)
  (answer "/doctor" facts)
  (check (string/find "missing — install git" (painted-rows model)) (painted-rows model))
  (def [model held answer settle] (late-shell {}))
  (enter-line model "/doctor")
  (settle)
  (press model :escape)
  (def field (open-name-field model "mywork"))
  (answer "/doctor" facts)
  (check (= field (dialog/current model)) "the field stays")
  (check (= "mywork" (field :input)))
  # A look the outage took is asked again.
  (def [model held answer settle] (late-shell {}))
  (enter-line model "/doctor")
  (settle)
  (answer "/doctor" "the connection was lost before it answered" true)
  (check (string/find "Could not look: the connection was lost" (painted-rows model)) (painted-rows model))
  (frame/update model @{:type :gateway-reattached})
  (settle)
  (answer "/doctor" facts)
  (check (string/find "missing — install git" (painted-rows model)) (painted-rows model)))

(deftest "late: /status says a report that did not come, keeps the facts read before, and reads it again once reconnected"
  (def report {"version" "9.9" "profile" "work" "pid" 7 "turns" 0 "tasks" 3 "cells" "cron 2.0.0 peripheral LOADED"})
  (def [model held answer settle] (late-shell {"/api/gateway/health" [] "/api/gateway/usage?range=today" {"range" "today" "totals" {}}}))
  (enter-line model "/status")
  (settle)
  (answer "organism_report" "the connection was lost before it answered" true)
  (def screen (painted-rows model))
  (check (string/find "Could not read the status: the connection was lost before it answered" screen) screen)
  (check (not (string/find "none loaded" screen)) screen)
  (check (not (string/find "Version" screen)) screen)
  (frame/update model @{:type :gateway-reattached})
  (settle)
  (answer "organism_report" report)
  (check (string/find "cron" (painted-rows model)) (painted-rows model))
  (check (string/find "9.9" (painted-rows model)) (painted-rows model))
  (press model :enter)
  (settle)
  (answer "organism_report" "not connected: try again once reconnected" true)
  (def screen (painted-rows model))
  (check (string/find "9.9" screen) screen)
  (check (string/find "cron" screen) "the cells read before stay")
  (check (string/find "Could not read the status: not connected" screen) screen)
  (check (= 1 (length (string/find-all "Could not read the status" screen))) screen)
  (settle)
  (check (not (find |(= "organism_report" ($ "type")) held)) "asked once a time, not without end")
  (frame/update model @{:type :gateway-reattached})
  (settle)
  (answer "organism_report" (merge report {"version" "10.0"}))
  (def screen (painted-rows model))
  (check (string/find "10.0" screen) screen)
  (check (not (string/find "Could not read" screen)) screen)
  (check (string/find "enter  refresh" screen) "its keys show again"))

(deftest "late: every dialog whose read the outage took says so the same way, tries again on Enter, and fills once the gateway is back"
  (each [line path good shows]
    [["/usage" "/api/gateway/usage?range=all" {"range" "all" "totals" {"calls" 7}} "requests to a model"]
     ["/doctor" "/api/gateway/doctor" {"facts" [{"label" "git" "detail" "present" "tone" "ok"}]} "present"]
     ["/think" "/api/gateway/target?session_id=s-ans" {"provider" "acme" "model" "m1" "effort" "low" "efforts" ["low" "high"]} "high"]
     ["/sessions" "/api/gateway/sessions?limit=300&total=1&include=s-ans" [{"id" "s-ans" "title" "Mine" "turns" 1 "prompt" "hi"}] "Mine"]]
    (def [model held answer settle] (late-shell {}))
    (enter-line model line)
    (settle)
    (defn out [] (length (filter |(= path (get-in $ ["args" 1])) held)))
    (check (= 1 (out)) (string line " asked"))
    # /usage opens on its own range: the one that failed is looked at.
    (answer path "not connected: try again once reconnected" true)
    (when (= line "/usage")
      (while (not (= "all" (get-in (dialog/current model) [:tabs ((dialog/current model) :tab) :value]))) (press model :tab)))
    (def screen (painted-rows model))
    (check (string/find "Could not " screen) (string line " " screen))
    (check (string/find ": not connected: try again once reconnected" screen) (string line " " screen))
    (check (string/find "enter  try again" screen) (string line " " screen))
    (press model :enter)
    (settle)
    (check (= 1 (out)) (string line ": Enter asks again"))
    (check (dialog/current model) "the dialog stays")
    (answer path "not connected: try again once reconnected" true)
    (frame/update model @{:type :gateway-reattached})
    (settle)
    # (The footer reads the target then too.)
    (def footer (if (= line "/think") 1 0))
    (check (= (inc footer) (out)) (string line ": so does the gateway's return"))
    (repeat (out) (answer path good))
    (def screen (painted-rows model))
    (check (string/find shows screen) (string line " " screen))
    (check (not (string/find "not connected" screen)) (string line " " screen))
    (frame/update model @{:type :gateway-reattached})
    (settle)
    (check (= footer (out)) (string line ": what was read is not read again"))))

(defn setup-shell
  "late-shell on /gateway setup discord, its cell off; GIVE answers the
  switch and moves the cell as asked."
  []
  (def routes @{})
  (defn cell [on] (put routes "/api/gateway/cells" {"cells" [{"name" "channel-discord" "on" on}]}))
  (cell false)
  (put routes "/api/gateway/config"
       {"sections" [{"key" "channels.discord" "path" ["channels" "discord"] "enabled" true "guide" ""
                     "secret" {"noun" "bot token" "env" "token_env" "file" "token_file"} "fields" []}]})
  (def [model held answer settle lane] (late-shell routes))
  (defn give [&opt refused]
    (def cmd (find |(= "/api/gateway/cells" (get-in $ ["args" 1])) held))
    (when cmd (cell (get-in cmd ["args" 2 "on"])))
    (answer "/api/gateway/cells" (or refused {}) refused))
  (defn on? [] (get-in routes ["/api/gateway/cells" "cells" 0 "on"]))
  (enter-line model "/gateway setup discord")
  (settle)
  [model held answer settle lane give on?])

(deftest "gateway setup: left before the switch is answered, or its answer lost, the cell goes off again and that is said"
  (each lost [nil "the connection was lost before it answered"]
    (def [model held answer settle lane give on?] (setup-shell))
    (press model :escape)
    (settle)
    (check (= 1 (length held)) "nothing is asked while the switch is out")
    (give lost)
    (check (on?) "switched on after all")
    (check (= 1 (length held)) (string/format "then off is asked: %q" held))
    (give)
    (check (not (on?)) "off again")
    (check (= "Discord is off again: nothing saved" (status-said model)) (status-said model))
    (check (nil? (dialog/current model)) "the walk stays closed")))

(deftest "gateway setup: a cell nobody could turn off is said so past Reconnected"
  (def [model held answer settle lane give on?] (setup-shell))
  (give)
  (check ((dialog/current model) :input-secret) "the token step")
  (frame/update model @{:type :gateway-lost})
  (put lane :closed true)
  (press model :escape)
  (settle)
  (check (= "Discord stays on: /cells turns it off; nothing saved" (status-said model)) (status-said model))
  (each [text failed] [["reconnecting to the organism (attempt 3)" false] ["the organism cannot be reached (31 s); still trying" true]]
    (frame/update model @{:type :status :text text :error-p failed})
    (check (= text (status-said model)) "how the reconnecting goes is said over it"))
  (put lane :closed false)
  (frame/update model @{:type :gateway-reattached})
  (settle)
  (check (= "Discord stays on: /cells turns it off; nothing saved" (status-said model)) (status-said model)))

(deftest "gateway setup: a start the outage took says so, never Done, and Try again or the gateway's return starts over"
  (def [model held answer settle lane] (late-shell {}))
  (defn begun []
    (put lane :closed true)
    (enter-line model "/gateway setup discord")
    (settle)
    (def screen (painted-rows model))
    (check (string/find "Set up Discord · could not start" screen) screen)
    (check (not (string/find "Done" screen)) screen)
    (check (string/find "not connected: try again once reconnected" screen) screen)
    (put lane :closed false))
  (each again [|(press model :enter) |(frame/update model @{:type :gateway-reattached})]
    (begun)
    (again)
    (settle)
    (answer "/api/gateway/cells" {"cells" [{"name" "channel-discord" "on" true}]})
    (answer "/api/gateway/config"
            {"sections" [{"key" "channels.discord" "path" ["channels" "discord"] "enabled" true "guide" ""
                          "secret" {"noun" "bot token" "env" "token_env" "file" "token_file"} "fields" []}]})
    (check (= "Bot token" (get (dialog/current model) :input-label)) (painted-rows model))
    (check (not (string/find "not connected" (painted-rows model))) (string "nor the outage over it: " (painted-rows model)))
    (press model :escape)))

(deftest "gateway setup: a token sent while the gateway was away is still in its field, and so is one that could not be saved"
  (def [model held answer settle lane give] (setup-shell))
  (give)
  (put lane :closed true)
  (type-string model "made-up")
  (press model :enter)
  (settle)
  (check (= "made-up" ((dialog/current model) :input)) "nobody looked at it: kept")
  (check (not (string/find "made-up" (painted-rows model))) "masked")
  (put lane :closed false)
  (type-string model "-more")
  (frame/update model @{:type :gateway-reattached})
  (def screen (painted-rows model))
  (check (string/find "the gateway was away, and is back: try again" screen) screen)
  (check (not (string/find "not connected" screen)) screen)
  (check (= "made-up-more" ((dialog/current model) :input)) "what is typed since stays")
  (press model :enter)
  (settle)
  (check (= "made-up-more" (get-in (last held) ["args" 2 "secret"])) (string/format "Enter sends it: %q" held))
  (answer "/api/gateway/config" "no room for it" true)
  (check (= "made-up-more" ((dialog/current model) :input)) "the save failed, not the token: Enter tries again")
  (check (string/find "no room for it" (painted-rows model)) (painted-rows model))
  (check (not (string/find "made-up" (painted-rows model))) "masked"))

(deftest "late: a snapshot renamed or deleted says so as it goes, and its answer replaces nothing begun since"
  (def was commands/snapshot-names)
  (var names @["snap-b" "snap-a"])
  (set commands/snapshot-names (fn [] (array ;names)))
  (defer (set commands/snapshot-names was)
    (defn opened []
      (def shell (late-shell {"images" ""}))
      (enter-line (shell 0) "/snapshots")
      ((shell 3))
      (dialog/picker-reseat-selection (dialog/current (shell 0)) "snap-b")
      shell)
    # A rename: its field stays until the answer.
    (defn rename [model]
      (press model :f2)
      (type-string model "2")
      (press model :enter)
      (press model :enter))
    (def [model held answer settle] (opened))
    (rename model)
    (settle)
    (check (= 1 (length held)) "asked once")
    (check (string/find "Renaming…" (painted-rows model)) (painted-rows model))
    (answer "image-rename" "snap-b2 is taken" true)
    (check (= "Rename snap-b" (get (dialog/current model) :title)))
    (check (string/find "Snap-b2 is taken" (painted-rows model)) (painted-rows model))
    (press model :enter)
    (settle)
    (set names @["snap-b2" "snap-a"])
    (answer "image-rename" "ok")
    (check (= "snap-b2" (dialog/picker-highlighted-value (dialog/current model))) "back on the list, on the new name")
    (check (string/find "Renamed snap-b to snap-b2" (painted-rows model)) (painted-rows model))
    (set names @["snap-b" "snap-a"])
    (each [act op text] [[rename "image-rename" "Renamed snap-b to snap-b2"]
                         [(fn [model] (press model :delete) (press model :down) (press model :enter)) "image-delete" "Snapshot snap-b deleted"]]
      (each refused [false true]
        (def [model held answer settle] (opened))
        (act model)
        (settle 0.3)
        (check (string/find (if (= op "image-delete") "Deleting snap-b…" "Renaming…") (painted-rows model)) (painted-rows model))
        (def field (open-name-field model "mywork"))
        (answer op (if refused "no room" "snapshot snap-b deleted") refused)
        (check (= field (dialog/current model)) (string op ": the field stays"))
        (check (= "mywork" (field :input)))
        (dialog/set-dialog model nil)
        (check (string/find (if refused "o room" text) (painted-rows model)) (painted-rows model))))
    (def [model held answer settle] (opened))
    (press model :delete) (press model :down) (press model :enter)
    (type-string model "my draft")
    (settle)
    (answer "image-delete" "snapshot snap-b deleted")
    (check (nil? (dialog/current model)) "no list over a draft")
    (check (= "my draft" (composer-value model)))))

(deftest "waiting: /clear behind an /undo answered first: the old session's replay ends no move, and the line held goes to the new session"
  (def [model sent answer drain lane] (waiting-shell))
  (defn frame [payload]
    (def cmd ((frame/update model @{:type :gateway-frame :frame @{"payload" payload}}) 1))
    (each c (if (indexed? cmd) cmd [cmd]) (when (function? c) (c)))
    (drain))
  (defn replayed [sid]
    (frame @{"type" "session_stream_resumed" "session_id" sid "accumulated_frames" @[]
             "replay_chunk_index" 0 "replay_chunk_final" true "pending_prompts" @[]}))
  (defn asked [type] (filter |(= type ($ "type")) sent))
  (enter-line model "/undo")
  (enter-line model "/clear")
  (enter-line model "for the new one")
  (drain)
  (frame @{"type" "session_resync_required" "session_id" "s-ans"})
  (replayed "s-ans")
  (answer (first (asked "navigate_checkpoint")) @{"response" @{"turn_id" ""}})
  (check (empty? (asked "start_turn")) "the old session does not get it")
  (check (string/find "“for the new one” waits for it" (painted-rows model)) (painted-rows model))
  (answer (first (asked "create_session")) @{"response" @{"session_id" "s-new"}})
  (check (= "s-new" (model :session-id)) "the shell goes to the new session")
  (check (empty? (asked "start_turn")) "held till that one stands")
  (replayed "s-new")
  (check (deep= @[["s-new" "for the new one"]] (map |[($ "session_id") (get-in $ ["request" "prompt"])] (asked "start_turn")))
         (string/format "sent there, once: %j" (asked "start_turn"))))

(deftest "waiting: a command the lost connection left unanswered is still named once the shell is back on it"
  (each [line after draft words]
    [["/clear" nil "/clear" "No answer to /clear before the connection was lost: it is back in the composer"]
     ["/undo" nil "/undo" "No answer to /undo before the connection was lost: it is back in the composer"]
     ["/clear" "held words" "held words" "No answer to /clear before the connection was lost: it is kept in history (↑ once the composer is empty)"]]
    (def [model sent answer drain lane] (waiting-shell))
    (enter-line model line)
    (when after (enter-line model after))
    (drain)
    # As the lane's reader does when its stream ends (tui/gateway).
    (answer (first sent) @{"status" "rejected" "code" "connection_lost" "message" "the connection was lost before it answered"})
    (frame/update model @{:type :gateway-lost})
    (frame/update model @{:type :status :text "reconnecting to the organism (attempt 3)"})
    (frame/update model @{:type :gateway-reattached})
    (frame/update model @{:type :gateway-frame
                          :frame @{"payload" @{"type" "session_stream_resumed" "session_id" "s-ans" "accumulated_frames" @[]
                                               "replay_chunk_index" 0 "replay_chunk_final" true "pending_prompts" @[]}}})
    (check (= draft (string/trim (composer-value model))) (string line ": " (composer-value model)))
    (check (= words (status-said model)) (status-said model))
    (check (string/find "before the connection was lost" (painted-rows model)) "on the screen, under the line")
    # The next loss has nothing of this one's to say, once that is read.
    (composer/show-status model nil)
    (frame/update model @{:type :gateway-lost})
    (frame/update model @{:type :gateway-reattached})
    (check (= "Reconnected" (status-said model)) (status-said model))))

(deftest "/redo entered behind an /undo not answered yet takes the prompt it restored out of the composer"
  (each [touched left] [[nil ""] [" more" "hi more"]]
    (def [model sent answer drain] (waiting-shell))
    (enter-line model "/undo")
    (enter-line model "/redo")
    (drain)
    (def moves (filter |(= "navigate_checkpoint" ($ "type")) sent))
    (check (deep= @["undo" "redo"] (map |($ "direction") moves)) (string/format "%j" moves))
    (answer (moves 0) @{"response" @{"turn_id" "" "undone_prompt" "hi" "redo_available" true}})
    (check (= "hi" (composer-value model)) (string "the undo gives the prompt back: " (composer-value model)))
    (when touched (type-string model touched))
    (answer (moves 1) @{"response" @{"turn_id" "t1" "redone_turns" 1}})
    (check (= "Redone: the turn is back" (status-said model)) (status-said model))
    (check (= left (composer-value model)) (string "after the redo: " (composer-value model)))))

(deftest "a reconnected shell whose session the gateway does not know stands on one it does, with all that was typed"
  (defn unknown [model]
    (def [_ cmd] (frame/update model @{:type :gateway-frame
                                       :frame @{"payload" @{"type" "sync_protocol_error" "code" "no_session" "session_id" (m/session-id model)
                                                            "message" (string "no session " (m/session-id model))}}}))
    (when cmd (cmd)))
  (defn reconnected [fork]
    (def [model sent answer drain lane] (waiting-shell))
    (when fork
      (put model :standby-fork {"id" "s-ans" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
      (put model :session-label "Fork of Lighthouse"))
    (type-string model "half a thought")
    (frame/update model @{:type :gateway-lost})
    (frame/update model @{:type :gateway-reattached})
    (drain)
    (array/clear sent)
    (unknown model)
    (drain)
    [model sent answer drain lane])
  # An unsent fork: its parent, and why.
  (def [model sent _ _ lane] (reconnected true))
  (check (= "s-up" (m/session-id model) (lane :session-id)) (string (m/session-id model)))
  (check (= "The unsent fork was lost when nodecode restarted: this is “Lighthouse”" (status-said model)) (status-said model))
  (check (= "half a thought" (composer-value model)) "the draft goes along")
  (check (nil? (model :standby-fork)) "and no fork is left")
  (check (find |(= "s-up" (get-in $ ["subscriptions" 0 "session_id"])) sent) "its turns are asked for")
  # Any other: a new session.
  (def [model sent answer drain lane] (reconnected false))
  (def ask (find |(= "create_session" ($ "type")) sent))
  (check ask (string/format "a session is asked for: %j" sent))
  (answer ask @{"response" @{"session_id" "s-new"}})
  (check (= "s-new" (m/session-id model) (lane :session-id)) (string (m/session-id model)))
  (check (= "That session is no longer in this home: this is a new one" (status-said model)) (status-said model))
  (check (= "half a thought" (composer-value model)) (composer-value model)))

(deftest "a prompt the gateway refuses goes back to the composer, ahead of what was typed since"
  (def [model sent answer drain] (waiting-shell))
  ((enter-line model "tell me more"))
  (def asked (find |(= "start_turn" ($ "type")) sent))
  (type-string model "and more")
  (frame/update model @{:type :gateway-frame
                        :frame @{"payload" @{"type" "gateway_turn_command_result"
                                             "result" @{"command" "start_turn" "status" "rejected" "command_id" (asked "command_id")
                                                        "session_id" "s-ans" "code" "bad_request" "message" "no room"}}}})
  (check (= "tell me more\n\nand more" (composer-value model)) (composer-value model))
  (check (= "Not sent: no room" (status-said model)) (status-said model)))

(deftest "a fork not yet sent keeps its name over a reconnect"
  (def [model] (waiting-shell))
  (put model :standby-fork {"id" "s-ans" "parent_id" "s-up" "title" nil "message_count" 0 "unsent" true})
  (put model :session-label "Fork of Lighthouse")
  (frame/update model @{:type :gateway-lost})
  (frame/update model @{:type :gateway-reattached})
  (check (= "Fork of Lighthouse" (model :session-label)) (string (model :session-label)))
  (check (m/unsent-fork? model) "and is still the fork standing by"))

(deftest "waiting: commands held for a session on its way are named where they went, whatever became of the move"
  # Esc: the words come back, the commands go to the history, and the status says which.
  (each [held draft words]
    [[["/undo" "/details dev" "/foo"] "" "Not sent: /undo, /details dev and /foo are kept in history (↑)"]
     [["/undo" "hello" "/status"] "hello" "Not sent: your prompt is back in the composer; /undo and /status are kept in history (↑ once the composer is empty)"]
     [["one" "/undo" "two"] "one\n\ntwo" "Not sent: your prompts are back in the composer; /undo is kept in history (↑ once the composer is empty)"]
     [["one" "two"] "one\n\ntwo" "Not sent: they are back in the composer"]
     [["/undo"] "/undo" "Not sent: it is back in the composer"]]
    (def [model sent answer drain] (waiting-shell))
    (enter-line model "/fork")
    (each line held (enter-line model line))
    (frame/update model (msg/key :escape))
    (check (= draft (composer-value model)) (composer-value model))
    (check (= words (status-said model)) (status-said model))
    (each line (filter |(string/has-prefix? "/" $) held)
      (check (or (= line draft) (index-of line (model :prompt-history))) (string line " is in the history"))))
  # The move is refused: the refusal ends on the commands not run.
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/fork")
  (enter-line model "/rename Q")
  (enter-line model "/think")
  (drain)
  (answer (last sent) @{"status" "rejected" "message" "no room"})
  (check (= "/fork" (string/trim (composer-value model))) (composer-value model))
  (check (= "Could not fork: no room · /rename Q and /think were not run (↑)" (status-said model)) (status-said model))
  (check (nil? (model :not-run)) "named once")
  # Lost with the connection: named once the shell is back.
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/fork")
  (enter-line model "/undo")
  (enter-line model "/tree")
  (drain)
  (answer (last sent) @{"status" "rejected" "code" "connection_lost" "message" "the connection was lost before it answered"})
  (frame/update model @{:type :gateway-lost})
  (frame/update model @{:type :gateway-reattached})
  (check (= "No answer to /fork before the connection was lost: it is back in the composer · /undo and /tree were not run (↑)" (status-said model))
         (status-said model)))

(deftest "waiting: a search typed in the snapshots list while a rename runs is there still once it lands"
  (def was commands/snapshot-names)
  (var names @["fresh-one" "snap-b" "fresh-two"])
  (set commands/snapshot-names (fn [&] names))
  (defer (set commands/snapshot-names was)
    (def [model held answer settle] (late-shell {"images" ""}))
    (enter-line model "/snapshots")
    (settle)
    (dialog/picker-reseat-selection (dialog/current model) "snap-b")
    (press model :f2)
    (type-string model "2")
    (press model :enter)
    (settle)
    (press model :escape)
    (type-string model "fres")
    (press model :down)
    (def on (dialog/picker-highlighted-value (dialog/current model)))
    (press model :left)
    (set names @["fresh-one" "snap-b2" "fresh-two"])
    (answer "image-rename" "ok")
    (def d (dialog/current model))
    (check (= "fres" (d :search)) (string/format "the search: %q" (d :search)))
    (check (= on (dialog/picker-highlighted-value d)) (string/format "on its row: %q, not %q" on (dialog/picker-highlighted-value d)))
    (check (string/find "Renamed snap-b to snap-b2" (painted-rows model)) (painted-rows model))
    (type-string model "h")
    (check (= "frehs" (d :search)) (string/format "typing goes on at the caret: %q" (d :search)))
    # With nothing typed the list opens on the new name.
    (put d :search "")
    (dialog/forget-visible-memo d)
    (dialog/picker-reseat-selection d "snap-b2")
    (press model :f2)
    (type-string model "3")
    (press model :enter)
    (settle)
    (press model :escape)
    (set names @["fresh-one" "snap-b23" "fresh-two"])
    (answer "image-rename" "ok")
    (check (= "snap-b23" (dialog/picker-highlighted-value (dialog/current model))) "the renamed row")))

(deftest "late: /resume NAME while disconnected says so and keeps the line; only the gateway's word is that no session has the name"
  (def [model held answer settle lane] (late-shell {}))
  (each line ["/resume Held" "/resume Held one"]
    (put lane :closed true)
    (enter-line model line)
    (settle)
    (check (= "Not connected: try again once reconnected" (status-said model)) (string line ": " (status-said model)))
    (check (= line (string/trim (composer-value model))) (composer-value model))
    (editor/reset (model :editor)))
  (put lane :closed false)
  # The list that cannot be read is no list without it.
  (enter-line model "/resume Held one")
  (settle)
  (answer "/api/gateway/sessions?limit=300&total=1&search=Held%20one" "no answer from the store" true)
  (check (= "No answer from the store" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (enter-line model "/resume Held")
  (settle)
  (repeat 2 (when-let [cmd (first held)] (answer (get-in cmd ["args" 1]) "session does not exist" true)))
  (answer "/api/gateway/sessions?limit=300&total=1&search=Held" [{"id" "s-HELD0000" "title" "Held" "turns" 1 "prompt" "hi"}])
  (answer "/api/gateway/sessions/s-HELD0000" {"session_id" "s-HELD0000" "title" "Held" "cwd" "/tmp"})
  (check (= "s-HELD0000" (model :session-id)) (status-said model)))

(deftest "late: /snapshots opened while disconnected says it could not read which one is running, and marks it once the gateway is back"
  (def was commands/snapshot-names)
  (set commands/snapshot-names (fn [] @["snap-b" "snap-a"]))
  (defer (set commands/snapshot-names was)
    (def [model held answer settle lane] (late-shell {}))
    (put lane :closed true)
    (enter-line model "/snapshots")
    (settle)
    (def screen (painted-rows model))
    (check (string/find "Could not read which one is running: not connected: try again once reconnected" screen) screen)
    (check (string/find "enter  try again" screen) screen)
    (check (not (string/find "f2  rename" screen)) screen)
    (def d (dialog/current model))
    (press model :delete)
    (press model :f2)
    (check (= d (dialog/current model)) "that row is no snapshot to rename or delete")
    (press model :down) (press model :down)
    (check (= "snap-b" (dialog/picker-highlighted-value d)))
    (put lane :closed false)
    (frame/update model @{:type :gateway-reattached})
    (settle)
    (answer "images" "snap-a  2026  1 MB  <- running now\nsnap-b  2026  1 MB\n")
    (def screen (painted-rows model))
    (check (string/find "current" screen) screen)
    (check (not (string/find "Could not read" screen)) screen)
    (check (= "snap-b" (dialog/picker-highlighted-value d)) "the highlight stays where it was put")
    (frame/update model @{:type :gateway-reattached})
    (settle)
    (check (not (find |(= "images" ($ "op")) held)) "what was read is not read again")))

(deftest "late: /fork right behind /rename names the fork for the name just given"
  (def [model held answer settle] (late-shell {}))
  (enter-line model "/rename Alpha9")
  (enter-line model "/fork")
  (settle)
  (answer "/api/gateway/sessions/s-ans/title" {"title" "Alpha9"})
  (answer "/api/gateway/sessions" {"session_id" "s-forked"})
  (check (= "s-forked" (model :session-id)) (status-said model))
  (check (= "Fork of Alpha9" (model :session-label)) (string (model :session-label)))
  (check (= "Forked from “Alpha9”: send a prompt to keep it" (status-said model)) (status-said model)))

(defn sheet-rows
  "The words of the sheet open over MODEL, as text."
  [model]
  (frame/compose-frame model)
  (string/join (map text/strip-escapes (get-in (dialog/current model) [:layout 0] [])) "\n"))

(deftest "late: /cells says it reads the cells, with a search and without, and Enter after /cells NAME waits for them"
  (each [w h] [[100 30] [60 14]]
    (def [model held answer settle] (late-shell {}))
    (frame/update model (msg/window-size w h))
    (enter-line model "/cells")
    (settle)
    (check (string/find "Reading the cells…" (sheet-rows model)) (sheet-rows model))
    (check (string/find "+ New cell" (sheet-rows model)) (sheet-rows model))
    (type-string model "board")
    (check (string/find "Reading the cells…" (sheet-rows model)) (sheet-rows model))
    (check (not (string/find "Nothing matches" (sheet-rows model))) (sheet-rows model))
    (press model :tab)
    (check (not (string/find "Reading the cells…" (sheet-rows model))) "the Hub tab reads its own")
    (press model :tab)
    (answer "/api/gateway/cells" {"cells" [{"name" "board" "on" false "source" "shipped" "description" "Boards"}]})
    (check (not (string/find "Reading the cells…" (sheet-rows model))) (sheet-rows model))
    (check (string/find "board" (sheet-rows model)) (sheet-rows model)))
  (def [model held answer settle] (late-shell {}))
  (enter-line model "/cells board")
  (settle)
  (def s (dialog/current model))
  (check (not (string/find "enter  new cell" (sheet-rows model))) (sheet-rows model))
  (press model :enter)
  (check (= s (dialog/current model)) "the sheet stays")
  (check (= "" (composer-value model)) (composer-value model))
  (answer "/api/gateway/cells" {"cells" [{"name" "board" "on" false "source" "shipped" "description" "Boards"}]})
  (check (string/find "Off: enter turns it on" (sheet-rows model)) (sheet-rows model))
  # Not read: why is said, a search or not.
  (def [model held answer settle] (late-shell {}))
  (enter-line model "/cells")
  (settle)
  (answer "/api/gateway/cells" "not connected: try again once reconnected" true)
  (check (string/find "Could not read the cells:" (sheet-rows model)) (sheet-rows model)))

(deftest "late: /cells off NAME then on NAME, both sent before the first answer, leaves the cell on"
  (def [model held answer settle] (late-shell {}))
  (var on true)
  (defn rows [] {"cells" [{"name" "board" "on" on "started" on "source" "shipped" "description" "Boards"}]})
  (enter-line model "/cells off board")
  (enter-line model "/cells on board")
  (settle)
  (repeat 2 (answer "/api/gateway/cells" (rows)))
  (each want [false true]
    (def cmd (first held))
    (check (deep= {"name" "board" "on" want} (freeze (get-in cmd ["args" 2]))) (string/format "%q" cmd))
    (set on want)
    (answer "/api/gateway/cells" (merge (rows) {"text" (string "board is " (if want "on" "off"))})))
  (check on "on, as asked last")
  (check (= "board is on" (status-said model)) (status-said model)))

(import /nodecode/tui/prompt-stash)

(deftest "waiting: the next command typed onto a held command given back runs alone"
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/fork")
  (enter-line model "/rename Q")
  (frame/update model (msg/key :escape))
  (check (= "/rename Q" (composer-value model)) (composer-value model))
  (enter-line model "/think")
  (check (deep= @["/think"] (map |($ :text) (get-in model [:move :held]))) "the held line is /think alone")
  # Given back where the move ends too.
  (def [model] (waiting-shell))
  (enter-line model "/fork")
  (enter-line model "/btw why is it")
  (prompt-stash/end-move model)
  (enter-line model "/tree")
  (check (= "/tree" (model :submitted)) (string (model :submitted)))
  # A prompt given back is words: what is typed onto it goes with it.
  (def [model] (waiting-shell))
  (enter-line model "/fork")
  (enter-line model "why is it")
  (frame/update model (msg/key :escape))
  (check (nil? (model :kept-line)) "a prompt is no kept command"))

(deftest "Up over a refused command walks the whole history: the commands its status names come back"
  (def [model sent answer drain] (waiting-shell))
  (put model :prompt-history @["an older prompt"])
  (enter-line model "/fork")
  (enter-line model "/rename Q")
  (enter-line model "/think")
  (drain)
  (answer (last sent) @{"status" "rejected" "message" "no room"})
  (def kept (composer-value model))
  (check (= "/fork" (string/trim kept)) kept)
  (def seen (seq [_ :range [0 2]] (press model :up) (composer-value model)))
  (check (deep= @["/think" "/rename Q"] seen) (string/format "%j" seen))
  (press model :down) (press model :down)
  (check (= kept (composer-value model)) "Down past the newest: the refused line again")
  # Changed, it is a draft like any other: Up looks for what begins with it.
  (type-string model " x")
  (press model :up)
  (check (string/has-prefix? "No earlier prompt starts with" (status-said model)) (status-said model)))

(deftest "waiting: a name entered over another still being saved is saved next, and one only typed stays in the field"
  (def [model sent answer drain] (waiting-shell))
  (var back @[])
  (defn enter [name] (frame/update model (msg/key "u" :mod msg/mod-ctrl)) (type-string model name) (press model :enter) (drain))
  (defn named [name] (answer (last sent) @{"response" @{"value" (string/format `{"title":"%s"}` name)}}) (drain))
  (defn begin [] (commands/rename-session model "s-other" "Old" (fn [model title] (array/push back title))))
  (begin)
  (enter "Teh typo")
  (enter "The fixed")
  (check (= 1 (length sent)) "one at a time")
  (type-string model " na")
  (named "Teh typo")
  (check (= 2 (length sent)) (string/format "the second is asked for: %j" sent))
  (check (string/find "The fixed" (string/format "%j" (last sent))) (string/format "as it was entered: %j" (last sent)))
  (named "The fixed")
  (check (= "The fixed na" (get (dialog/current model) :input)) "typed since and not entered: there still")
  (check (string/find "Named: The fixed" (painted-rows model)) (painted-rows model))
  (check (empty? back) "the list waits")
  (press model :escape)
  (check (deep= @["The fixed"] back) "and comes back with the name saved")
  # Left with the second entered: it is saved all the same.
  (begin)
  (enter "One")
  (enter "Two")
  (press model :escape)
  (named "One")
  (named "Two")
  (check (= 4 (length sent)) (string (length sent)))
  (check (= "Named: Two" (status-said model)) (status-said model)))

(deftest "late: a snapshot's name entered over another still being given is given next"
  (def was commands/snapshot-names)
  (var names @["snap-b" "snap-a"])
  (set commands/snapshot-names (fn [] (array ;names)))
  (defer (set commands/snapshot-names was)
    (def [model held answer settle] (late-shell {"images" ""}))
    (enter-line model "/snapshots")
    (settle)
    (dialog/picker-reseat-selection (dialog/current model) "snap-b")
    (press model :f2)
    (defn enter [name] (frame/update model (msg/key "u" :mod msg/mod-ctrl)) (type-string model name) (press model :enter) (settle))
    (defn renamed [name] (set names @[name "snap-a"]) (answer "image-rename" "ok") (settle))
    (enter "teh")
    (enter "the")
    (renamed "teh")
    (check (= "Rename teh" (get (dialog/current model) :title)) "the field stays")
    (check (deep= @["teh" "the"] (array ;(get-in held [0 "args"]))) (string/format "from the name it has now: %j" held))
    (type-string model "x")
    (renamed "the")
    (check (= "thex" (get (dialog/current model) :input)) "typed since: there still")
    (press model :escape)
    (settle)
    (check (= "the" (dialog/picker-highlighted-value (dialog/current model))) "back on the list as it is now")
    (check (string/find "Renamed snap-b to the" (painted-rows model)) (painted-rows model))))

(deftest "a command being typed stays under the hands when lines come back from a move, a refusal or a turn's end"
  (defn refused [held draft]
    (def [model sent answer drain] (waiting-shell))
    (enter-line model "/fork")
    (enter-line model held)
    (type-string model draft)
    (drain)
    (answer (last sent) @{"status" "rejected" "message" "no room"})
    model)
  (each [held draft more said]
    [["fix the tests" "/sta" "tus" "Could not fork: no room · “fix the tests” was not sent (↑ once the composer is empty)"]
     ["/rename Q2" "/th" "ink" "Could not fork: no room · /rename Q2 was not run (↑ once the composer is empty)"]
     ["fix the tests" "!gi" "t status" "Could not fork: no room · “fix the tests” was not sent (↑ once the composer is empty)"]]
    (def model (refused held draft))
    (check (= draft (composer-value model)) (string "untouched: " (composer-value model)))
    (check (= said (status-said model)) (status-said model))
    (type-string model more)
    (check (= (string draft more) (composer-value model)) (string "typed on: " (composer-value model)))
    (frame/update model @{:type :tick})
    (check (= said (get (composer/active-status model) :text)) "and still said")
    (check (= held (first (model :prompt-history))) (string/format "%j" (model :prompt-history))))
  # Plain words go on as they are, the prompt ahead of them; the caret is theirs.
  (def model (refused "fix the tests" "hello wor"))
  (type-string model "ld")
  (check (= "fix the tests\n\nhello world" (composer-value model)) (composer-value model))
  # A command line of this machine's is never joined to a prompt.
  (def model (refused "!git status" "hello wor"))
  (check (= "hello wor" (composer-value model)) (composer-value model))
  (check (= "!git status" (first (model :prompt-history))) "it is in the history")
  # A paste goes to the history whole, not as a marker nothing stands behind.
  (def [model sent answer drain] (waiting-shell))
  (enter-line model "/fork")
  (composer/attach-composer-paste model (string/join (seq [i :range [0 12]] (string "line " i)) "\n"))
  (press model :enter)
  (type-string model "/sta")
  (drain)
  (answer (last sent) @{"status" "rejected" "message" "no room"})
  (check (string/find "line 11" (first (model :prompt-history))) (first (model :prompt-history)))
  # A prompt the gateway refuses.
  (def [model sent answer drain] (waiting-shell))
  ((enter-line model "tell me more"))
  (def asked (find |(= "start_turn" ($ "type")) sent))
  (type-string model "/sta")
  (frame/update model @{:type :gateway-frame
                        :frame @{"payload" @{"type" "gateway_turn_command_result"
                                             "result" @{"command" "start_turn" "status" "rejected" "command_id" (asked "command_id")
                                                        "session_id" "s-ans" "code" "bad_request" "message" "no room"}}}})
  (check (= "/sta" (composer-value model)) (composer-value model))
  (check (= "Not sent: no room · “tell me more” was not sent (↑ once the composer is empty)" (status-said model)) (status-said model))
  # A line typed into a turn that failed before it took it.
  (def [model] (waiting-shell))
  (put model :turn-in-flight "t-2")
  (ig/ingest-pending-input-fact (model :state) "and kiwi" :prompt-id "c-t" :steer true)
  (type-string model "/sta")
  (frame/fold-event model @{"type" "turn.failed" "payload" @{} "metadata" @{"turn_id" "t-2" "occurred_at" "2026-12-11T00:00:00Z"}})
  (type-string model "tus")
  (check (= "/status" (composer-value model)) (composer-value model))
  (check (= "What you added as it ran was not sent: “and kiwi” is kept in history (↑ once the composer is empty)" (status-said model)) (status-said model)))

(deftest "/web: a gateway that is away or slow is said to be, never a cell that is off or not loaded"
  (def [model _ _ drain lane] (waiting-shell))
  # A port nobody listens on, and one that closes with no answer.
  (def server (net/server "127.0.0.1" "0" (fn [c] (try (net/close c) ([_] nil)))))
  (def [_ port] (net/localname server))
  (defn asked []
    (put lane :port port)
    (enter-line model "/web")
    # Windows takes two seconds to refuse a port: it is said to run till then.
    (wait-until (fn [] (drain) (not (index-of (status-said model) ["" "Running /web…"]))) 15)
    (check (= "Not connected: try again once reconnected" (status-said model)) (status-said model))
    (check (= "/web" (composer-value model)) "the line is there to send again")
    (frame/update model (msg/key "u" :mod msg/mod-ctrl))
    (put model :composer-status nil))
  (asked)
  (net/close server)
  (asked)
  # One that answers late: it runs, and is not asked twice; a 404 alone is the cell's.
  (def go (ev/chan 1))
  (def slow (net/server "127.0.0.1" "0"
                        (fn [c]
                          (net/read c 4096)
                          (ev/take go)
                          (net/write c "HTTP/1.1 404 Not Found\r\nConnection: close\r\n\r\n")
                          (net/close c))))
  (put lane :port ((net/localname slow) 1))
  (enter-line model "/web")
  (check (wait-until (fn [] (drain) (= "Running /web…" (status-said model))) 5) (status-said model))
  (ev/give go true)
  (check (wait-until (fn [] (drain) (not= "Running /web…" (status-said model))) 5) "answered")
  (check (string/has-prefix? "The web cell is " (status-said model)) (status-said model))
  (net/close slow))

(defn sheet-text "The open sheet's rows, as painted." [model]
  (frame/compose-frame model)
  (string/join (map text/strip-escapes (get-in (dialog/current model) [:layout 0] [])) "\n"))

(deftest "late: a change made on a sheet says it is under way until its answer, and made again meanwhile is not sent"
  (def cell {"name" "cron" "on" true "source" "shipped" "about" "jobs" "started" true})
  (def jobs {"jobs" [{"id" "j1" "state" "active" "name" "daily" "session" "s-1" "schedule" {"display" "daily"} "prompt" "p"}]})
  (each [opens route named says done]
    [[|(cells-sheet/open-cells-sheet $) "/api/gateway/cells" {"cells" [cell] "text" "cron is off"} "Turning cron off…" "cron is off"]
     [|(cell-panels/open-mcp-sheet $) "/api/mcp" {"text" "docs restarted" "servers" [{"name" "docs" "state" "ready"}]} "Restarting docs…" "MCP: docs restarted"]
     [|(cell-panels/open-cron-sheet $) "/api/cron/jobs" (merge jobs {"text" "fired j1"}) "Running j1…" "fired j1"]]
    (def [model held answer settle] (late-shell {"/api/gateway/cells" {"cells" [cell]} "/api/gateway/cells/hub" {"cells" []}
                                                 "/api/mcp" {"servers" [{"name" "docs" "state" "ready"}]} "/api/cron/jobs" jobs}))
    (opens model)
    (settle)
    (def s (dialog/current model))
    (press model :enter)
    (settle 0.3)
    (check (string/find says (sheet-text model)) (string says "\n" (sheet-text model)))
    # Past the time a line stays there, and past a key that says something else.
    (press model :up)
    (press model :down)
    (settle)
    (check (string/find says (sheet-text model)) (string says " stands after a key\n" (sheet-text model)))
    (press model :enter)
    (press model :enter)
    (settle)
    (check (= 1 (length held)) (string/format "once: %q" held))
    (check (string/find says (sheet-text model)) (sheet-text model))
    (answer (get-in held [0 "args" 1]) named)
    (check (string/find done (sheet-text model)) (sheet-text model))
    (check (not (string/find says (sheet-text model))) (sheet-text model))
    (press model :enter)
    (settle)
    (check (= 1 (length held)) "answered, the next one is sent")
    (settle 0.3)
    # Left while it is out, what came of it is said in the composer.
    (press model :escape)
    (check (nil? (dialog/current model)))
    (check (string/find "…" (status-said model)) (status-said model))
    (answer (get-in held [0 "args" 1]) named)
    (check (string/find done (status-said model)) (status-said model))))

(deftest "late: a pick with no answer in its time is not sent again until the gateway has answered it"
  (def [model held answer settle lane] (late-shell {"/api/gateway/cells" {"cells" [{"name" "cron" "on" true "source" "shipped"}]} "/api/gateway/cells/hub" {"cells" []}}))
  (def seconds gw/answer-seconds)
  (cells-sheet/open-cells-sheet model)
  (settle)
  (set gw/answer-seconds 0.1)
  (defer (set gw/answer-seconds seconds)
    (press model :enter)
    (settle 0.4)
    (check (string/find "still happen"
                        (sheet-text model)) (sheet-text model))
    (press model :enter)
    (settle)
    (check (= 1 (length held)) (string/format "%q" held))
    (check (string/find "sent twice" (sheet-text model)) (sheet-text model))
    (answer "/api/gateway/cells" {"cells" []})
    (settle)
    (press model :enter)
    (settle)
    (check (= 1 (length held)) "answered, it is sent")))

(deftest "late: Enter pressed again on Test backups while one test is out asks no backup again, from /models opened anew neither"
  (def routes (merge late-routes {"/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m1"} {"provider" "acme" "model" "m2"}] "triggers" []}}))
  (def [model held answer settle] (late-shell routes))
  (defn tests [] (filter |(= "/api/gateway/failover/test" (get-in $ ["args" 1])) held))
  (enter-line model "/models backup")
  (settle)
  (pick-row model [:backup :test])
  (settle 0.3)
  (check (string/find "Testing backups…" (painted-rows model)) (painted-rows model))
  (repeat 3 (press model :enter) (settle))
  (check (= 1 (length (tests))) (string/format "one test: %q" held))
  # A key pressed since takes its words down no more than its time does.
  (press model :up)
  (settle)
  (check (string/find "Testing backups…" (painted-rows model)) (painted-rows model))
  (press model :escape)
  (enter-line model "/models backup")
  (settle)
  (pick-row model [:backup :test])
  (settle)
  (check (= 1 (length (tests))) "nor from another /models")
  (check (string/find "Testing backups…" (painted-rows model)) (painted-rows model))
  (answer "/failover/test" {"results" [{"provider" "acme" "model" "m1" "ok" true "seconds" 1} {"provider" "acme" "model" "m2" "ok" true "seconds" 1}]})
  (check (string/find "2 of 2 backups answered" (painted-rows model)) (painted-rows model))
  (check (not (string/find "Testing backups…" (painted-rows model))) (painted-rows model))
  (pick-row model [:backup :test])
  (settle)
  (check (= 1 (length (tests))) "answered, another may be asked"))

(deftest "late: a change lost with the connection is still said, by name, after Reconnected, until the next key"
  (def cells {"/api/gateway/cells" {"cells" [{"name" "cron" "on" true "source" "shipped"}]} "/api/gateway/cells/hub" {"cells" []}
              "/api/gateway/config" {"sections" []}})
  (each [opens pick path words]
    [[|(settings-sheet/open-settings-sheet $ @{:theme |(models/open-models-picker $ :lands :default)}) ["acme" "m2"]
      "/api/gateway/model" "Default model not saved: the connection was lost"]
     [|(settings-sheet/open-settings-sheet $ @{:theme |(commands/open-effort-dialog $ :default true)}) "high"
      "/api/gateway/model" "Reasoning effort not saved: the connection was lost"]
     [|(cells-sheet/open-cells-sheet $) nil "/api/gateway/cells" "cron not turned off: the connection was lost"]]
    # The answer lost is folded with the news of the outage, or painted first.
    (each painted [true false]
      (def [model held answer settle lane] (late-shell (merge late-routes cells)))
      (opens model)
      (settle)
      (press model :enter)
      (settle)
      (when pick (pick-row model pick) (settle))
      (def s (dialog/current model))
      (check (dialog/sheet? s) "the sheet stands")
      (def [cmd] held)
      (check (= path (get-in cmd ["args" 1])) (string/format "%q" held))
      (answer path "the connection was lost before it answered" true)
      (when painted (check (string/find words (sheet-text model)) (sheet-text model)))
      (frame/update model @{:type :gateway-lost})
      (when painted (sheet-text model))
      (frame/update model @{:type :status :text "reconnecting to the organism (attempt 3)"})
      (sheet-text model)
      (frame/update model @{:type :gateway-reattached})
      (settle)
      (sheet-text model)
      # Three seconds and more after.
      (when-let [f (s :flash)] (put s :flash [(f 0) (f 1) (when (f 2) (- (f 2) 20))]))
      (frame/update model @{:type :tick})
      (check (string/find words (sheet-text model)) (string words "\n" (sheet-text model)))
      (press model :down)
      (check (not (string/find words (sheet-text model))) (sheet-text model))
      # An outage with nothing refused before it ends as it did.
      (frame/update model @{:type :gateway-lost})
      (check (string/find "Lost the connection" (sheet-text model)) (sheet-text model))
      (frame/update model @{:type :status :error-p true :text "the organism cannot be reached (31 s); still trying"})
      (sheet-text model)
      (frame/update model @{:type :gateway-reattached})
      (check (string/find "Reconnected" (sheet-text model)) (sheet-text model)))))

(deftest "late: a failure said on a list's key row is there until the next key, however long that takes"
  (def [model held answer settle] (late-shell (merge late-routes {"/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}] "triggers" []}})))
  (enter-line model "/models backup")
  (settle)
  (pick-row model [:backup :test])
  (settle)
  (answer "/failover/test" "no provider named acme is configured" true)
  (def words "Couldn't test backups: no provider named acme is configured")
  (put (model :composer-status) :born (- (os/clock :monotonic) 60))
  (frame/update model @{:type :tick})
  (check (string/find words (painted-rows model)) (painted-rows model))
  (press model :up)
  (check (not (string/find words (painted-rows model))) (painted-rows model)))

(deftest "late: a generation restored and a sign-out say they are under way, and name what was not done when the answer is lost"
  (def file (paths/home "generations.jsonl"))
  (defer (os/rm file)
    (spit file (string `{"n":57,"at":"2026-01-01T00:00:00Z","version":"0.9.0","heads":{},"reason":"cron added"}` "\n"
                       `{"n":58,"at":"2026-01-02T00:00:00Z","version":"0.9.0","heads":{},"reason":"web added"}` "\n"))
    (each [opens op words done lost]
      [[|(do (cells-sheet/open-generations-sheet $) (press $ :down) (press $ :enter) (pick-row $ true))
        "rollback" "Restoring generation 57…" "Rolled back to 57" "Generation 57 not restored: the connection was lost before it answered"]
       [|(do (account-login/open-logout $) nil)
        "account-logout" "Signing out…" "Signed out" "Not signed out: the connection was lost before it answered"]]
      (each refused [false true]
        (def [model held answer settle] (late-shell {"/api/gateway/account" {"signed_in" true}}))
        (defn go [] (opens model) (settle) (when (= op "account-logout") (pick-row model true) (settle)))
        (go)
        (settle 0.35)
        (check (nil? (dialog/current model)) "its dialogs are gone")
        (check (= words (status-said model)) (status-said model))
        (go)
        (check (= 1 (length held)) (string/format "once: %q" held))
        (check (= words (status-said model)) (status-said model))
        (if refused (answer op "the connection was lost before it answered" true) (answer op done))
        (check (= (if refused lost done) (status-said model)) (status-said model))))))

(deftest "late: Enter on /status says it reads until the facts land, over the old ones, and asks once however often it is pressed"
  (def report {"version" "9.9" "profile" "work" "pid" 7 "turns" 0 "tasks" 3 "cells" "cron 2.0.0 peripheral LOADED"})
  (def [model held answer settle] (late-shell {"/api/gateway/usage?range=today" {"range" "today" "totals" {}}}))
  (enter-line model "/status")
  (settle)
  (answer "organism_report" report)
  (answer "/health" [])
  (check (not (string/find "Reading…" (painted-rows model))) (painted-rows model))
  (repeat 3 (press model :enter) (settle 0.3))
  (def screen (painted-rows model))
  (check (string/find "Reading…" screen) screen)
  (check (string/find "9.9" screen) "the facts read before stay under it")
  (check (= 1 (length held)) (string/format "once: %q" held))
  (answer "organism_report" (merge report {"version" "10.0"}))
  (check (string/find "Reading…" (painted-rows model)) "the report is in, the health is not")
  (answer "/health" [])
  (def screen (painted-rows model))
  (check (string/find "10.0" screen) screen)
  (check (not (string/find "Reading…" screen)) screen)
  # A read left goes with its panel.
  (press model :enter)
  (settle 0.3)
  (press model :escape)
  (check (= "" (status-said model)) (status-said model))
  (check (not (string/find "Reading…" (painted-rows model))) (painted-rows model)))

(deftest "waiting: a move picked in /tree says it is under way, and no second move is made before its answer"
  (def pick {:turn-id "t1" :kind "user_message"})
  (defn moves [sent] (filter |(= "navigate_checkpoint" ($ "type")) sent))
  (defn go [model]
    (tree/open-checkpoint-dialog model pick
                                 (fn [move restore] (tree/navigate model {"type" "navigate_checkpoint" "target_turn_id" "t1" "boundary" "turn" "restore_files" false})))
    (press model :enter)
    (check (nil? (dialog/current model)) "its dialog closes"))
  (def [model sent answer drain] (waiting-shell))
  (go model)
  (drain 0.3)
  (check (= "Moving to that turn…" (status-said model)) (status-said model))
  (go model)
  (enter-line model "/undo")
  (drain)
  (check (= 1 (length (moves sent))) (string/format "one move: %q" sent))
  (check (string/find "still under way: send /undo again" (status-said model)) (status-said model))
  (check (= "/undo" (string/trim (composer-value model))) "its line is kept")
  (editor/reset (model :editor))
  (answer (first (moves sent)) @{"response" @{"turn_id" "t1"}})
  (check (string/has-prefix? "Moved to that turn" (status-said model)) (status-said model))
  (check (empty? (model :work-notes)))
  (enter-line model "/undo")
  (drain)
  (check (= 2 (length (moves sent))) "answered, /undo is sent")
  (def [model sent answer drain] (waiting-shell))
  (go model)
  (drain)
  (answer (first (moves sent)) @{"status" "rejected" "code" "connection_lost" "message" "the connection was lost before it answered"})
  (check (= "Not moved: the connection was lost before it answered" (status-said model)) (status-said model)))

(deftest "gateway setup: a step at work says what it does, and for how long"
  (def [model held answer settle] (late-shell {}))
  (enter-line model "/gateway setup discord")
  (settle)
  (check (string/find "Reading the channels…" (painted-rows model)) (painted-rows model))
  (put ((dialog/current model) :setup) :doing ["Reading the channels…" (- (os/clock :monotonic) 12.2)])
  (settle)
  (check (string/find "Reading the channels… 12s" (painted-rows model)) (painted-rows model))
  (press model :escape)
  (def [model held answer settle lane give] (setup-shell))
  (check (string/find "Turning on Discord…" (painted-rows model)) (painted-rows model))
  (give)
  (type-string model "made-up")
  (press model :enter)
  (settle)
  (check (string/find "Saving…" (painted-rows model)) (painted-rows model))
  (check (not (string/find "made-up" (painted-rows model))) "the token is not shown"))

(import /nodecode/tui/sheet)

(import /nodecode/config)

(deftest "connect: a key saved from Settings comes back to Settings, on the Providers row, its count new"
  (def checked models/key-check)
  (write-config home {"providers" {"keyed-one" {"sdk" "openai" "base_url" "https://keyed.invalid/v1"}}})
  (config/invalidate)
  (set models/key-check (fn [name spec key] [:ok]))
  (defer (do (set models/key-check checked) (write-config home {}) (config/invalidate) (os/rm (paths/auth-path)))
    (def [model _ _ drain] (waiting-shell))
    (settings-sheet/open-settings-sheet model {:connect (fn [model] (models/open-connect-dialog model nil))})
    (def st (dialog/current model))
    (put st :sel (find-index |(= "Providers" ($ :label)) (st :items)))
    (check (not (string/find "connected" (get-in (sheet/list-sheet-chosen st) [:badge 0]))) (string/format "%q" ((sheet/list-sheet-chosen st) :badge)))
    (press model :enter)
    (pick-row model "keyed-one")
    (type-string model "sk-good-key")
    (press model :enter)
    # The provider's answer comes off the loop: no key press closes the list.
    (drain 0.05)
    (def back (dialog/current model))
    (check (and back (dialog/sheet? back) (= "Settings" (back :title))) (painted-rows model))
    (when (and back (dialog/sheet? back))
      (def r (sheet/list-sheet-chosen back))
      (check (and (= "Providers" (r :label)) (string/has-prefix? "1 connected" (get-in r [:badge 0]))) (string/format "%q" [(r :label) (r :badge)])))
    (check (string/find "keyed-one: key saved" (painted-rows model)) (painted-rows model))
    (check (not (string/find "sk-good-key" (painted-rows model))))))

(deftest "/rename back to the name in use, an earlier rename not answered yet, is sent too and is the name it ends on"
  (def [model held answer settle] (late-shell {}))
  (put model :session-title "Good name")
  (def path "/api/gateway/sessions/s-ans/title")
  (defn titles [] (map |(get-in $ ["args" 2 "title"]) held))
  (enter-line model "/rename Wrong")
  (enter-line model "/rename Good name")
  (settle)
  (check (deep= @["Wrong" "Good name"] (titles)) (string/format "both are sent, in order: %q" (titles)))
  (answer path {"title" "Wrong"})
  (check (= "Wrong" (model :session-title)))
  (answer path {"title" "Good name"})
  (check (= "Good name" (model :session-title)) (model :session-title))
  (check (= "Named: Good name" (status-said model)) (status-said model))
  # All answered, a refusal too: the name in use is one it goes by already.
  (enter-line model "/rename Wrong")
  (settle)
  (answer path "no room for it" true)
  (enter-line model "/rename")
  (press model :escape)
  (dialog/set-dialog model nil)
  (editor/reset (model :editor))
  (enter-line model "/rename Good name")
  (settle)
  (check (empty? held) (string/format "%q" (titles)))
  (check (= "Already named “Good name”" (status-said model)) (status-said model)))

(finish)
