# test-checkpoint.janet -- turn checkpoints: the turn tree and its head,
# workspace captures at each boundary, undo/redo/rewind restoring files and
# the conversation, foreign-write conflicts, retraction, forks composed by
# anchor, the tree listing and its HTTP routes, navigate_checkpoint over the
# gateway, and all of it across a restart of the organism.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/context)
(import /nodecode/checkpoint)
(import /nodecode/protobuf)
(import /nodecode/snapshot)
(import /nodecode/gateway)
(import /nodecode/client)
(import /nodecode/registry)
(import /nodecode/tui/tree)
(import /test/mock)

(def home (scratch-home "checkpoint"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(config/invalidate)
(def store-path (util/path-join home "history.jsonl"))
(put organism/state :store (store/open store-path))
(defn st [] (organism/store))

(var ws-count 0)
(defn workspace []
  (def d (util/path-join home (string "ws" (++ ws-count))))
  (util/mkdirp d)
  d)

(defn events-of [sid type]
  (filter |(= type ($ "type")) (store/session-events (st) sid)))

(defn captures-of [sid] (map |($ "payload") (events-of sid "session.workspace_captured")))

(defn writes
  "A scripted round: one eval writing each [path text] pair, then an answer."
  [answer & pairs]
  (def form (string/join (map (fn [[p t]] (string/format "(write-file %j %j)" p t)) pairs) " "))
  (array/push (m :script) {:tools [{:name "eval" :input {"form" form}}]})
  (array/push (m :script) {:text answer}))

(defn ask [sid text]
  (def r (turn/submit sid (turn/content-of text)))
  (def end (turn/await-turn sid (r :turn_id) 20))
  (check (= "turn.completed" (get end "type")) (string text " completes"))
  (r :turn_id))

(defn file [ws name] (util/slurp-or (util/path-join ws name)))

(defn user-texts
  "The user prompts the model would see for SID, in order."
  [sid]
  (seq [msg :in (context/messages (st) sid) :when (= "user" (msg "role"))
        b :in (msg "content") :when (= "text" (b "type"))
        :unless (string/has-prefix? (b "text") "<harness")]
    (b "text")))

# ------------------------------------------------------------- boundaries

(var sid nil)
(var ws nil)
(var t1 nil)
(var t2 nil)

(deftest "a turn records checkpoints at its prompt and at each tool result"
  (set ws (workspace))
  (set sid (turn/new-session :cwd ws))
  (spit (util/path-join ws "keep.txt") "kept")
  (writes "wrote a" ["a.txt" "one"])
  (set t1 (ask sid "write a"))
  (def started (first (events-of sid "turn.started")))
  (check (= 2 (started "schema_version")) "turn.started is schema version 2")
  (check (nil? (get-in started ["payload" "parent-turn-id"])) "the first turn has no parent")
  (def caps (captures-of sid))
  (check (= 2 (length caps)) "a user_message and a tool_result capture")
  (def [u r] caps)
  (check (= "user_message" (u "boundary-kind")))
  (check (= t1 (u "turn-id")) "the capture names its turn in the payload")
  (check (string/has-prefix? "checkpoint-" (u "checkpoint-id")))
  (check (snapshot/tree-sha? (u "tree-sha")) "the prompt's tree is captured")
  (check (= "tool_result" (r "boundary-kind")))
  (check (string? (r "tool-call-id")))
  (check (= (u "tree-sha") (r "pre-tree-sha")) "the bracket opened on the prompt's tree")
  (check (not= (r "pre-tree-sha") (r "tree-sha")) "and closed on the written one")
  (check (nil? ((first (events-of sid "session.workspace_captured")) "turn_id")) "the envelope carries no turn")
  (def result (first (events-of sid "turn.tool_result")))
  (def diff (get-in result ["payload" "metadata" "workspace_diff" "files"]))
  (check (= "a.txt" (get-in diff [0 "path"])) "the tool result carries the workspace diff")
  (check (= 1 (get-in diff [0 "added"])))
  (check (string/find "+one" (get-in diff [0 "patch"])) "with its patch")
  (check (util/dir? (util/path-join home "snapshots")) "the shadow store lives in the home")
  (check (not (util/exists? (util/path-join ws ".git"))) "the workspace gets no repository"))

(deftest "a call that changed nothing writes no tool_result capture"
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(+ 1 2)"}}]})
  (array/push (m :script) {:text "three"})
  (def before (length (captures-of sid)))
  (def t (ask sid "add"))
  (def mine (filter |(= t ($ "turn-id")) (captures-of sid)))
  (check (= 1 (length mine)) "only the prompt's capture")
  (check (= "user_message" (get-in mine [0 "boundary-kind"])))
  (check (= (+ 1 before) (length (captures-of sid))))
  # Take it back so the rest of the file reads two turns.
  (def r (turn/navigate sid @{"direction" "undo"}))
  (check (= "accepted" (r :status)) "undo of a read-only turn"))

(deftest "turns chain by parent and the listing numbers them"
  (writes "wrote b" ["a.txt" "two"] ["b.txt" "bee"])
  (set t2 (ask sid "change a, add b"))
  (def started (last (events-of sid "turn.started")))
  (check (= t1 (get-in started ["payload" "parent-turn-id"])) "the second turn's parent is the first")
  (check (= t2 (checkpoint/head-turn-id (st) sid)))
  (def rows (filter |(get-in $ [:on-head-chain]) (checkpoint/session-checkpoints (st) sid)))
  (def users (filter |(= "user_message" ($ :kind)) rows))
  (check (deep= @[1 2] (map |($ :turn-number) users)) "asks on the chain are numbered")
  (check ((last users) :is-head))
  (check (= "completed" ((last users) :ending)))
  (check (empty? ((last users) :steers)))
  (def tools (filter |(= "tool_result" ($ :kind)) rows))
  (check (= 2 (length tools)))
  (check (string/find "write-file" ((last tools) :tool-command)) "a tool row reads its command")
  (check (all |($ :checkpoint-id) tools) "each row names its checkpoint"))

(deftest "a call's resolved string keeps its quotes"
  (def args (json/encode {"code" `(write-file ($ "s1") ($ "s2"))` "strings" {"s1" "a.txt" "s2" "hel\"lo"}}))
  (check (= `(write-file "a.txt" "hel\"lo")` (checkpoint/tool-command-string args))
         "the tree row reads the string as the call wrote it, as /changes does"))

# ------------------------------------------------------------ undo / redo

(deftest "a turn a background exit woke is known as one"
  (def w (turn/new-session :cwd ws))
  (store/append (st) w "turn.input_committed" {"message" "[eval 1 exited: exited]" "kind" "wake"} :turn-id "tw")
  (store/append (st) w "turn.input_committed" {"message" "hello"} :turn-id "tp")
  (check (checkpoint/turn-woken? (st) w "tw"))
  (check (not (checkpoint/turn-woken? (st) w "tp")) "a prompt's turn is not"))

(deftest "a turn's steers are known with its prompt"
  (def w (turn/new-session :cwd ws))
  (store/append (st) w "turn.input_committed" {"message" "Run sleep 3 then say done" "disposition" "started"} :turn-id "ts")
  (store/append (st) w "turn.input_committed" {"message" "then also say grape" "disposition" "steered" "kind" "steer"} :turn-id "ts")
  (store/append (st) w "turn.input_committed" {"message" "[eval 1 exited: exited]" "disposition" "steered" "kind" "wake"} :turn-id "ts")
  (store/append (st) w "turn.input_committed" {"message" "elsewhere" "disposition" "steered" "kind" "steer"} :turn-id "tx")
  (check (deep= @["then also say grape"] (checkpoint/turn-steers (st) w "ts")) "the steer, not the wake or another turn's")
  (check (empty? (checkpoint/turn-steers (st) w "none")) "a turn with none")
  # Undone, the turn gives back both.
  (def u (turn/new-session :cwd (workspace)))
  (array/push (m :script) {:text "ok"})
  (def t (ask u "Run sleep 3 then say done"))
  (store/append (st) u "turn.input_committed" {"message" "then also say grape" "disposition" "steered" "kind" "steer"} :turn-id t)
  (def r (turn/navigate u @{"direction" "undo"}))
  (check (= "Run sleep 3 then say done" ((r :response) "undone_prompt")))
  (check (deep= @["then also say grape"] ((r :response) "undone_steers")) (string/format "%j" (r :response))))

(deftest "the listing carries a turn's steers and its prompt's other lines"
  (def w (turn/new-session :cwd (workspace)))
  (store/append (st) w "turn.started" {"input" "Run sleep 3 then say done\n/redo"} :turn-id "tl")
  (store/append (st) w "turn.input_committed" {"message" "Run sleep 3 then say done\n/redo" "disposition" "started"} :turn-id "tl")
  (store/append (st) w "turn.input_committed" {"message" "then also say grape" "disposition" "steered" "kind" "steer"} :turn-id "tl")
  (store/append (st) w "turn.input_committed" {"message" "[eval 1 exited: exited]" "disposition" "steered" "kind" "wake"} :turn-id "tl")
  (store/append (st) w "turn.completed" {} :turn-id "tl")
  (def row (find |(= "user_message" ($ "kind")) ((checkpoint/listing-json (st) w gateway/shown-name) "checkpoints")))
  (check (deep= @["then also say grape"] (row "steers")) (string/format "the steer, not the wake: %j" (row "steers")))
  (check (= "Run sleep 3 then say done" (row "prompt")) "the first line")
  (check (= "/redo" (row "prompt_rest")) (string/format "the rest: %j" (row "prompt_rest"))))

(deftest "undo rewinds the conversation and restores the files"
  (def r (turn/navigate sid @{"direction" "undo"}))
  (check (= "accepted" (r :status)))
  (check (= t1 ((r :response) "turn_id")) "the head is back on the first turn")
  (check (= "restored" ((r :response) "workspace")))
  (check (= 0 ((r :response) "conflicts")))
  (check (= 1 ((r :response) "restored")) "a.txt is counted as put back")
  (check (= 1 ((r :response) "removed")) "b.txt is counted as removed")
  (check (= "change a, add b" ((r :response) "undone_prompt")) "the undone prompt comes back")
  (check (= "one" (file ws "a.txt")) "a.txt is as the first turn left it")
  (check (nil? (file ws "b.txt")) "b.txt, which the undone turn made, is gone")
  (check (= "kept" (file ws "keep.txt")) "untouched files stay")
  (check (= t1 (checkpoint/head-turn-id (st) sid)))
  (def moved (last (events-of sid "session.head_moved")))
  (check (= "rewind" (get-in moved ["payload" "reason"])))
  (check (= "user_message" (get-in moved ["payload" "boundary-kind"])))
  (check (= t2 (get-in moved ["payload" "previous-turn-id"])))
  (check (= t1 (get-in moved ["payload" "target-turn-id"])))
  (check (= "preimage" ((last (captures-of sid)) "boundary-kind")) "the abandoned state is captured on its head")
  (check (deep= @["write a"] (user-texts sid)) "the model no longer sees the undone turn"))

(deftest "redo returns to the abandoned branch, files and all"
  (check (= t2 (checkpoint/redo-origin (st) sid)) "the redo cursor names the abandoned head")
  (def r (turn/navigate sid @{"direction" "redo"}))
  (check (= "accepted" (r :status)))
  (check (= t2 ((r :response) "turn_id")))
  (check (= "two" (file ws "a.txt")))
  (check (= "bee" (file ws "b.txt")))
  (check (deep= @["write a" "change a, add b"] (user-texts sid)))
  (check (= "redo" (get-in (last (events-of sid "session.head_moved")) ["payload" "reason"])))
  (check (nil? (checkpoint/redo-origin (st) sid)) "nothing more to redo")
  (def again (turn/navigate sid @{"direction" "redo"}))
  (check (= ["rejected" "noop" "nothing to redo: no rewind to return to"] [(again :status) (again :code) (again :message)]) (string (again :message))))

(deftest "a name written from a turn's prompt goes with that turn, and a /redo brings it back"
  (def w (turn/new-session :cwd ws))
  (defn title [] (get (store/session (st) w) "title"))
  (array/push (m :script) {:text "ok"})
  (ask w "count to three please")
  (def named (title))
  (check (string? named) "the first prompt names it")
  (check (= "accepted" ((turn/navigate w @{"direction" "undo"}) :status)))
  (check (nil? (title)) (string "the turn rewound, its name goes: " (title)))
  (turn/navigate w @{"direction" "redo"})
  (check (= named (title)) (string "and comes back with it: " (title)))
  (turn/set-session-title w "Mine")
  (turn/navigate w @{"direction" "undo"})
  (check (= "Mine" (title)) "a name the operator gave stays"))

(deftest "redo after redo climbs back through every rewind"
  (def w (workspace))
  (def s (turn/new-session :cwd w))
  (array/push (m :script) {:text "a"}) (def a (ask s "first"))
  (array/push (m :script) {:text "b"}) (def b (ask s "second"))
  (array/push (m :script) {:text "c"}) (def c (ask s "third"))
  (check (= "accepted" ((turn/navigate s @{"direction" "undo"}) :status)))
  (check (= "accepted" ((turn/navigate s @{"direction" "undo"}) :status)))
  (check (= a (checkpoint/head-turn-id (st) s)) "two rewinds back")
  (check (= b (((turn/navigate s @{"direction" "redo"}) :response) "turn_id")) "the first redo")
  (check (= c (((turn/navigate s @{"direction" "redo"}) :response) "turn_id")) "the second goes on")
  (check (= "noop" ((turn/navigate s @{"direction" "redo"}) :code)) "then nothing more"))

(deftest "a move onto another branch leaves no redo, and a redo asked then says where the turns left are"
  (def w (workspace))
  (def s (turn/new-session :cwd w))
  (array/push (m :script) {:text "a"}) (def a (ask s "first"))
  (array/push (m :script) {:text "b"}) (def b (ask s "second"))
  (turn/navigate s @{"direction" "undo"})
  (turn/navigate s @{"direction" "undo"})
  (def none (turn/navigate s @{"direction" "undo"}))
  (check (= "nothing to undo: the session is at its start" (none :message)) (string (none :message)))
  (def on (turn/navigate s @{"target_turn_id" a "boundary" "turn" "restore_files" false}))
  (check (= 1 ((on :response) "redone_turns")) (string/format "a move forward counts what it put back: %j" (on :response)))
  (check (= true ((on :response) "redo_available")) "with an older rewind still ahead")
  (turn/navigate s @{"direction" "undo"})
  (array/push (m :script) {:text "c"}) (ask s "other")
  (def over (turn/navigate s @{"target_turn_id" b "boundary" "user_message" "restore_files" false}))
  (check (= 2 ((over :response) "undone_turns")) (string/format "a move across counts as leaving turns: %j" (over :response)))
  (check (nil? ((over :response) "redo_available")) "with no redo to them")
  (def refused (turn/navigate s @{"direction" "redo"}))
  (check (= ["rejected" "noop" "nothing to redo: the turns you left are on another branch · /tree lists every turn"]
            [(refused :status) (refused :code) (refused :message)])
         (string/format "%j" (refused :message))))

(deftest "a Continue back along the chain offers /redo, and the redo counts the turns it put back"
  (def w (workspace))
  (def s (turn/new-session :cwd w))
  (array/push (m :script) {:text "a"}) (def a (ask s "first"))
  (array/push (m :script) {:text "b"}) (def b (ask s "second"))
  (array/push (m :script) {:text "c"}) (def c (ask s "third"))
  (def go (turn/navigate s @{"target_turn_id" a "boundary" "turn" "restore_files" false}))
  (check (= true ((go :response) "redo_available")) (string/format "the way back is offered: %j" (go :response)))
  (def back (turn/navigate s @{"direction" "redo"}))
  (check (= c ((back :response) "turn_id")))
  (check (= 2 ((back :response) "redone_turns")) (string/format "two turns came back: %j" (back :response)))
  (check (nil? ((back :response) "redo_available")) "and nothing more to redo"))

(deftest "a rewind counts the turns it left: one for an undo, the whole chain for a rewind to the first prompt"
  (def w (workspace))
  (def s (turn/new-session :cwd w))
  (array/push (m :script) {:text "a"}) (def a (ask s "first"))
  (array/push (m :script) {:text "b"}) (ask s "second")
  (array/push (m :script) {:text "c"}) (ask s "third")
  (def one (turn/navigate s @{"direction" "undo"}))
  (check (= 1 ((one :response) "undone_turns")) (string/format "an undo leaves one turn: %j" (one :response)))
  (turn/navigate s @{"direction" "redo"})
  (def all (turn/navigate s @{"target_turn_id" a "boundary" "user_message"}))
  (check (= "" ((all :response) "turn_id")) "back at the start")
  (check (= 3 ((all :response) "undone_turns")) (string/format "a rewind to the first prompt leaves three: %j" (all :response))))

(deftest "redo of a session's first turn puts its edit back"
  (def w (workspace))
  (spit (util/path-join w "calc.py") "def add(a, b):\n    return a + b\n")
  (def s (turn/new-session :cwd w))
  (writes "documented" ["calc.py" "def add(a, b):\n    \"\"\"Add.\"\"\"\n    return a + b\n"])
  (def a (ask s "document add"))
  (check (string/find "Add." (file w "calc.py")) "the turn wrote the edit")
  (def undo (turn/navigate s @{"direction" "undo"}))
  (check (= "accepted" (undo :status)))
  (check (nil? (checkpoint/head-turn-id (st) s)) "back before the first turn")
  (check (= "def add(a, b):\n    return a + b\n" (file w "calc.py")) "the undo put the file back")
  (def redo (turn/navigate s @{"direction" "redo"}))
  (check (= a ((redo :response) "turn_id")) "the redo returns to the turn")
  (check (= 0 ((redo :response) "conflicts")) "the file the undo wrote is no conflict")
  (check (string/find "Add." (file w "calc.py")) "and the edit is back on disk"))

(deftest "a rewind leaves alone the files written between turns, and redo puts back what it removed"
  # The /export shape: a file the user writes into the folder between two
  # turns is in the next prompt's capture but in no call's bracket.  The
  # rewind before the first turn (the /tree move) must neither delete it nor
  # advertise it, and redo must put back what the rewind did remove.
  (def w (workspace))
  (def s (turn/new-session :cwd w))
  (array/push (m :script) {:text "hello"})
  (def a (ask s "say hello"))
  (spit (util/path-join w "plain-ascii-name.md") "exported")
  (spit (util/path-join w "plain-ascii-name-2.md") "exported too")
  (writes "wrote c" ["c.txt" "sea"])
  (def b (ask s "write c"))
  (def first-prompt (find |(and (= a ($ "turn-id")) (= "user_message" ($ "boundary-kind"))) (captures-of s)))
  (def [files known] (checkpoint/checkpoint-changed-files (st) s (first-prompt "checkpoint-id")))
  (check known)
  (check (deep= @["c.txt"] files) (string/format "only the call's write is advertised: %j" files))
  (def r (turn/navigate s @{"target_turn_id" a "boundary" "user_message"}))
  (check (= "accepted" (r :status)))
  (check (nil? (checkpoint/head-turn-id (st) s)) "back before the first turn")
  (check (= 1 ((r :response) "removed")) (string/format "only c.txt is removed: %j" (r :response)))
  (check (= 0 ((r :response) "conflicts")) "the two exports are left alone, and no conflict: the rewind never had a claim on them")
  (check (nil? (file w "c.txt")) "the call's file is gone")
  (check (= "exported" (file w "plain-ascii-name.md")) "the export stays")
  (check (= "exported too" (file w "plain-ascii-name-2.md")) "the second export stays")
  (def redo (turn/navigate s @{"direction" "redo"}))
  (check (= b ((redo :response) "turn_id")))
  (check (= 0 ((redo :response) "conflicts")) (string/format "nothing left alone on redo: %j" (redo :response)))
  (check (= "sea" (file w "c.txt")) "redo puts the call's file back")
  (check (= "exported" (file w "plain-ascii-name.md")))
  # Plain undo of the turn: the export written after its prompt is no call's.
  (spit (util/path-join w "late.md") "exported late")
  (def undo (turn/navigate s @{"direction" "undo"}))
  (check (= "accepted" (undo :status)))
  (check (nil? (file w "c.txt")) "undo takes the call's file back")
  (check (= "exported late" (file w "late.md")) "the late export stays")
  (check (= "exported" (file w "plain-ascii-name.md"))))

(deftest "redo after a rewind to before the first turn puts back that turn's own writes"
  (def w (workspace))
  (def s (turn/new-session :cwd w))
  (writes "wrote d" ["d.txt" "dee"])
  (def a (ask s "write d"))
  (writes "wrote e" ["e.txt" "eee"])
  (def b (ask s "write e"))
  (def r (turn/navigate s @{"target_turn_id" a "boundary" "user_message"}))
  (check (= 2 ((r :response) "removed")) (string/format "both writes removed: %j" (r :response)))
  (check (and (nil? (file w "d.txt")) (nil? (file w "e.txt"))))
  (def redo (turn/navigate s @{"direction" "redo"}))
  (check (= b ((redo :response) "turn_id")))
  (check (= 0 ((redo :response) "conflicts")) (string/format "redo: %j" (redo :response)))
  (check (= "dee" (file w "d.txt")) "the first turn's write is back")
  (check (= "eee" (file w "e.txt")) "the second turn's write is back"))

(deftest "a navigation refuses bad requests"
  (check (= "unknown_turn" ((turn/navigate sid @{"target_turn_id" "t-nope"}) :code)))
  (check (= "invalid_request" ((turn/navigate sid @{"target_turn_id" t1 "boundary" "x"}) :code)))
  (check (= "invalid_request" ((turn/navigate sid @{"direction" "sideways"}) :code)))
  (check (= "noop" ((turn/navigate sid @{"target_turn_id" t2}) :code)) "the head is already there"))

(deftest "a rewind refuses to clobber a file someone else wrote"
  (spit (util/path-join ws "b.txt") "edited by hand")
  (def r (turn/navigate sid @{"target_turn_id" t2 "boundary" "user_message"}))
  (check (= "accepted" (r :status)))
  (check (= 1 ((r :response) "conflicts")) "one conflict reported")
  (check (= "edited by hand" (file ws "b.txt")) "the foreign write stays")
  (check (= "one" (file ws "a.txt")) "the session's own write is restored")
  # Back to the second turn; the hand edit is still nobody's to undo.
  (turn/navigate sid @{"direction" "redo"})
  (check (= t2 (checkpoint/head-turn-id (st) sid)))
  (check (= "two" (file ws "a.txt")))
  (spit (util/path-join ws "b.txt") "bee"))

(deftest "a conversation-only rewind leaves the files"
  (def r (turn/navigate sid @{"target_turn_id" t2 "boundary" "user_message" "restore_files" false}))
  (check (= "accepted" (r :status)))
  (check (= "skipped" ((r :response) "workspace")))
  (check (= "two" (file ws "a.txt")) "files untouched")
  (check (= "bee" (file ws "b.txt")))
  (check (= t1 (checkpoint/head-turn-id (st) sid)))
  (turn/navigate sid @{"target_turn_id" t2 "boundary" "turn" "restore_files" false}))

(deftest "a prompt after a rewind starts a branch"
  (turn/navigate sid @{"direction" "undo"})
  (check (= "one" (file ws "a.txt")))
  (writes "wrote c" ["c.txt" "sea"])
  (def t3 (ask sid "add c instead"))
  (check (= t1 (get-in (last (events-of sid "turn.started")) ["payload" "parent-turn-id"])) "the branch hangs off the first turn")
  (check (deep= @["write a" "add c instead"] (user-texts sid)))
  (def all-rows (checkpoint/session-checkpoints (st) sid))
  (def off (find |(and (= t2 ($ :turn-id)) (= "user_message" ($ :kind))) all-rows))
  (check (not (off :on-head-chain)) "the abandoned branch is listed, off the chain")
  (def ordered (filter |(= "user_message" ($ :kind)) (checkpoint/tree-order all-rows)))
  (def t2-row (find |(= t2 ($ :turn-id)) ordered))
  (def t3-row (find |(= t3 ($ :turn-id)) ordered))
  # The first turn's children: the undone "add" (oldest, the trunk), t2, t3.
  (check (and (= 1 (t2-row :depth)) (t2-row :fork)) "a later child is a line of its own")
  (check (and (= 1 (t3-row :depth)) (t3-row :fork)))
  (check (= 0 ((find |(= "add" ($ :prompt)) ordered) :depth)) "the oldest child continues the trunk")
  (check (< (index-of t2-row ordered) (index-of t3-row ordered)) "branches in the order they were taken")
  # Back onto the second turn: continue from it.
  (def r (turn/navigate sid @{"target_turn_id" t2 "boundary" "turn"}))
  (check (= "accepted" (r :status)))
  (check (= "two" (file ws "a.txt")))
  (check (nil? (file ws "c.txt")) "the branch's file leaves with it")
  (check (= "bee" (file ws "b.txt")) "and the second turn's comes back"))

# ----------------------------------------------------------- tree order

(deftest "tree order lays later branches under their parent"
  (def rows (map (fn [[id parent pos]] @{:kind "user_message" :turn-id id :parent-turn-id parent :log-position pos})
                 [["yo" nil 1] ["yo1" "yo" 2] ["yo2" "yo1" 3] ["hola" "yo1" 4] ["que" "hola" 5] ["x" "hola" 6]]))
  (def out (checkpoint/tree-order rows))
  (check (deep= @["yo" "yo1" "hola" "x" "que" "yo2"] (map |($ :turn-id) out)) "yo, yo1, [hola, [x], que], yo2")
  (def by (tabseq [r :in out] (r :turn-id) r))
  (check (= 1 ((by "hola") :depth)))
  (check ((by "hola") :fork))
  (check (= 2 ((by "x") :depth)))
  (check (= 1 ((by "que") :depth)))
  (check (= 0 ((by "yo2") :depth))))

# -------------------------------------------------------------- retract

(deftest "a cancel that asks for retraction takes an empty turn back"
  (def head (checkpoint/head-turn-id (st) sid))
  (array/push (m :script) {:text (string/repeat "slow " 200) :chunk-delay 0.05})
  (def r (turn/submit sid (turn/content-of "never mind")))
  (wait-until |(turn/running-turn sid))
  (ev/sleep 0.1)
  (turn/cancel sid (r :turn_id) :retract true)
  (def end (turn/await-turn sid (r :turn_id) 10))
  (check (= "turn.cancelled" (end "type")))
  (check (wait-until |(= head (checkpoint/head-turn-id (st) sid)) 5) "the head is back where it was")
  (check (= "retract" (get-in (last (events-of sid "session.head_moved")) ["payload" "reason"])))
  (check (nil? (checkpoint/redo-origin (st) sid)) "a retraction offers no redo"))

# ------------------------------------------------------------- forks

(deftest "a fork composes its parent's chain through its anchor"
  (def pws (workspace))
  (def parent (turn/new-session :cwd pws))
  (array/push (m :script) {:text "p1"})
  (def p1 (ask parent "parent one"))
  (array/push (m :script) {:text "p2"})
  (def p2 (ask parent "parent two"))
  (def child (turn/new-session :cwd pws :parent parent :kind "fork"
                               :fork-cursor (store/cursor (st)) :anchor-turn-id p2))
  (check (= p2 (checkpoint/head-turn-id (st) child)) "a fork starts at its anchor")
  (check (deep= @["parent one" "parent two"] (user-texts child)))
  (turn/navigate parent @{"target_turn_id" p2 "boundary" "user_message"})
  (check (deep= @["parent one"] (user-texts parent)) "the parent rewound")
  (check (deep= @["parent one" "parent two"] (user-texts child)) "the fork is unchanged")
  (array/push (m :script) {:text "c1"})
  (def c1 (ask child "child one"))
  (check (= p2 ((checkpoint/composed-parents (st) child) c1)) "the fork's first turn hangs off the anchor")
  (check (deep= @["parent one" "parent two" "child one"] (user-texts child)))
  (def nums (map |($ :turn-number) (filter |(= "user_message" ($ :kind)) (checkpoint/session-checkpoints (st) child))))
  (check (deep= @[1 2 3] nums) "the listing composes the lineage")
  (def asks (map |[($ "prompt") ($ "inherited")]
                 (filter |(= "user_message" ($ "kind")) ((checkpoint/listing-json (st) child gateway/shown-name) "checkpoints"))))
  (check (deep= @[["parent one" true] ["parent two" true] ["child one" nil]] asks)
         (string/format "the turns copied from the parent are marked: %j" asks)))

(deftest "a fork of a rewound fork lists the turns up to its own fork point, not the ones its parent went back past"
  (def pws (workspace))
  (defn fork-of [sid anchor]
    (turn/new-session :cwd pws :parent sid :kind "fork" :anchor-turn-id anchor
                      :fork-cursor (checkpoint/turn-end-log-position (st) sid anchor)))
  (def root (turn/new-session :cwd pws))
  (each t ["r1" "r2" "r3" "f1" "g1"] (array/push (m :script) {:text t}))
  (ask root "root one")
  (def r2 (ask root "root two"))
  (def r3 (ask root "root three"))
  (def fork (fork-of root r3))
  (ask fork "fork one")
  (turn/navigate fork @{"target_turn_id" r2 "boundary" "turn"})
  (check (= r2 (checkpoint/head-turn-id (st) fork)) "the fork went back to the second turn")
  (def grand (fork-of fork r2))
  (ask grand "grand one")
  (def rows (filter |(= "user_message" ($ "kind")) ((checkpoint/listing-json (st) grand gateway/shown-name) "checkpoints")))
  (check (deep= @[["root one" true] ["root two" true] ["grand one" nil]] (map |[($ "prompt") ($ "inherited")] rows))
         (string/format "the turns it holds: %j" (map |[($ "prompt") ($ "inherited")] rows)))
  (def state (tree/tree-fold-index rows))
  (check (deep= @[r2] (map |($ :id) (filter |($ :fork-point) (state :nodes)))) "the fork point is the turn it was taken at")
  (check (string/has-prefix? " 3 turns · forked after turn 2" (tree/tree-fold-context state)) (tree/tree-fold-context state)))

(deftest "a parent's listing marks the turn each of its forks was taken at, by the fork's name"
  (def pws (workspace))
  (def parent (turn/new-session :cwd pws))
  (array/push (m :script) {:text "p1"})
  (def p1 (ask parent "parent one"))
  (array/push (m :script) {:text "p2"})
  (def p2 (ask parent "parent two"))
  (def child (turn/new-session :cwd pws :parent parent :kind "fork"
                               :fork-cursor (store/cursor (st)) :anchor-turn-id p2))
  (array/push (m :script) {:text "c1"})
  (ask child "side quest prompt")
  (def rows (filter |(= "user_message" ($ "kind")) ((checkpoint/listing-json (st) parent gateway/shown-name) "checkpoints")))
  (def at (find |(= p2 ($ "turn_id")) rows))
  (check (deep= @[@{"session_id" child "title" "side quest prompt"}] (get at "forks"))
         (string/format "the turn forked at names the fork by its first prompt: %j" (get at "forks")))
  (check (nil? (get (find |(= p1 ($ "turn_id")) rows) "forks")) "a turn no fork was taken at lists none")
  (turn/set-session-title child "Side quest")
  (check (= "Side quest" (get-in (find |(= p2 ($ "turn_id")) ((checkpoint/listing-json (st) parent gateway/shown-name) "checkpoints")) ["forks" 0 "title"]))
         "a named fork by its name")
  (check (not (find |(get $ "forks") ((checkpoint/listing-json (st) child gateway/shown-name) "checkpoints")))
         "the fork's own listing marks no fork of the parent's"))

(deftest "a parent's listing names a fork rewound past its own prompt Fork of its parent, as the sessions list does"
  (def pws (workspace))
  (def parent (turn/new-session :cwd pws))
  (array/push (m :script) {:text "p1"})
  (def p1 (ask parent "say hi"))
  (def child (turn/new-session :cwd pws :parent parent :kind "fork"
                               :fork-cursor (store/cursor (st)) :anchor-turn-id p1))
  (array/push (m :script) {:text "c1"})
  (ask child "say fork")
  (defn fork-title [] (get-in (find |(= p1 ($ "turn_id")) ((checkpoint/listing-json (st) parent gateway/shown-name) "checkpoints"))
                              ["forks" 0 "title"]))
  (check (= "say fork" (fork-title)) (string "named by its prompt: " (fork-title)))
  (check (= "accepted" ((turn/navigate child @{"direction" "undo"}) :status)) "the fork's prompt undone")
  (check (= "Fork of say hi" (fork-title)) (string "then by its parent, not the prompt undone: " (fork-title))))

(deftest "a parent's listing leaves out a fork no prompt was sent in and no name given, as the sessions list does"
  (def pws (workspace))
  (def parent (turn/new-session :cwd pws))
  (array/push (m :script) {:text "p1"})
  (def p1 (ask parent "parent one"))
  # Stored by a /context or /btw, then left: nothing of its own.
  (def bare (turn/new-session :cwd pws :parent parent :kind "fork"
                              :fork-cursor (store/cursor (st)) :anchor-turn-id p1))
  (def named (turn/new-session :cwd pws :parent parent :kind "fork"
                               :fork-cursor (store/cursor (st)) :anchor-turn-id p1))
  (turn/set-session-title named "Named fork")
  (def at (find |(= p1 ($ "turn_id")) ((checkpoint/listing-json (st) parent gateway/shown-name) "checkpoints")))
  (check (deep= @[@{"session_id" named "title" "Named fork"}] (get at "forks"))
         (string/format "only the named fork is listed: %j" (get at "forks")))
  (check (not= bare named)))

# ---------------------------------------------------------- kill switch

(deftest "with captures off nothing touches the workspace"
  (def off-ws (workspace))
  (def s (turn/new-session :cwd off-ws))
  (snapshot/set-enabled! false)
  (writes "ok" ["z.txt" "zed"])
  (ask s "write z")
  (check (empty? (captures-of s)) "no capture facts")
  (def r (turn/navigate s @{"direction" "undo"}))
  (check (= "accepted" (r :status)) "the conversation still rewinds")
  (check (= "zed" (file off-ws "z.txt")) "the file stays")
  (snapshot/set-enabled! nil))

(deftest "a turn's cancel landing in a capture's git call goes on through"
  # Where git starts slowly (under wine, every time) a cancel lands in the
  # capture: it is the turn's cancel, never "git is missing".
  (var landed 0)
  (for attempt 0 20
    (def ws (workspace))
    (def f (ev/spawn (snapshot/ensure-store ws (string "s-cancel-" attempt))))
    (ev/sleep 0.001)
    (when (= :suspended (fiber/status f))
      (++ landed)
      (ev/cancel f registry/cancel-signal)
      (ev/sleep 0.05)
      (check (and (= :error (fiber/status f)) (= registry/cancel-signal (fiber/last-value f)))
             (string/format "the cancel goes on through, not %q" (fiber/last-value f)))))
  (check (pos? landed) "a cancel landed while git ran"))

(deftest "a home or system folder is never a workspace"
  (def s (turn/new-session :cwd home))
  (array/push (m :script) {:text "hi"})
  (ask s "hello")
  (array/push (m :script) {:text "hi again"})
  (ask s "hello again")
  (def caps (captures-of s))
  (check (= 1 (length caps)) "the refusal is recorded once per session")
  (check (= "workspace-too-large" (get-in caps [0 "unavailable-reason"])))
  (check (nil? (get-in caps [0 "tree-sha"])))
  # The temporary folder: /tmp, or Windows' %TEMP%.
  (def tmp (if util/windows? (util/temp-dir) "/tmp"))
  (check (= :workspace-too-large ((snapshot/ensure-store tmp "s-x") 1)) (string tmp " is refused")))

(deftest "one process diffs every tree as the per-tree calls do"
  (def ws (workspace))
  (spit (util/path-join ws "a.txt") "one")
  (def [shadow _] (snapshot/ensure-store ws "s-batch"))
  (def t1 (first (snapshot/capture-anchored shadow "one")))
  (spit (util/path-join ws "a.txt") "two")
  (spit (util/path-join ws "b.txt") "bee")
  (def t2 (first (snapshot/capture-anchored shadow "two")))
  (os/rm (util/path-join ws "a.txt"))
  (spit (util/path-join ws "c.txt") "sea")
  (def batch (snapshot/staged-tree-diffs-batched shadow [t1 t2 t1 nil]))
  (check (= 2 (length (keys batch))) "a tree asked twice is diffed once")
  (snapshot/stage shadow)
  (each t [t1 t2 snapshot/empty-tree]
    (def one (snapshot/staged-changed-paths shadow t))
    (def both (or (get batch t) (get (snapshot/staged-tree-diffs-batched shadow [t]) t)))
    (check (deep= (sort-by |($ :path) one) (sort-by |($ :path) both)) (string/format "same answer for %s: %j" t both)))
  (check (deep= @[@{:path "a.txt" :status :deleted} @{:path "c.txt" :status :added}]
                (sort-by |($ :path) (batch t2))) (string/format "%j" (batch t2)))
  (check (nil? (snapshot/staged-tree-diffs-batched shadow ["not-a-sha"])) "only checked shas reach the script")
  (check (nil? (snapshot/staged-tree-diffs-batched shadow [])) "nothing to diff answers nothing")
  (def bad (string/repeat "ab" 20))
  (check (= :unavailable ((snapshot/staged-tree-diffs-batched shadow [t1 bad]) bad)) "a diff that failed is unavailable")
  (check (deep= (snapshot/staged-changed-paths shadow t1)
                ((snapshot/staged-tree-diffs-batched shadow [t1 bad]) t1)) "and its neighbour still answers"))

(deftest "every 64th anchoring capture repacks the store, one repacker at a time"
  (def ws (workspace))
  (spit (util/path-join ws "a.txt") "one")
  (def [shadow _] (snapshot/ensure-store ws "s-repack"))
  (snapshot/capture-anchored shadow "one")
  (def git-dir (shadow :git-dir))
  (def count-file (util/path-join git-dir "capture-count"))
  (defn loose [] (length (filter |(= 2 (length $)) (os/dir (util/path-join git-dir "objects")))))
  (defn packs [] (length (filter |(string/has-suffix? ".pack" $) (os/dir (util/path-join git-dir "objects" "pack")))))
  (check (pos? (loose)) "a capture leaves loose objects")
  (snapshot/note-anchoring-capture shadow)
  (check (= "1" (util/trim (slurp count-file))) "a capture counts toward the cadence")
  (spit count-file "62\n")
  (snapshot/note-anchoring-capture shadow)
  (check (= "63" (util/trim (slurp count-file))))
  # A repack held elsewhere skips this one; the count stays where it was.
  (spit (util/path-join git-dir "repack.lock") "99999\n")
  (snapshot/note-anchoring-capture shadow)
  (check (= "63" (util/trim (slurp count-file))) "a held lock skips the repack")
  (check (zero? (packs)))
  (os/rm (util/path-join git-dir "repack.lock"))
  (def stale (util/path-join git-dir "objects" "pack" "tmp_pack_dead"))
  (util/mkdirp (util/dirname stale))
  (spit stale "half a pack")
  (os/touch stale (- (os/time) 120) (- (os/time) 120))
  (def young (util/path-join git-dir "objects" "pack" ".tmp-live"))
  (spit young "being written")
  (snapshot/note-anchoring-capture shadow)
  (check (= "0" (util/trim (slurp count-file))) "the 64th capture repacks and starts the count again")
  (check (zero? (loose)) "loose objects are packed")
  (check (= 1 (packs)))
  (check (not (util/exists? stale)) "a killed git's pack is swept")
  (check (util/exists? young) "a live one is left")
  (check (not (util/exists? (util/path-join git-dir "repack.lock"))) "the lock goes with the repack")
  (check (snapshot/claim-file (util/path-join git-dir "repack.lock") 600))
  (check (not (snapshot/claim-file (util/path-join git-dir "repack.lock") 600)) "a fresh claim is honoured")
  (os/touch (util/path-join git-dir "repack.lock") (- (os/time) 700) (- (os/time) 700))
  (check (snapshot/claim-file (util/path-join git-dir "repack.lock") 600) "a stale one is broken")
  (check (= (string (os/getpid)) (util/trim (slurp (util/path-join git-dir "repack.lock")))) "the claim holds its pid")
  (check (snapshot/sweep-temporary-packs shadow) "the sweep answers a count"))

# ------------------------------------------------------- gateway, http

(deftest "a call cut off by a stop is listed under its turn, cancelled"
  (def w (turn/new-session :cwd (workspace)))
  (store/append (st) w "turn.started" {"input" "Run sleep 15"} :turn-id "tc")
  (store/append (st) w "turn.tool_call_started" {"call-id" "c1" "tool-name" "sh" "arguments" "{\"command\":\"sleep 15\"}"} :turn-id "tc")
  (def running (checkpoint/session-checkpoints (st) w))
  (check (not (find |(= "c1" ($ :tool-call-id)) running)) "a call still running is not listed yet")
  (store/append (st) w "turn.cancelled" {"reason" "interrupted"} :turn-id "tc")
  (def rows (checkpoint/session-checkpoints (st) w))
  (def cut (find |(= "c1" ($ :tool-call-id)) rows))
  (check cut "the cut-off call is listed")
  (check (and cut (= "cancelled" (cut :ending)) (= "sh" (cut :tool-name))) (string/format "%j" cut))
  (def json (checkpoint/listing-json (st) w gateway/shown-name))
  (check (find |(and (= "tool_result" ($ "kind")) (= "cancelled" ($ "ending"))) (json "checkpoints")) "on the wire too"))

(def port (gateway/start))
(def token (gateway/operator-token))

(defn wait-result [conn id]
  (ev/with-deadline 20
    (var hit nil)
    (while (nil? hit)
      (def f ((conn :recv)))
      (when (and (= "gateway_turn_command_result" (get-in f ["payload" "type"]))
                 (= id (get-in f ["payload" "result" "command_id"])))
        (set hit (get-in f ["payload" "result"]))))
    hit))

(defn send-cmd [conn cmd]
  (def id (util/random-id "c-" 8))
  ((conn :send) {"type" "client_command" "command" (merge cmd {"command_id" id})})
  (wait-result conn id))

(deftest "the checkpoint routes answer the tree and a row's files"
  (def [s1 body] (client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints")))
  (check (= 200 s1))
  (check (= sid (body "session_id")))
  (check (= t2 (body "head_turn_id")))
  (def rows (body "checkpoints"))
  (def head-row (find |(get $ "is_head") rows))
  (check (= t2 (head-row "turn_id")))
  (check (= "change a, add b" (head-row "prompt")))
  (check (= t1 (head-row "parent_turn_id")))
  (check (index-of "tool_command" (keys (find |(= "tool_result" ($ "kind")) rows))) "tool rows carry their command")
  (def [s2 limited] (client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints?limit=2")))
  (check (and (= 200 s2) (= 2 (length (limited "checkpoints")))) "limit keeps the newest rows")
  (check (= 400 ((client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints?limit=0")) 0)))
  (check (= 400 ((client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints?x=1")) 0)))
  (check (= 401 ((client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints") :token "wrong") 0)))
  (check (= 404 ((client/http-get port "/api/gateway/sessions/s-none/checkpoints") 0)))
  # The head turn's prompt checkpoint: restoring it undoes what t2 wrote.
  (def cp (head-row "checkpoint_id"))
  (def [s3 files] (client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints/" cp "/files")))
  (check (= 200 s3))
  (check (deep= @["a.txt" "b.txt"] (sort (files "files"))) (string/format "the files a restore would touch: %j" (files "files")))
  (spit (util/path-join ws "b.txt") "foreign")
  (def [_ files2] (client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints/" cp "/files")))
  (check (deep= @["a.txt"] (files2 "files")) "a foreign write is never advertised")
  (spit (util/path-join ws "b.txt") "bee")
  (def [s4 err] (client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints/checkpoint-nope/files")))
  (check (and (= 404 s4) (= "unknown_checkpoint" (get-in err ["error" "code"])))))

(deftest "navigate_checkpoint over the gateway"
  (def conn (client/connect port :token token))
  (def r0 (send-cmd conn {"type" "navigate_checkpoint" "session_id" sid "direction" "undo"}))
  (check (= ["rejected" "not_subscribed"] [(r0 "status") (r0 "code")]) "subscription first")
  ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (def replay (ev/with-deadline 10 (var f nil) (while (not= "session_stream_resumed" (get-in f ["payload" "type"])) (set f ((conn :recv)))) f))
  (def types (map |(get-in $ ["event" "type"]) (get-in replay ["payload" "accumulated_frames"])))
  (check (not (index-of "session.workspace_captured" types)) "evidence facts are not replayed")
  (def r (send-cmd conn {"type" "navigate_checkpoint" "session_id" sid "direction" "undo"}))
  (check (= "accepted" (r "status")))
  (check (= "session head moved" (r "message")))
  (check (= t1 (get-in r ["response" "turn_id"])))
  (check (= "change a, add b" (get-in r ["response" "undone_prompt"])))
  (check (= "restored" (get-in r ["response" "workspace"])))
  (check (= "one" (file ws "a.txt")))
  (def r2 (send-cmd conn {"type" "navigate_checkpoint" "session_id" sid "direction" "redo"}))
  (check (= "accepted" (r2 "status")))
  (check (= "two" (file ws "a.txt")))
  ((conn :close)))

(defn export-during
  "Session S's Markdown export, taken as the shell takes it, written to PATH."
  [s path]
  (def [status _ body] (client/http-raw port "GET" (string "/api/gateway/sessions/" s "/export?format=markdown")))
  (check (= 200 status))
  (spit path body))

(deftest "an /export while a call runs is no work of the call's: neither its files nor what an undo takes back"
  (def w (workspace))
  (def s (turn/new-session :cwd w))
  (defn run [form]
    (array/push (m :script) {:tools [{:name "eval" :input {"form" form}}]})
    (array/push (m :script) {:text "done"})
    (def r (turn/submit s (turn/content-of form)))
    (wait-until |(some (fn [e] (= (r :turn_id) (e "turn_id"))) (events-of s "turn.tool_call_started")) 10)
    (ev/sleep 0.4)
    r)
  (defn changed [r]
    (check (= "turn.completed" (get (turn/await-turn s (r :turn_id) 20) "type")))
    (def result (find |(= (r :turn_id) ($ "turn_id")) (events-of s "turn.tool_result")))
    (map |($ "path") (get-in result ["payload" "metadata" "workspace_diff" "files"] [])))
  # A call that only slept changed nothing.
  (def slept (run "(ev/sleep 1.5)"))
  (export-during s (util/path-join w "t1.md"))
  (check (deep= @[] (array ;(changed slept))) "the sleep is not credited with t1.md")
  (check (= 0 (length (filter |(and (= (slept :turn_id) ($ "turn-id")) (= "tool_result" ($ "boundary-kind"))) (captures-of s)))) "and moved nothing")
  # One that wrote a file too is credited with that file alone, in a folder or not.
  (util/mkdirp (util/path-join w "notes"))
  (def wrote (run "(ev/sleep 1.5) (write-file \"own.txt\" \"own\")"))
  (export-during s (util/path-join w "notes/t2.md"))
  (check (deep= @["own.txt"] (array ;(changed wrote))) "only the call's own file")
  (check (= "accepted" ((turn/navigate s @{"direction" "undo"}) :status)))
  (check (nil? (file w "own.txt")) "undo takes the call's file back")
  (check (and (file w "t1.md") (file w "notes/t2.md")) "and leaves both exports")
  # A call that copies an earlier export wrote the copy.
  (def copied (run (string/format "(ev/sleep 0.5) (write-file \"copy.md\" (slurp %j))" (util/path-join w "t1.md"))))
  (check (deep= @["copy.md"] (array ;(changed copied))) "an export from before the call is the call's to copy"))

(gateway/stop)

# ------------------------------------------------------------- restart

(deftest "checkpoints survive a restart of the organism"
  (def self (bin))
  (def env {"NODECODE_HOME" home})
  (def rws (workspace))
  (store/close (st))
  (put organism/state :store nil)
  (defn serve []
    (def p (os/spawn [;self "serve" "--store" store-path] :pe (merge (os/environ) env {:out :pipe :err :pipe})))
    # The port counts once it answers: .owner can name it (or a
    # predecessor's) before the gateway listens.
    (defn answering []
      (when-let [port (and (store/owned-elsewhere? store-path) (get (store/read-owner store-path) "port"))
                 c (try (util/connect "127.0.0.1" port) ([_] nil))]
        (net/close c)
        port))
    [p (wait-until answering 20)])
  (defn stop [conn p]
    (try (client/command conn {"type" "shutdown"}) ([_] nil))
    ((conn :close))
    (os/proc-wait p)
    (wait-until |(not (store/owned-elsewhere? store-path)) 10))
  (defn run [conn s text]
    (def r (client/command conn {"type" "start_turn" "session_id" s "request" {"prompt" text}}))
    (def tid (get-in r ["response" "turn_id"]))
    (ev/with-deadline 20
      (forever
        (def f ((conn :recv)))
        (when (and (= tid (get-in f ["payload" "frame" "turn_id"]))
                   (index-of (get-in f ["payload" "frame" "event" "type"]) ["turn.completed" "turn.failed"]))
          (break))))
    tid)
  (def [p1 port1] (serve))
  (def c1 (client/connect port1 :token token))
  (def s (get-in (client/command c1 {"type" "create_session" "request" {"cwd" rws}}) ["response" "session_id"]))
  ((c1 :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" s "live_only" true}]}})
  (writes "made" ["r.txt" "first"])
  (def ta (run c1 s "make r"))
  (writes "changed" ["r.txt" "second"])
  (def tb (run c1 s "change r"))
  (check (= "second" (file rws "r.txt")))
  (stop c1 p1)
  (def [p2 port2] (serve))
  (def [_ listing] (client/http-get port2 (string "/api/gateway/sessions/" s "/checkpoints")))
  (check (= tb (listing "head_turn_id")) "the head is read back from the log")
  (check (= 4 (length (listing "checkpoints"))) "every checkpoint is listed")
  (def c2 (client/connect port2 :token token))
  ((c2 :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" s "live_only" true}]}})
  (def r (client/command c2 {"type" "navigate_checkpoint" "session_id" s "direction" "undo"}))
  (check (= "accepted" (r "status")) "undo after a restart")
  (check (= "first" (file rws "r.txt")) "restores the file from the shadow store")
  (check (= ta (get-in r ["response" "turn_id"])))
  (def r2 (client/command c2 {"type" "navigate_checkpoint" "session_id" s "direction" "redo"}))
  (check (= "accepted" (r2 "status")) "redo after a restart")
  (check (= "second" (file rws "r.txt")))
  (stop c2 p2))

((m :close))
(deftest "a checkpoint row's prompt keeps its first line past 48 bytes, never cut in a character"
  (def long (string (string/repeat "word " 20) "x" (string/repeat "é" 200) "\nsecond"))
  (def row (checkpoint/entry-json @{:kind "user_message" :turn-id "t" :log-position 1 :prompt long}))
  (def p (row "prompt"))
  (check (string/has-prefix? (string/repeat "word " 20) p) (string "the first 100 bytes stay: " (length p)))
  (check (<= (length p) 400) "at most 400 bytes")
  (check (not (string/find "second" p)) "the first line only")
  (check (util/utf8? p) "whole characters"))

(deftest "undoing a turn restores the workspace its prompt found, a file made by hand since the turn before kept"
  (def captures @[@{:checkpoint-id "c1" :boundary-kind "user_message" :turn-id "t1" :tree-sha "A"}
                  @{:checkpoint-id "c2" :boundary-kind "tool_result" :turn-id "t1" :tree-sha "B"}
                  @{:checkpoint-id "c3" :boundary-kind "user_message" :turn-id "t2" :tree-sha "C"}
                  @{:checkpoint-id "c4" :boundary-kind "tool_result" :turn-id "t2" :tree-sha "D"}])
  (def parents @{"t2" "t1"})
  (check (= "C" (checkpoint/restore-tree-for-checkpoint captures "c3" parents)) "the prompt's own capture, the hand-made file in it")
  (check (= "C" (checkpoint/restore-tree-for-checkpoint captures "c4" parents)) "a call's: the capture before its write")
  (check (= "A" (checkpoint/restore-tree-for-checkpoint captures "c1" parents)) "the first prompt's own"))

(finish)
