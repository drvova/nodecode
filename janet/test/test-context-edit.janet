# test-context-edit.janet -- the working-context editor: the [seq N] line
# every tool result ends with, (context :drop :keep :note) over it, the one
# projection the replay applies (pairing, notes, composed edits, a rewind
# taking an edit back), a real turn that edits mid-turn, and the context
# cell's standing skill.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream's working-context.md and the hub's
# nodecode-context cell test, as far as this port carries them: the
# edit named by seq, not the context.txt file.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/context)
(import /nodecode/cells)
(import /test/mock)

(def home (scratch-home "context-edit"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(config/invalidate)
(put organism/state :store (store/open (util/path-join home "history.jsonl")))
(defn st [] (organism/store))

# A hand-built history: turn t1 asks, calls two tools, answers; turn t2 asks.
(defn ap [sid type payload turn] (store/append (st) sid type payload :turn-id turn))
(defn build [sid]
  (turn/new-session :id sid :cwd home)
  (ap sid "turn.started" @{} "t1")
  (def ask1 (ap sid "turn.input_committed" @{"content" @[@{"type" "text" "text" "OLD QUESTION"}]} "t1"))
  (def call (ap sid "turn.assistant_message_completed"
                @{"blocks" @[@{"type" "text" "text" "Looking."}
                             @{"type" "tool_call" "id" "c1" "name" "eval" "input" @{"form" "(a)"}}
                             @{"type" "tool_call" "id" "c2" "name" "eval" "input" @{"form" "(b)"}}]} "t1"))
  (def r1 (ap sid "turn.tool_result" @{"call-id" "c1" "tool-name" "eval" "result" "BIG OUTPUT ONE" "failed" false} "t1"))
  (def r2 (ap sid "turn.tool_result" @{"call-id" "c2" "tool-name" "eval" "result" "SMALL OUTPUT TWO" "failed" false} "t1"))
  (def answer (ap sid "turn.assistant_message_completed" @{"blocks" @[@{"type" "text" "text" "OLD ANSWER"}]} "t1"))
  (ap sid "turn.completed" @{} "t1")
  (ap sid "turn.started" @{} "t2")
  (def ask2 (ap sid "turn.input_committed" @{"content" @[@{"type" "text" "text" "CURRENT ASK"}]} "t2"))
  {:ask1 (ask1 "seq") :call (call "seq") :r1 (r1 "seq") :r2 (r2 "seq") :answer (answer "seq") :ask2 (ask2 "seq")})

(defn wire [sid] (json/encode (context/messages (st) sid)))
(defn edit [sid & kv] (context/edit-context (st) sid ;kv))

(deftest "seq: every tool result ends with the log position of its fact"
  (def s (build "ce-seq"))
  (def msgs (context/messages (st) "ce-seq"))
  (def texts (seq [msg :in msgs :when (= "tool" (msg "role")) b :in (msg "content")] (b "text")))
  (check (deep= @[(string "BIG OUTPUT ONE\n[seq " (s :r1) "]") (string "SMALL OUTPUT TWO\n[seq " (s :r2) "]")] texts))
  (check (= "BIG OUTPUT ONE" (context/recall-entry (st) (s :r1))) "recall reads the fact without the line"))

(deftest "drop: a tool result takes its call with it; recall reads it back"
  (def s (build "ce-drop"))
  (def said (edit "ce-drop" :drop (s :r1)))
  (check (string/find (string "1 block dropped (" (s :r1) ")") said) said)
  (check (string/find "the next model request takes it" said))
  (def w (wire "ce-drop"))
  (check (not (string/find "BIG OUTPUT ONE" w)) "the result is gone")
  (check (not (string/find "\"c1\"" w)) "and its call")
  (check (string/find "SMALL OUTPUT TWO" w) "the other stays")
  (check (string/find "Looking." w) "the carrier keeps its text")
  (check (= "BIG OUTPUT ONE" (context/recall-entry (st) (s :r1))) "a drop is lossless")
  (def e (last (store/events-of-type (st) "context.edited")))
  (check (= "t2" (e "turn_id")) "the fact is the running turn's")
  (check (= 1 (get-in e ["payload" "removed"])))
  (check (= (s :ask1) (get-in e ["payload" "start"])))
  (check (= (s :ask2) (get-in e ["payload" "source"])) "the current ask is covered, and kept"))

(deftest "drop: a span, keep, and a note at the end"
  (def s (build "ce-span"))
  (edit "ce-span" :drop [(s :ask1) '.. (s :answer)] :keep [(s :r2)] :note "Settled: the build is green.")
  (def w (wire "ce-span"))
  (each gone ["OLD QUESTION" "BIG OUTPUT ONE" "OLD ANSWER" "Looking."] (check (not (string/find gone w)) (string gone " is gone")))
  (check (string/find "SMALL OUTPUT TWO" w) ":keep holds seq back")
  (check (string/find "\"c2\"" w) "with its call, the carrier kept for it")
  (check (string/find "[context note]\\nSettled: the build is green." w) "the note, labelled, the model's own words")
  (check (string/find "CURRENT ASK" w) "the active request is protected")
  (def msgs (context/messages (st) "ce-span"))
  (check (= "assistant" ((last msgs) "role")) "the note is the last message, the model's")
  # In order: the kept messages, the current ask, the note at the end.
  (check (< (string/find "SMALL OUTPUT TWO" w) (string/find "CURRENT ASK" w) (string/find "[context note]" w))))

(deftest "drop: true drops every block; edits compose; notes are named nN"
  (def s (build "ce-all"))
  (edit "ce-all" :note "first note")
  (check (string/find "first note" (wire "ce-all")) "a note alone, nothing else changed")
  (check (string/find "OLD ANSWER" (wire "ce-all")))
  (edit "ce-all" :drop true :keep ["n1"])
  (def w (wire "ce-all"))
  (check (not (string/find "OLD QUESTION" w)))
  (check (not (string/find "Looking." w)))
  (check (string/find "first note" w) "the earlier note kept by its id")
  (check (string/find "CURRENT ASK" w))
  (edit "ce-all" :drop "n1")
  (check (not (string/find "first note" (wire "ce-all"))) "and dropped by it"))

(deftest "drop: refusals"
  (build "ce-bad")
  (check (string/find "takes true, seqs, ids" (try (edit "ce-bad" :drop :all) ([e] e))))
  (check (string/find "takes true, seqs, ids" (try (edit "ce-bad" :drop [1 '.. "x"]) ([e] e))))
  (check (string/find "requires a durable session" (try (with-dyns [:nc/ctx @{}] (context/context :note "x")) ([e] e)))))

(deftest "projection: an answer whose call left goes too, a call whose result left answers so"
  (def s (build "ce-pair"))
  # Cut the call but keep its result: the result cannot stand alone.
  (store/append (st) "ce-pair" "context.edited"
                @{"start" (s :ask1) "source" (s :answer)
                  "items" @[@{"id" (string (s :ask1))} @{"id" (string (s :call)) "calls" @["c2"]}
                            @{"id" (string (s :r1))} @{"id" (string (s :answer))}]}
                :turn-id "t2")
  (def w (wire "ce-pair"))
  (check (not (string/find "BIG OUTPUT ONE" w)) "an answer without its call goes")
  (check (string/find "[result not in context]" w) "a call whose result left answers that it did"))

(deftest "projection: a rewind past the editing turn takes the edit back"
  (def s (build "ce-rewind"))
  (store/append (st) "ce-rewind" "context.edited"
                @{"start" (s :ask1) "source" (s :answer) "items" @[@{"note" "gone"}]} :turn-id "t-not-on-chain")
  (check (string/find "OLD QUESTION" (wire "ce-rewind")) "an edit of a turn off the head's chain is not read"))

(deftest "a real turn: the model edits mid-turn and the next request reads it"
  (def sid "ce-live")
  (turn/new-session :id sid :cwd home)
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(string/repeat \"BULK\" 50)"}}]})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(context :drop true :note \"bulk read; nothing in it\")"}}]})
  (array/push (m :script) {:text "Done."})
  (def before (length (m :requests)))
  (def r (turn/submit sid (turn/content-of "Read the bulk")))
  (def end (turn/await-turn sid (r :turn_id) 20))
  (check (= "turn.completed" (get end "type")))
  (def reqs (array/slice (m :requests) before))
  (check (= 3 (length reqs)))
  (def second-req (string/format "%j" (reqs 1)))
  (check (string/find "BULKBULK" second-req) "the second request read the bulk")
  (check (string/find "[seq " second-req) "with its seq")
  (def third (string/format "%j" (reqs 2)))
  (check (not (string/find "BULKBULK" third)) "the third does not")
  (check (string/find "bulk read; nothing in it" third) "it reads the note")
  (check (string/find "context edit staged" third) "and the edit's own answer")
  (check (string/find "Read the bulk" third) "the turn's ask stays"))

(deftest "the context cell: the full skill in every session's harness, once"
  (cells/install "context")
  (def env (get-in cells/state [:cells "context" :env]))
  (def skill (get-in env ['skill :value]))
  (check (<= 1 (length skill) 1000) "the hot instruction stays small")
  (each phrase ["During substantial tool work" "at useful checkpoints" "after settling a subproblem"
                "a level cleared" "while substantial work remains" "not as the turn ends"
                "After an edit the final answer stands alone" "never \"see above\"" "not after every tool call"
                "Window headroom is not the test" "drop settled ones you will not reread"
                "a drop is lossless, (recall-entry 57)" "(context :drop '(12 .. 56) :note" "[seq 57]"
                "without exporting, reading or printing anything" "not while a subproblem is still open"]
    (check (string/find phrase skill) phrase))
  (check (not (string/find "before your final answer" skill)))
  (def [system head] (context/turn-prompt (st) @{:id "ce-any" "cwd" home}))
  (check (not (string/find skill system)) "the system message is the base, the folder and the manual")
  (check (string/find (string "<harness key=\"context\">\n" skill "\n</harness>") head) "the skill rides the standing context, its own section")
  (check (= 1 (length (string/find-all "During substantial tool work" head))) "once"))

# ------------------------------------------------------ the context.txt file

(defn export [sid] (context/export-context-file (st) sid))
(defn file-text [sid] (string (slurp (context/context-file sid))))
(defn sync [sid] (context/sync-workspace (st) sid "t2"))
(defn cut-block
  "TEXT without the block whose header holds ID."
  [text id]
  (def lines (string/split "\n" text))
  (def out @[])
  (var skipping false)
  (each l lines
    (cond (and (string/has-prefix? "[[m:" l) (string/find (string " " id " ") l)) (set skipping true)
          (string/has-prefix? "[[" l) (do (set skipping false) (array/push out l))
          (unless skipping (array/push out l))))
  (string/join out "\n"))

(deftest "context.txt: (context) writes a block a message, the running ask protected"
  (def s (build "cf-export"))
  (def path (with-dyns [:nc/ctx @{:session-id "cf-export"}] (context/context)))
  (check (= path (context/context-file "cf-export")))
  (def text (file-text "cf-export"))
  (check (string/has-prefix? "[[context " (first (string/split "\n" text))))
  (check (string/find "delete the block to drop it" text) "the first line says what an edit means")
  (check (string/find (string " " (s :ask1) " user]]\nOLD QUESTION") text))
  (check (string/find (string " " (s :call) " assistant]]\nLooking.") text))
  (check (string/find (string " " (s :r1) " tool eval]]\n→ {\"form\":\"(a)\"}\nBIG OUTPUT ONE") text) text)
  (check (not (string/find "[seq " text)) "the header names a result; its seq line stays out")
  (check (not (string/find "CURRENT ASK" text)) "the running turn's ask is protected")
  (check (util/file? (util/path-join (util/dirname path) "context.export.json")))
  (check (= "rw-------" (os/stat path :permissions)) "the working copy is the operator's alone")
  (check (nil? (sync "cf-export")) "an unedited file is no edit"))

(deftest "context.txt: a deleted block drops its message, a result takes its call"
  (def s (build "cf-drop"))
  (export "cf-drop")
  (spit (context/context-file "cf-drop") (cut-block (file-text "cf-drop") (s :r1)))
  (def receipt (sync "cf-drop"))
  (check (string/has-prefix? "context edit accepted: 4 kept · 0 edited · 1 removed · 0 notes" receipt) receipt)
  (check (string/find "the first 1 of 5 messages are unchanged" receipt) "the cached prefix holds through the unchanged ones")
  (def w (wire "cf-drop"))
  (check (not (string/find "BIG OUTPUT ONE" w)))
  (check (not (string/find "\"c1\"" w)) "its call left with it")
  (check (string/find "SMALL OUTPUT TWO" w))
  (check (string/find "CURRENT ASK" w))
  (def e (last (store/events-of-type (st) "context.edited")))
  (check (= "cf-drop" (e "session_id")))
  (check (= 1 (get-in e ["payload" "removed"])))
  (check (= receipt (string (slurp (util/path-join (util/dirname (context/context-file "cf-drop")) "context.receipt.txt")))))
  (check (not (string/find "BIG OUTPUT ONE" (file-text "cf-drop"))) "the file is written afresh"))

(deftest "context.txt: an edited result, an edited call line, a note"
  (def s (build "cf-edit"))
  (export "cf-edit")
  (def text (->> (file-text "cf-edit")
                (string/replace "BIG OUTPUT ONE" "big output, summarized")
                (string/replace "→ {\"form\":\"(b)\"}" "→ (b) shortened")
                (string/replace "OLD ANSWER" "OLD ANSWER\n[[note]]\nremember: the build is green")))
  (spit (context/context-file "cf-edit") text)
  (def receipt (sync "cf-edit"))
  (check (string/find "2 edited" receipt) receipt)
  (check (string/find "1 note" receipt))
  (def w (wire "cf-edit"))
  (check (string/find "big output, summarized" w))
  (check (string/find (string "(recall-entry " (s :r1) ") reads the original") w) "an edited result names its recall")
  (check (not (string/find "BIG OUTPUT ONE" w)))
  (check (string/find "(b) shortened" w) "the call's arguments replaced")
  (check (string/find "arguments edited in context" w))
  (check (string/find "[context note]\\nremember: the build is green" w) "the note is the model's own words"))

(deftest "context.txt: a removed block's header written back restores it"
  (def s (build "cf-restore"))
  (export "cf-restore")
  (spit (context/context-file "cf-restore") (cut-block (file-text "cf-restore") (s :answer)))
  (sync "cf-restore")
  (check (not (string/find "OLD ANSWER" (wire "cf-restore"))))
  (def text (file-text "cf-restore"))
  (def nonce (string/slice text 10 16))
  (spit (context/context-file "cf-restore") (string text "[[m:" nonce " " (s :answer) " assistant]]\n"))
  (def receipt (sync "cf-restore"))
  (check (string/find "1 restored" receipt) receipt)
  (check (string/find "OLD ANSWER" (wire "cf-restore")) "the original message returns"))

(deftest "context.txt: refusals keep the file and say why"
  (def s (build "cf-refuse"))
  (export "cf-refuse")
  (spit (context/context-file "cf-refuse") (string/replace "[[context " "[[ctx " (file-text "cf-refuse")))
  (def receipt (sync "cf-refuse"))
  (check (string/has-prefix? "context edit rejected: the first line" receipt) receipt)
  (check (util/file? (util/path-join (util/dirname (context/context-file "cf-refuse")) "context.rejected.txt")))
  (check (string/find "OLD QUESTION" (wire "cf-refuse")) "nothing changed")
  (export "cf-refuse")
  (edit "cf-refuse" :note "a seq edit in between")
  (spit (context/context-file "cf-refuse") (cut-block (file-text "cf-refuse") (s :r1)))
  (check (string/find "another edit was taken" (sync "cf-refuse"))))

(deftest "context.txt: a real turn takes the file's edit and the model reads the receipt"
  (def sid "cf-live")
  (turn/new-session :id sid :cwd home)
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(string/repeat \"HUGE\" 50)"}}]})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(def p (context)) (write-file p (string/replace-all \"HUGE\" \"\" (read-file p))) p"}}]})
  (array/push (m :script) {:text "Done."})
  (def before (length (m :requests)))
  (def r (turn/submit sid (turn/content-of "Read the huge thing")))
  (check (= "turn.completed" (get (turn/await-turn sid (r :turn_id) 20) "type")))
  (def third (string/format "%j" ((array/slice (m :requests) before) 2)))
  (check (string/find "context edit accepted" third) "the receipt rides the request")
  (check (not (string/find "HUGEHUGEHUGE" third)) "the edit is taken"))

(finish)
