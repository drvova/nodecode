# context.janet -- what the model sees: the system prompt, the instruction
# files, and the conversation rebuilt from the log.
#
# SPDX-License-Identifier: MIT
#
# The log is the source of truth; the context is a view of it.  Old turns
# leave the window whole -- never rewritten into a summary -- by a
# context.evicted fact naming them; (recall-entry N) reads any fact back
# word for word.

(import ./util)
(import ./json)
(import ./store)
(import ./paths)
(import ./config)
(import ./registry)
(import ./layer)
(import ./checkpoint)
(import ./organism)
(import ./evolve)

(def project-files ["AGENTS.md" "CLAUDE.md" ".cursorrules"])

(defn instruction-files
  "Project instruction files from the farthest folder above CWD to CWD itself."
  [cwd]
  (def found @[])
  (var dir (util/resolve-path cwd))
  (var steps 0)
  (while (and dir (< steps 64))
    (var taken false)
    (each name project-files
      (unless taken
        (def p (util/path-join dir name))
        (when (util/file? p) (set taken true)
          (def text (util/slurp-or p ""))
          (unless (util/blank? text) (array/insert found 0 [p text])))))
    (def parent (util/dirname dir))
    (set dir (if (= parent dir) nil parent))
    (++ steps))
  # The home's own AGENTS.md is the operator's rules, read once elsewhere.
  (filter |(not= (util/path-join (paths/home) "AGENTS.md") ($ 0)) found))

(def base-prompt
  ``You are Nodecode, a living agent: one long-running Janet process that rewrites itself.

You have one tool, `eval`. It evaluates Janet forms inside the running organism and returns one `=>` line per form. Everything is a form in an eval call: a shell command is (sh "cmd"), a file edit is (edit path old new), a new capability is a (defn ...).

What you define at top level -- defn, def, var, defmacro, define-hook -- goes live at once, in every attached client, and is kept in your layer: one file per definition, committed with git, loaded at every start. Redefining a shipped function replaces it through its binding, so code already running calls the new one. A redefinition of a function that is running right now is held until it returns once; if that first run fails the old one is restored.

Helpers inside eval: (sh cmd) (sh ["argv" ...]) (edit path old new) (write-file path text) (read-file path) (look image-path) ($ "name") for the call's `strings`, (help), (recall-entry N), (fork "task" ...), (define-memory name "one sentence" :type :feedback "detail"), (define-skill name "one sentence" "procedure"), (index "text"), (cells), (generations), (held-definitions), (revert 'name), (forget name), (define-tool name description schema fn), (notice text).

Use `strings` for text with quotes, backslashes or newlines. A form that runs past yield_time_ms continues in the background; you are told when it exits. Keep forms short and the work visible. Write in plain words to the operator.``)

(registry/defl system-prompt
  "The base prompt: ~/.nodecode/SYSTEM.md while it is there and not blank, else the shipped one."
  []
  (def text (util/slurp-or (paths/home "SYSTEM.md")))
  (if (util/blank? text) base-prompt text))

(registry/defl compose-system
  "The whole system message for SESSION (a session table)."
  [session &opt extra]
  (def cwd (or (get session "cwd") (os/cwd)))
  # A guest sees none of the operator's kept memories, skills or home.
  (def guest (= "guest" (get session "kind")))
  (def knowledge (if guest [] (layer/knowledge)))
  (string (system-prompt)
          "\n\n<harness>\nSession folder: " cwd
          "\nSession: " (get session :id)
          "\nToday: " (string/slice (util/iso-time) 0 10)
          (if guest "\nThis is a guest session: eval runs in an isolated worker and nothing is kept." (string "\nHome: " (paths/home)))
          (if (empty? knowledge) ""
            (string "\n\nindex (kept memories and skills; (help 'name) reads one):\n"
                    (string/join (map |(string "- " ($ :name) " [" ($ :kind) (if ($ :type) (string " " ($ :type)) "") "]: " ($ :summary)) knowledge) "\n")))
          (let [topics (organism/state :help-topics)]
            (if (empty? topics) ""
              (string "\n\nhelp topics (help :TOPIC) reads one:\n"
                      (string/join (map |(string "  " ($ 0) " - " ($ 1)) topics) "\n"))))
          (or extra "")
          "\n</harness>"))

(defn preamble
  "The harness blocks that ride ahead of the first prompt: the operator's
  rules and the project's instruction files."
  [cwd]
  (def out @[])
  (def rules (util/slurp-or (paths/home "AGENTS.md")))
  (unless (util/blank? rules)
    (array/push out (string "<harness name=\"operator-rules\">\nFrom " (paths/home "AGENTS.md") ":\n" rules "\n</harness>")))
  (def files (instruction-files cwd))
  (unless (empty? files)
    (array/push out (string "<harness name=\"instructions\">\n"
                            (string/join (map (fn [[p t]] (string "From " p ":\n" t)) files) "\n\n")
                            "\n</harness>")))
  (string/join out "\n\n"))

# ------------------------------------------------------------ the replay

(defn- evicted-turns [events]
  (def out @{})
  (each e events
    (when (= "context.evicted" (e "type"))
      (each t (or (get-in e ["payload" "turns"]) []) (put out t (e "seq")))))
  out)

(defn turn-order [events]
  (distinct (seq [e :in events :when (and (e "turn_id") (= "turn.started" (e "type")))] (e "turn_id"))))

# A message of the replay is built from fragments, one per fact it stands
# for: [ROLE BLOCKS ID], ID the fact's log position as text (nil for what
# the replay makes itself, an eviction stub).  The newest visible
# context.edited fact (the working-context editor below) rewrites the
# fragments it covers; then every call is paired with its answer and
# fragments of one role run together into one message.

(def note-label
  "What a model's note opens with on the wire: its own words, never an
  executed call and never the operator's."
  "[context note]")

(defn seq-line
  "The line every tool result the model reads ends with: the log position
  of its fact, which (context :drop ...) and (recall-entry N) name."
  [n]
  (string "[seq " n "]"))

(defn- fragments
  "SID's visible conversation as fragments, in log order, and the running
  turn's facts marked: [FRAGMENTS EVENTS]."
  [st sid]
  # A fork sees its parent's conversation up to the fork point, then its
  # own; of the turn tree, only the head's chain (checkpoint.janet).
  (def all-events (checkpoint/composed-events st sid))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def evicted (evicted-turns all-events))
  (def out @[])
  (def stubbed @{})
  (each e all-events
    (def t (e "turn_id"))
    (def p (e "payload"))
    (def id (string (e "seq")))
    (cond
      (and t (not (visible t))) nil
      (and t (evicted t))
      (unless (stubbed t)
        (put stubbed t true)
        (array/push out @["user" [@{"type" "text" "text" (string "[turn " t " left the context; (recall-entry " (e "seq") ") and later positions read it back]")}] nil t]))
      (case (e "type")
        "turn.input_committed" (array/push out @["user" (or (p "content") []) id t])
        "turn.assistant_message_completed" (array/push out @["assistant" (or (p "blocks") []) id t])
        "turn.tool_result"
        # A backgrounded eval's exit fact is the transcript's, not the
        # model's: its call was answered at the handoff, and the wake tells it.
        (unless (= "exited" (get-in p ["metadata" "background_shell" "status"]))
          (array/push out @["tool" [@{"type" "tool_result" "id" (p "call-id") "name" (p "tool-name")
                                      "text" (string (p "result") "\n" (seq-line (e "seq"))) "is_error" (p "failed")}] id t]))
        nil)))
  [out all-events])

(defn- call-ids [blocks] (seq [b :in blocks :when (= "tool_call" (b "type"))] (b "id")))
(defn- text-of-blocks [blocks] (string/join (seq [b :in blocks :when (= "text" (b "type"))] (b "text")) ""))

(defn note-fragment [text]
  @["assistant" [@{"type" "text" "text" (string note-label "\n" text)}] nil nil :note])

(defn- id-position
  "The log position ID stands for: its leading digits."
  [id]
  (when-let [m (and (string? id) (peg/match ~(<- (some :d)) id))] (scan-number (m 0))))

(defn edit-fact
  "The newest visible context.edited fact of SID, or nil."
  [st sid]
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (var found nil)
  (each e (checkpoint/composed-events st sid)
    (when (and (= "context.edited" (e "type")) (or (nil? (e "turn_id")) (visible (e "turn_id"))))
      (set found e)))
  found)

(def edited-result-line
  "The line an edited tool result ends with, naming the recall that reads it whole."
  "[edited in context; (recall-entry %s) reads the original]")

(defn- edited-fragment
  "FRAG as ITEM reads it: its calls cut to ITEM's \"calls\", their arguments
  replaced where ITEM's \"args\" says, its text to ITEM's \"text\" (an edited
  result ending with the recall line); FRAG itself when nothing changes."
  [frag item]
  (def calls (item "calls"))
  (def args (item "args"))
  (def has-text (not (nil? (item "text"))))
  (if (not (or calls args has-text)) frag
    (let [[role blocks id t] frag
          kept (seq [b :in blocks
                     :when (case (b "type")
                             "tool_call" (or (nil? calls) (index-of (b "id") calls))
                             "text" (not has-text)
                             true)]
                 (if-let [edited (and args (= "tool_call" (b "type")) (get args (b "id")))]
                   (merge b {"input" @{"edited" edited
                                       "note" (string "arguments edited in context; (recall-entry " id ") reads the original")}})
                   b))
          text (item "text")
          blocks (if (and has-text (not (empty? text)))
                   [(if (= role "tool")
                      (merge (first blocks) {"text" (string text "\n" (string/format edited-result-line id) "\n" (seq-line id))})
                      @{"type" "text" "text" text}) ;(filter |(not= "tool_result" ($ "type")) kept)]
                   kept)]
      (def out @[role blocks id t])
      (put out 4 item)
      out)))

(defn- apply-edit
  "FRAGMENTS as the context.edited fact EDIT reads them: its items in place
  of the fragments it covered, the rest as they stand."
  [frags edit]
  (def p (edit "payload"))
  (def start (p "start"))
  (def source (p "source"))
  (defn covered? [f] (when-let [n (id-position (f 2))] (<= start n source)))
  (def by-id @{})
  (each f frags (when (covered? f) (put by-id (f 2) f)))
  (def built @[])
  (each item (or (p "items") [])
    (cond
      (item "note") (array/push built (note-fragment (item "note")))
      (by-id (item "id")) (array/push built (edited-fragment (by-id (item "id")) item))))
  (def out @[])
  (var placed false)
  (each f frags
    (if (covered? f)
      (unless placed (set placed true) (array/concat out built))
      (do
        # Nothing of the covered span is left: the items go where it ended.
        (when (and (not placed) (when-let [n (id-position (f 2))] (> n source)))
          (set placed true)
          (array/concat out built))
        (array/push out f))))
  (unless placed (array/concat out built))
  out)

(defn- paired
  "FRAGMENTS as messages: every call answered before anything else follows
  it, no answer without its call, a note between a call and its answers
  after them, fragments of one role run together."
  [frags dropped-results]
  (def msgs @[])
  (def open @[])
  (def held @[])
  (defn push [role blocks]
    (if (and (not (empty? msgs)) (= role ((last msgs) "role")) (not= role "assistant"))
      (array/concat ((last msgs) "content") blocks)
      (array/push msgs @{"role" role "content" (array ;blocks)})))
  (defn release [] (each f held (push (f 0) (f 1))) (array/clear held))
  (defn answer-open []
    (unless (empty? open)
      (push "tool" (seq [[id name] :in open]
                     @{"type" "tool_result" "id" id "name" name "is_error" true
                       "text" (if (dropped-results id) "[result not in context]"
                                "[no result: the turn ended before this call finished]")}))
      (array/clear open))
    (release))
  (each f frags
    (def [role blocks] f)
    (cond
      (= role "tool")
      (let [b (first blocks)
            at (find-index |(= (b "id") ($ 0)) open)]
        (when at
          (array/remove open at)
          (push "tool" blocks)
          (when (empty? open) (release))))
      (and (not (empty? open)) (= :note (get f 4))) (array/push held f)
      (do (answer-open)
        (push role blocks)
        (when (= role "assistant")
          (each b blocks (when (= "tool_call" (b "type")) (array/push open [(b "id") (b "name")])))))))
  (answer-open)
  msgs)

(defn messages
  "The conversation of SID as canonical messages."
  [st sid &opt opts]
  (def [frags _] (fragments st sid))
  (def edit (edit-fact st sid))
  (def results (tabseq [f :in frags :when (= "tool" (f 0))] ((first (f 1)) "id") true))
  (def frags (if edit (apply-edit frags edit) frags))
  (def kept (tabseq [f :in frags :when (= "tool" (f 0))] ((first (f 1)) "id") true))
  (paired frags (tabseq [[id _] :pairs results :when (not (kept id))] id true)))

# ------------------------------------------------------------ the editor
#
# Port of src/engine/working-context.lisp's edit named by seq.  Every tool
# result the model reads ends with [seq N], the log position of its fact.
# (context :drop SPANS :keep IDS :note TEXT) edits the context the next
# model request reads: :drop names the blocks that go -- true for every
# block, a seq, an id ("n1" a note, "57" a message), a '(FROM .. TO) span of
# seqs, or a list of them -- :keep the ones held back from the drop, :note
# the model's own words at the end.  One context.edited fact, turn-scoped,
# records what the covered history now reads; the log itself is never
# edited, a dropped block's (recall-entry N) reads it back, and a rewind
# past the turn that edited takes the edit back with it.

(def contract
  "The fact an accepted edit leaves, turn-scoped. START and SOURCE are the
  first and newest log positions the edit covered; ITEMS what that history
  now reads, in order -- {id} a message kept as it is, {id calls} an
  assistant message with only those of its calls, {note} the model's own
  words -- and FIRST-CHANGE the first item that differs from what it read
  before. The counts are the receipt."
  {"context.edited" ["start" "source" "previous" "items" "first-change"
                     "kept" "edited" "removed" "notes" "restored" "chars-before" "chars-after"]})

(defn- open-round-start
  "How many of FRAGS come before the round still running -- the last
  assistant fragment whose calls are not all answered -- or all of them."
  [frags]
  (def last-call (find-index |(and (= "assistant" ($ 0)) (not (empty? (call-ids ($ 1)))))
                             (reverse frags)))
  (if (nil? last-call) (length frags)
    (let [at (- (length frags) 1 last-call)
          answered (tabseq [f :in (array/slice frags (inc at)) :when (= "tool" (f 0))] ((first (f 1)) "id") true)]
      (if (all answered (call-ids ((frags at) 1))) (length frags) at))))

(defn- blocks-of
  "The editable blocks of FRAGS, the projected history: [ID KIND FRAG CARRIER]
  -- a note \"nN\", a user ask, an assistant's text, a tool result -- with
  the user asks of PROTECTED turns left out."
  [frags protected]
  (def out @[])
  (var notes 0)
  (def carrier-of @{})
  (each f frags
    (def [role blocks id t] f)
    (cond
      (= :note (get f 4)) (array/push out [(string "n" (++ notes)) "note" f nil])
      (nil? id) nil
      (= role "user") (unless (protected t) (array/push out [id "user" f nil]))
      (= role "assistant")
      (do (each c (call-ids blocks) (put carrier-of c id))
        (array/push out [id "assistant" f nil]))
      (= role "tool") (array/push out [id "tool" f (carrier-of ((first blocks) "id"))])))
  out)

(defn seq-predicate
  "SPEC, the blocks :drop or :keep (WHAT) names -- true for every block, a
  seq, an id, a '(FROM .. TO) span, or a list of them -- as a predicate
  over a block's id."
  [spec what]
  (defn malformed [entry]
    (error (string "context: " what " takes true, seqs, ids or '(from .. to) spans, not " (string/format "%j" entry))))
  (defn span? [x] (and (indexed? x) (= 3 (length x)) (= '.. (x 1))))
  (cond
    (= spec true) (fn [_] true)
    (nil? spec) (fn [_] false)
    (do
      (def ids @[])
      (def spans @[])
      (defn span [a b]
        (unless (and (int? a) (int? b)) (malformed [a '.. b]))
        (array/push spans [(min a b) (max a b)]))
      (each entry (if (and (indexed? spec) (not (span? spec))) spec [spec])
        (cond (int? entry) (span entry entry)
              (string? entry) (array/push ids entry)
              (span? entry) (span (entry 0) (entry 2))
              (and (indexed? entry) (= 2 (length entry))) (span (entry 0) (entry 1))
              (malformed entry)))
      (fn [id]
        (and (string? id)
             (or (truthy? (index-of id ids))
                 (when-let [n (id-position id)]
                   (truthy? (some (fn [[a b]] (<= a n b)) spans)))))))))

(defn- running-turn
  "The turn of SID running now: the newest turn.started with no end after it."
  [st sid]
  (var t nil)
  (each e (store/session-events st sid)
    (case (e "type")
      "turn.started" (set t (e "turn_id"))
      "turn.completed" (when (= t (e "turn_id")) (set t nil))
      "turn.failed" (when (= t (e "turn_id")) (set t nil))
      "turn.cancelled" (when (= t (e "turn_id")) (set t nil))))
  t)

(defn- item-of
  "The item FRAG reads as in an edit: the one an earlier edit built it from,
  else {id}, a message kept as it is."
  [frag]
  (def i (get frag 4))
  (if (table? i) i @{"id" (frag 2)}))

(defn edit-context
  "Edit SID's context as (context :drop :keep :note) does: write one
  context.edited fact and answer what the next model request will take."
  [st sid &named drop keep note]
  (def drop? (seq-predicate (or drop (and keep true)) ":drop"))
  (def keep? (seq-predicate keep ":keep"))
  (def note (when (and (string? note) (not (util/blank? note))) (string/trim note)))
  (when (and note (not (string? note))) (error "context: :note is your own words, a string"))
  (def [raw _] (fragments st sid))
  (def previous (edit-fact st sid))
  (def frags (if previous (apply-edit raw previous) raw))
  (def turn (running-turn st sid))
  (def covered (array/slice frags 0 (open-round-start frags)))
  (def blocks (blocks-of covered (if turn {turn true} {})))
  (def positions (seq [f :in covered :let [n (id-position (f 2))] :when n] n))
  (def start (if (empty? positions) 0 (min ;positions)))
  (def source (if (empty? positions) 0 (max ;positions)))
  (def gone @{})
  (def dropped @[])
  (each [id kind f] blocks
    (when (and (drop? id) (not (keep? id)))
      (put gone f true)
      (array/push dropped id)))
  # A tool block takes its call with it; an assistant message keeps the
  # calls whose results stayed, and leaves when it has neither text nor calls.
  (def cut-calls @{})
  (each [id kind f] blocks
    (when (and (= kind "tool") (gone f)) (put cut-calls ((first (f 1)) "id") true)))
  (def items @[])
  (var kept 0)
  (each f covered
    (cond
      (= :note (get f 4)) (unless (gone f) (++ kept) (array/push items @{"note" (string/slice ((first (f 1)) "text") (inc (length note-label)))}))
      (nil? (f 2)) nil
      (= "assistant" (f 0))
      (let [item (table/clone (item-of f))
            calls (filter |(not (cut-calls $)) (call-ids (f 1)))
            text-gone (gone f)
            has-text (not (util/blank? (text-of-blocks (f 1))))]
        (when (not= (length calls) (length (call-ids (f 1)))) (put item "calls" calls))
        (when (and text-gone has-text) (put item "text" ""))
        (when (or (and has-text (not text-gone)) (not (empty? calls)))
          (unless text-gone (++ kept))
          (array/push items item)))
      (unless (gone f) (++ kept) (array/push items (item-of f)))))
  (when note (array/push items @{"note" note}))
  (def before (seq [f :in covered :when (or (= :note (get f 4)) (f 2))]
                (if (= :note (get f 4)) {"note" (string/slice ((first (f 1)) "text") (inc (length note-label)))} (item-of f))))
  (def first-change (or (find-index identity (map |(not (deep= (get before $) (get items $))) (range (max (length before) (length items))))) (length items)))
  (def chars-before (length (json/encode (map |($ 1) covered))))
  (def payload @{"start" start "source" source "previous" (if previous (previous "seq") 0)
                 "items" items "first-change" first-change
                 "kept" kept "edited" 0 "removed" (length dropped) "notes" (if note 1 0) "restored" 0
                 "chars-before" chars-before
                 "chars-after" (- chars-before (length (json/encode (seq [[_ _ f] :in blocks :when (gone f)] (f 1)))))})
  (when (or (not (empty? dropped)) note)
    (store/append st sid "context.edited" payload :turn-id turn))
  (string "context edit staged: " (length dropped) " block" (if (= 1 (length dropped)) "" "s") " dropped"
          (cond (empty? dropped) ""
                (<= (length dropped) 12) (string " (" (string/join dropped ", ") ")")
                (string " (" (first dropped) " … " (last dropped) ")"))
          ", " kept " kept" (if note ", your note at the end" "")
          "; the next model request takes it"))

(defn estimate-tokens [x]
  (math/ceil (/ (length (json/encode x)) 4)))

(defn window [] (or (config/get-in ["context" "window"]) 200000))

(registry/defl evict-for-budget
  "Turns of SID to evict so the context fits the window: oldest first,
  never the running one. Returns the turn ids."
  [st sid running-turn budget]
  (def events (store/session-events st sid))
  (def evicted (evicted-turns events))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def order (filter |(and (not= $ running-turn) (not (evicted $)) (visible $)) (turn-order events)))
  (def sizes @{})
  (each e events
    (when-let [t (e "turn_id")]
      (when (visible t)
        (put sizes t (+ (or (sizes t) 0) (estimate-tokens (e "payload")))))))
  (var total (sum (map |(or (sizes $) 0) (keys sizes))))
  (def out @[])
  (each t order
    (when (> total budget)
      (array/push out t)
      (-= total (or (sizes t) 0))))
  out)

(defn recall-entry
  "The fact at log position N, whole."
  [st n]
  (def e (store/event st n))
  (unless e (error (string "no fact at position " n)))
  (def p (e "payload"))
  (case (e "type")
    "turn.input_committed" (string/join (seq [b :in (p "content") :when (b "text")] (b "text")) "\n")
    "turn.assistant_message_completed" (string/join (seq [b :in (or (p "blocks") [])]
                                                      (case (b "type")
                                                        "text" (b "text")
                                                        "tool_call" (string "[eval]\n" (get-in b ["input" "form"] (json/encode (b "input"))))
                                                        "")) "\n")
    "turn.tool_result" (p "result")
    (json/encode e 2)))

# ------------------------------------------------------ the context.txt file
#
# Port of working-context.lisp's file: (context) writes the session's
# context.txt, a block per message of the retained history under a
# [[m:NONCE ID KIND NAME]] header, ID the log position it stands for, and
# beside it the record of what each block was (context.export.json).  The
# next model-request boundary (sync-workspace, called by the turn loop)
# compares the file with the record block by block and one context.edited
# fact says what that history now reads: messages kept as they are, kept
# with their text, calls or arguments changed, the model's own notes, and
# removed messages whose header was written back.  The receipt is written
# beside the file (context.receipt.txt; a refusal also keeps the refused
# file as context.rejected.txt) and reaches the model in the turn.

(defn- short-digest [text] (string/slice (util/sha256-hex text) 0 16))

(defn- body-digest
  "BODY's digest as blocks compare: blank space at its end does not count."
  [body]
  (short-digest (string/trimr body)))

(defn context-file
  "SID's working copy: store- and session-local, no project file claimed."
  [sid]
  (paths/home "context" (short-digest (get (organism/store) :path ""))
              (short-digest sid) "context.txt"))

(defn- sibling [path name] (util/path-join (util/dirname path) name))
(defn- record-file [sid] (sibling (context-file sid) "context.export.json"))

(defn- without-seq-line
  "TEXT without the [seq N] line a result ends with: its header names it."
  [text]
  (def m (peg/match ~(* (<- (to (* "\n[seq " :d+ "]" -1))) "\n[seq " :d+ "]" -1) text))
  (if m (m 0) text))

(defn- one-line [s] (string/join (filter |(not (empty? $)) (string/split "\n" (string s))) " "))

(defn- tool-text [f] (string/join (seq [b :in (f 1) :when (b "text")] (b "text")) ""))

(def- file-guide
  "the first line's guide to an edit"
  " · keep a block's [[m:%s …]] line to keep that message as it is; delete the block to drop it; edit its text to change it; text under a [[note]] line, or added after a block, is your note; write a removed block's header back to restore it")

(defn render-context
  "[TEXT RECORD]: SID's retained history as context.txt reads it, a block a
  message, and the record of what each block was. The running round's
  open calls stay out, and the running turn's own ask is protected: an edit
  keeps them where they stand."
  [st sid]
  (def [raw _] (fragments st sid))
  (def previous (edit-fact st sid))
  (def frags (if previous (apply-edit raw previous) raw))
  (def covered (array/slice frags 0 (open-round-start frags)))
  (def turn (running-turn st sid))
  (def nonce (string/slice (util/sha256-hex (string sid " " (util/monotonic) " " (math/random))) 0 6))
  (def items @[])
  (def protected @[])
  (def blocks @{})
  (def calls @{})
  (def out @"")
  (var notes 0)
  (var source 0)
  (var start nil)
  (defn emit [id kind name text & fields]
    (buffer/push out "[[m:" nonce " " id " " kind (if name (string " " name) "") "]]\n" text "\n")
    (put blocks id (table "kind" kind "digest" (body-digest text) "length" (length text)
                          "item" (dec (length items)) ;fields)))
  (each f covered
    (def [role bs id t] f)
    (when-let [n (id-position id)]
      (set source (max source n))
      (set start (if start (min start n) n)))
    (cond
      (= :note (get f 4))
      (let [text (string/slice (tool-text f) (inc (length note-label)))]
        (array/push items @{"note" text})
        (emit (string "n" (++ notes)) "note" nil text))
      (nil? id) nil
      (do
        (array/push items (item-of f))
        (case role
          "user" (if (= t turn) (array/push protected id) (emit id "user" nil (text-of-blocks bs)))
          "assistant"
          (let [ids (call-ids bs) text (text-of-blocks bs)]
            (each b bs
              (when (= "tool_call" (b "type"))
                (put calls (b "id") [id (b "name") (one-line (json/encode (or (b "input") {})))])))
            (if (empty? text)
              (put blocks id @{"kind" "assistant" "item" (dec (length items)) "calls" ids "text" false})
              (emit id "assistant" nil text "calls" ids "text" true)))
          "tool"
          (let [call ((first bs) "id")]
            (when-let [[carrier name args] (calls call)]
              (def result (without-seq-line (tool-text f)))
              (emit id "tool" name (string "→ " args "\n" result)
                    "carrier" carrier "call" call "args" args "result" (body-digest result))))))))
  (def text (string "[[context " nonce "]]" (string/format file-guide nonce) "\n" out))
  [text @{"nonce" nonce "start" (or start 0) "source" source
          "revision" (if previous (string (previous "seq")) "")
          "head" (checkpoint/head-stamp st sid)
          "file" (short-digest text) "chars" (length text)
          "items" items "protected" protected "blocks" blocks}])

(defn export-context-file
  "Write SID's context.txt and the record of what it says, unless the file
  holds an edit the next model request has not taken yet. Returns its path."
  [st sid]
  (def path (context-file sid))
  (def record (try (json/decode (slurp (record-file sid))) ([_] nil)))
  (unless (and record (util/file? path)
               (not= (short-digest (slurp path)) (record "file")))
    (def [text record] (render-context st sid))
    (util/mkdirp (util/dirname path))
    (util/write-atomic (record-file sid) (json/encode record))
    (util/write-atomic path text)
    (os/chmod path 8r600)
    (os/chmod (record-file sid) 8r600))
  path)

(defn context-blocks
  "TEXT, an edited context.txt, after its first line as blocks [ID KIND NAME
  BODY]: one per header line [[m:NONCE ID KIND NAME]] with the lines under it,
  and [nil \"note\" nil BODY] for a [[note]] line's and for text above the
  first header."
  [text nonce]
  (def marker (string "[[m:" nonce " "))
  (def blocks @[])
  (var head [nil "note" nil])
  (def lines @[])
  (defn close [] (array/push blocks [;head (string/join lines "\n")]) (array/clear lines))
  (each line (slice (string/split "\n" text) 1)
    (def line (string/trimr line "\r"))
    (cond
      (and (string/has-prefix? marker line) (string/has-suffix? "]]" line))
      (do (close)
        (def parts (string/split " " (string/slice line (length marker) -3)))
        (set head [(get parts 0) (get parts 1) (get parts 2)]))
      (= "[[note]]" (string/trim line)) (do (close) (set head [nil "note" nil]))
      (array/push lines line)))
  (close)
  (filter |(not (and (nil? ($ 0)) (util/blank? ($ 3)))) blocks))

(defn- merge-by-order
  "ELEMENTS, in their order, with ENTRIES -- [ORDER ELEMENT] pairs, ORDER
  ascending -- among them: each entry before the first element of a greater
  order and the notes that lead up to it, the rest at the end. ORDER-OF
  answers an element's order, nil for a note."
  [elements order-of entries]
  (def out @[])
  (def pending (array ;entries))
  (defn flush [bound]
    (while (and (not (empty? pending)) (or (nil? bound) (< ((first pending) 0) bound)))
      (array/push out ((first pending) 1))
      (array/remove pending 0)))
  (eachp [i e] elements
    (flush (or (order-of e) (some order-of (array/slice elements (inc i)))))
    (array/push out e))
  (flush nil)
  out)

(defn- edited-items
  "[ITEMS FIRST-CHANGE COUNTS]: BLOCKS, the edited file, against RECORD, the
  export it was edited from, as the items of a context.edited fact over RAW,
  the history's fragments; FIRST-CHANGE nil when nothing changed."
  [record blocks raw]
  (def exported (record "blocks"))
  (def current (record "items"))
  (def start (record "start"))
  (def source (record "source"))
  (def raw-by-id @{})
  (eachp [order f] raw
    (when-let [n (id-position (f 2))]
      (when (<= start n source) (put raw-by-id (f 2) [order f]))))
  (defn order [id] (get-in raw-by-id [id 0]))
  (defn raw-of [id] (get-in raw-by-id [id 1]))
  (defn current-item [entry] (table/clone (current (entry "item"))))
  (defn same? [digest body] (= digest (body-digest body)))
  (def out @[])          # [:note TEXT] [:item ITEM ORDER BODY CARRIER] [:carrier ID]
  (def carriers @{})     # id -> @[ITEM KEPT-CALLS TEXT-SEEN]
  (def seen @{})
  (def restores @[])
  (var kept 0) (var edited 0) (var notes 0)
  (defn note [text]
    (unless (util/blank? text)
      (++ notes)
      (array/push out [:note (string/trim text "\r\n")])))
  (defn carrier [id]
    (or (carriers id)
        (let [c @[(if-let [entry (exported id)] (current-item entry) @{"id" id}) @[] false]]
          (array/push out [:carrier id])
          (put carriers id c)
          c)))
  (defn without-edit-line [text id]
    (def line (string "\n" (string/format edited-result-line id)))
    (if (string/has-suffix? line text) (string/slice text 0 (- (length text) (length line))) text))
  (defn exported-block [id kind body]
    (def entry (exported id))
    (def len (entry "length"))
    (def added (and (> (length body) len)
                    (same? (entry "digest") (string/slice body 0 len))
                    (string/slice body len)))
    (def body (if added (string/slice body 0 len) body))
    (def same (same? (entry "digest") body))
    (if same (++ kept) (++ edited))
    (cond
      (and (not same) (index-of kind ["note" "user"])) (note body)
      (= kind "note") (array/push out [:note ((current-item entry) "note")])
      (= kind "user") (array/push out [:item (current-item entry) (order id) body nil])
      (= kind "assistant")
      (let [c (carrier id)]
        (put c 2 true)
        (unless same (put (c 0) "text" body)))
      (let [c (carrier (entry "carrier"))
            call (entry "call")
            arrow (string/has-prefix? "→ " body)
            nl (string/find "\n" body)
            args (if arrow (string/slice body (length "→ ") (or nl (length body))) (entry "args"))
            result (cond (not arrow) body nl (string/slice body (inc nl)) "")]
        (array/push (c 1) call)
        (unless (= args (entry "args"))
          (unless ((c 0) "args") (put (c 0) "args" @{}))
          (put ((c 0) "args") call args))
        (array/push out [:item (if (same? (entry "result") result)
                                 (current-item entry)
                                 @{"id" id "text" (without-edit-line result id)})
                         (order id) result (entry "carrier")])))
    (when added (note added)))
  (defn issuer [id]
    (def call ((first ((raw-of id) 1)) "id"))
    (some (fn [[other [_ f]]] (when (index-of call (call-ids (f 1))) other)) (pairs raw-by-id)))
  (defn finished [id item]
    (def f (raw-of id))
    (def text (text-of-blocks (f 1)))
    (when (= (item "text") text) (put item "text" nil))
    (when (deep= (tuple ;(or (item "calls") [])) (tuple ;(call-ids (f 1)))) (put item "calls" nil))
    (when (and (item "args") (empty? (item "args"))) (put item "args" nil))
    (unless (and (util/blank? (if (nil? (item "text")) text (item "text")))
                 (empty? (if (nil? (item "calls")) (call-ids (f 1)) (item "calls"))))
      item))
  (each [id kind _ body] blocks
    (def entry (and id (exported id)))
    (cond
      (and entry (not (seen id)) (= kind (entry "kind"))
           (or (not= kind "assistant") (entry "text")))
      (do (put seen id true) (exported-block id kind body))
      (and id (raw-of id) (not entry) (not (seen id)))
      # a removed message's header written back: it returns where it stood
      (do (put seen id true) (array/push restores id) (note body))
      (note body)))
  # carriers: the text a block removed, the calls whose blocks stayed
  (def placed @[])
  (def dropped @[])
  (def resolved @[])
  (each entry out
    (if (= :carrier (entry 0))
      (let [id (entry 1)
            state (carriers id)
            item (state 0)
            ex (exported id)
            shown (or (ex "calls") [])
            stayed (filter |(index-of $ (state 1)) shown)]
        (when (and (ex "text") (not (state 2))) (put item "text" ""))
        (unless (deep= (tuple ;stayed) (tuple ;shown)) (put item "calls" stayed))
        (if (and (raw-of id) (finished id item))
          (array/push resolved [:item item (order id) (item "text") nil])
          (array/push dropped id)))
      (array/push resolved entry)))
  (def present @{})
  (each e resolved (when (= :item (e 0)) (put present ((e 1) "id") true)))
  (defn place [id item]
    (unless (or (present id) (nil? (order id)))
      (put present id true)
      (array/push placed [(order id) [(order id) item]])))
  (each id restores
    (def f (raw-of id))
    (case (f 0)
      "tool"
      (when-let [iss (issuer id)]
        (def call ((first (f 1)) "id"))
        (def state (carriers iss))
        (if (and state (not (index-of iss dropped)))
          (when-let [cs ((state 0) "calls")]
            (put (state 0) "calls" (filter |(or (= $ call) (index-of $ cs)) (call-ids ((raw-of iss) 1)))))
          (when-let [item (finished iss @{"id" iss "text" "" "calls" @[call]})]
            (place iss item)))
        (place id @{"id" id}))
      "user" (place id @{"id" id})
      "assistant" (place id @{"id" id})))
  (each id (or (record "protected") [])
    (when (raw-of id) (place id @{"id" id})))
  # Kept messages stay in log order: one moved behind a later one is read
  # as a note in the place it was moved to.
  (def elements @[])
  (var last-order -1)
  (each [kind item ord body carrier] resolved
    (cond
      (= kind :note) (array/push elements [nil @{"note" item}])
      (or (nil? ord) (index-of carrier dropped) (<= ord last-order))
      (do (when (and body (not (util/blank? body)))
            (++ notes)
            (array/push elements [nil @{"note" body}]))
        (when (and ord (carriers (item "id"))) (array/push dropped (item "id"))))
      (do (set last-order ord) (array/push elements [ord item]))))
  (def items (map |($ 1) (merge-by-order elements |($ 0) (sort-by |($ 0) placed))))
  (defn canonical [x] (json/decode (json/encode x)))
  (def first-change
    (or (find-index identity (map |(not (deep= (canonical $0) (canonical $1))) items current))
        (when (not= (length items) (length current)) (min (length items) (length current)))))
  [items first-change
   @{"kept" kept "edited" edited "notes" notes "restored" (length restores)
     "removed" (count (fn [[id entry]] (and (not (seen id))
                                            (or (not= "assistant" (entry "kind")) (entry "text"))))
                      (pairs exported))}])

(defn token-count
  "Compact token count: plain below 1000, tenth-precision k to a million,
  tenth-precision M past it, a trailing .0 dropped (upstream's format-token-count)."
  [value]
  (defn tenths [unit suffix]
    (def t (math/floor (/ (+ (* value 10) (math/floor (/ unit 2))) unit)))
    (string (math/floor (/ t 10)) (if (pos? (% t 10)) (string "." (% t 10)) "") suffix))
  (cond (< value 1000) (string value)
        (< value 999950) (tenths 1000 "k")
        (tenths 1000000 "M")))

(defn- edit-receipt
  "What the model reads of an accepted edit."
  [counts first-change total before after]
  (string "context edit accepted: " (counts "kept") " kept · " (counts "edited") " edited · "
          (counts "removed") " removed · " (counts "notes") " note" (if (= 1 (counts "notes")) "" "s")
          (if (pos? (counts "restored")) (string " · " (counts "restored") " restored") "")
          "; editable text ~" (token-count (math/ceil (/ before 4))) " → ~" (token-count (math/ceil (/ after 4)))
          " tokens; "
          (if (zero? first-change)
            "it changes from the first message, so the history after the system prompt is sent uncached once"
            (string "the first " first-change " of " total " messages are unchanged, so the cached prefix holds through them"))))

(defn- accept-context-edit
  "TEXT, context.txt as the model left it, against RECORD, the export it came
  from, as one context.edited fact of turn TID. Returns the receipt."
  [st sid tid record text]
  (def revision (edit-fact st sid))
  (def nonce (record "nonce"))
  (unless (string/has-prefix? (string "[[context " nonce "]]") text)
    (error (string "context: the first line, [[context " nonce "]] …, names the export this file came from; keep it")))
  (unless (= (record "revision") (if revision (string (revision "seq")) ""))
    (error "context: another edit was taken after this file was written; (context) writes the current one"))
  (unless (= (record "head") (checkpoint/head-stamp st sid))
    (error "context: the session moved to another branch after this file was written"))
  (def [raw _] (fragments st sid))
  (def [items first-change counts] (edited-items record (context-blocks text nonce) raw))
  (if (nil? first-change)
    "context edit changed nothing; context.txt is written afresh"
    (do
      (store/append st sid "context.edited"
                    (merge @{"start" (record "start") "source" (record "source")
                             "previous" (if revision (revision "seq") 0)
                             "items" items "first-change" first-change
                             "chars-before" (record "chars") "chars-after" (length text)}
                           counts)
                    :turn-id tid)
      (edit-receipt counts first-change (length items) (record "chars") (length text)))))

(defn sync-workspace
  "At a model-request boundary of turn TID: take the edit SID's context.txt
  holds, or refuse it with the reason, and write the file afresh either way.
  Returns the receipt the model reads, or nil when the file holds no edit."
  [st sid tid]
  (def path (context-file sid))
  (when (and (util/file? path) (util/file? (record-file sid)))
    (def text (string (slurp path)))
    (var rejected nil)
    (def receipt
      (try
        (let [record (json/decode (slurp (record-file sid)))]
          (unless (= (short-digest text) (record "file"))
            (accept-context-edit st sid tid record text)))
        ([e] (set rejected text) (string "context edit rejected: " (if (string? e) (string/replace "context: " "" e) e)))))
    (when receipt
      (when rejected (util/write-atomic (sibling path "context.rejected.txt") rejected))
      (util/write-atomic (sibling path "context.receipt.txt") receipt)
      (unless (= text (string (slurp path)))
        (error "context: concurrent file write; working copy left intact"))
      (os/rm path)
      (export-context-file st sid)
      receipt)))

(defn context
  "(context) answers this session's context.txt path, written from your
  context as it stands unless it holds an edit the next model request has
  not taken yet: a block per message under its [[m:NONCE ID KIND NAME]]
  line. Keep a block's line to keep the message, delete the block to drop
  it, edit its text to change it, write text under a [[note]] line for a
  note, write a removed block's header back to restore it; the next model
  request takes the edit and says what it kept, changed and removed.
  (context :drop SPANS :keep IDS :note TEXT): edit your context without
  the file and without losing anything. DROP names the blocks that go -- true for every block, or
  seqs and '(FROM .. TO) spans of the seq every tool result ends with, or
  ids (\"n1\" a note) -- KEEP the seqs held back from the drop, NOTE your
  note at the end, alone when nothing else changes. The next model request
  reads it; (recall-entry N) reads a dropped block back."
  [&named drop keep note]
  (def sid (get (dyn :nc/ctx) :session-id))
  (unless (and sid (organism/state :store)) (error "context: requires a durable session"))
  (if (or drop keep note)
    (edit-context (organism/store) sid :drop drop :keep keep :note note)
    (export-context-file (organism/store) sid)))

(evolve/expose 'context context (get (dyn 'context) :doc))

# ------------------------------------------------------------ /context
#
# Port of src/tui/commands/context-view.lisp's breakdown and headless arm:
# the window split into its parts -- the standing prompt, the tools, the
# history -- each estimated from what the next request would carry and
# scaled to the newest round's measured prompt when one stands (a round
# measured before the newest eviction counts turns the window no longer
# holds, so the estimate stands in until the next round reports).
# Narrowed: this organism's prompt has no skills-and-memories index part
# and no [[note]] part of its own (both are inside the standing prompt or
# the history here), and the window is the configured one or the default
# -- it learns none from provider refusals.

(def eviction-trigger-ratio
  "The share of the window past which a round evicts (turn.janet's budget)."
  0.8)

(def context-parts
  "The parts /context splits the window into, as [key label tone]."
  [[:prompt "standing prompt" "context-prompt"] [:tools "tools" "context-tools"] [:history "history" "thought"]])

(defn- turn-units
  "SID's retained turns, in the order they end, each @{:turn-id :number
  :tokens :prompt :terminal}: the units an eviction takes, oldest first."
  [st sid running]
  (def events (store/session-events st sid))
  (def evicted (evicted-turns events))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def order (turn-order events))
  (def sizes @{})
  (def prompts @{})
  (def ended @{})
  (each e events
    (when-let [t (e "turn_id")]
      (when (visible t)
        (put sizes t (+ (or (sizes t) 0) (estimate-tokens (e "payload"))))
        (case (e "type")
          "turn.started" (unless (prompts t) (put prompts t (let [i (get-in e ["payload" "input"])] (if (string? i) i ""))))
          "turn.completed" (put ended t true)
          "turn.failed" (put ended t true)
          "turn.cancelled" (put ended t true)))))
  (seq [[i t] :pairs order :when (and (visible t) (not (evicted t)))]
    @{:turn-id t :number (inc i) :tokens (or (sizes t) 0) :prompt (or (prompts t) "")
      :terminal (and (ended t) (not= t running))}))

(defn- usage-occupancy [p]
  (+ (or (p "input-tokens") 0) (or (p "cached-input-tokens") 0) (or (p "cache-write-tokens") 0)))

(defn context-rounds
  "SID's provider rounds, oldest first, each [tokens evicted-before]: the
  prompt the round placed in the window and whether an eviction moved the
  floor since the round before.  The second value: an eviction no round
  has followed yet."
  [st sid]
  (def rounds @[])
  (var pending false)
  (each e (store/session-events st sid)
    (case (e "type")
      "context.evicted" (set pending true)
      "turn.usage" (let [p (e "payload")]
                     (unless (p "voided")
                       (def tokens (usage-occupancy p))
                       (when (pos? tokens) (array/push rounds [tokens pending]) (set pending false))))))
  [rounds pending])

(defn context-breakdown
  "SID's window split into CONTEXT-PARTS: @{:total :estimated :parts
  :units}, SYSTEM the standing prompt and TOOLS the specs the next request
  carries, RUNNING the turn in flight.  nil when there is nothing to
  estimate."
  [st sid system tools &opt running]
  (def units (turn-units st sid running))
  (def standing (estimate-tokens (or system "")))
  (def tool-sizes (seq [t :in (or tools [])] [(or (t "name") "tool") (estimate-tokens t)]))
  (def tools-total (sum (map |($ 1) tool-sizes)))
  (def history (sum (map |($ :tokens) units)))
  (def estimate (+ standing tools-total history))
  (when (pos? estimate)
    (def events (store/session-events st sid))
    (def newest (last (filter |(and (= "turn.usage" ($ "type")) (not (get-in $ ["payload" "voided"]))
                                 (pos? (usage-occupancy ($ "payload")))) events)))
    (def evicted-after (and newest (find |(and (= "context.evicted" ($ "type")) (> ($ "seq") (newest "seq"))) events)))
    (def measured (and newest (not evicted-after) (usage-occupancy (newest "payload"))))
    (def total (if measured measured estimate))
    (def factor (/ total estimate))
    (defn scaled [n] (math/round (* factor n)))
    (def scaled-units (seq [u :in units] (merge u {:tokens (scaled (u :tokens))})))
    (def prompt-s (scaled standing))
    (def tools-s (scaled tools-total))
    @{:total total :estimated (not measured) :units scaled-units
      :parts @[@{:key :prompt :tokens prompt-s :items @[["standing prompt" prompt-s]]}
               @{:key :tools :tokens tools-s :items (seq [[n k] :in tool-sizes] [n (scaled k)])}
               @{:key :history :tokens (max 0 (- total prompt-s tools-s))
                 :items (seq [u :in scaled-units] [(u :prompt) (u :tokens)])}]}))

(defn context-window-view
  "[window grade]: the window the next request is held to and where it
  came from -- configured (context.window) or the default."
  []
  [(window) (if (config/get-in ["context" "window"]) "configured" "default")])

(defn- tokens-text [v]
  (def v (or v 0))
  (defn tenths-of [unit suffix]
    (def tenths (math/floor (/ (+ (* v 10) (math/floor (/ unit 2))) unit)))
    (string (math/floor (/ tenths 10)) (if (pos? (% tenths 10)) (string "." (% tenths 10)) "") suffix))
  (cond (< v 1000) (string/format "%d" v) (< v 999950) (tenths-of 1000 "k") (tenths-of 1000000 "M")))

(defn- percent-text [n whole]
  (if (and whole (pos? whole)) (string/format "%.1f%%" (* 100 (/ n whole))) "?"))

(defn context-summary
  "The line under /context's title => [text tone]: what it runs on, where
  the window came from and where eviction starts -- or, in the danger
  tone, that the next request evicts."
  [about grade window total]
  (def trigger (math/round (* 100 eviction-trigger-ratio)))
  (if (>= total (* window eviction-trigger-ratio))
    [(string "past the " trigger "% line: the next request evicts the oldest turns") :danger]
    [(string (if about (string about " · ") "") grade " window · evicts at " trigger "% ("
             (tokens-text (math/floor (* window eviction-trigger-ratio))) ")") :muted]))

(defn context-answer
  "/context's answer for SID => @{\"text\" ... \"context\" ...}: the
  occupancy readout, and the breakdown a shell draws its picker from.
  ARGS opens a part (prompt, tools, history) or `time', each round's
  prompt from the log.  ABOUT names the target."
  [st sid args &named system tools running about]
  (def asked (string/ascii-lower (string/trim (or args ""))))
  (def part (find |(= asked (string ($ 0))) context-parts))
  (def [window grade] (context-window-view))
  (def b (context-breakdown st sid system tools running))
  (def [rounds trailing] (context-rounds st sid))
  (def evictions (+ (count |($ 1) rounds) (if trailing 1 0)))
  (cond
    (not (or part (empty? asked) (= asked "time")))
    @{"text" "context: no part by that name; /context alone shows them all"}
    (= asked "time")
    @{"text" (if (empty? rounds) "no provider round in the log yet"
               (string (length rounds) " round" (if (= 1 (length rounds)) "" "s")
                       " · peak " (tokens-text (max ;(map first rounds)))
                       " · now " (tokens-text (if b (b :total) ((last rounds) 0)))
                       " · " evictions " eviction" (if (= 1 evictions) "" "s")))}
    (nil? b) @{"text" "nothing in the window yet"}
    (let [parts-json (seq [p :in (b :parts)]
                       @{"key" (string (p :key)) "label" ((find |(= (p :key) ($ 0)) context-parts) 1)
                         "tone" ((find |(= (p :key) ($ 0)) context-parts) 2)
                         "tokens" (p :tokens)
                         "items" (seq [[t n] :in (p :items)] @{"text" t "tokens" n})})
          units-json (seq [u :in (b :units)]
                       @{"turn_id" (u :turn-id) "number" (u :number) "tokens" (u :tokens)
                         "prompt" (u :prompt) "terminal" (truthy? (u :terminal))})
          [summary tone] (context-summary about grade window (b :total))
          mark (if (b :estimated) "~" "")
          data @{"total" (b :total) "estimated" (b :estimated) "window" window "grade" grade
                 "trigger_ratio" eviction-trigger-ratio "summary" summary "summary_tone" (string tone)
                 "rounds" (length rounds) "evictions" evictions
                 "parts" parts-json "units" units-json}]
      (if part
        (let [p (find |(= (string (part 0)) ($ "key")) parts-json)]
          @{"text" (string/join [(string (part 1) " · " (tokens-text (p "tokens")) "  " (percent-text (p "tokens") window))
                                 ;(seq [it :in (p "items")]
                                    (string "  " (or (util/first-line (it "text")) "(empty)") "  " (tokens-text (it "tokens"))))]
                                "\n")
            "context" data "part" (p "key")})
        (let [history (find |(= "history" ($ "key")) parts-json)
              units (b :units)
              cap (let [i (find-index |($ :terminal) (reverse units))] (if i (- (length units) i) 0))
              evictable (max 0 (min (dec (length units)) cap))]
          @{"text" (string "context" (if about (string " · " about) "") " · " sid "\n"
                           "occupancy: " mark (tokens-text (b :total)) " / " (tokens-text window)
                           " (" (percent-text (b :total) window) ") · free " (tokens-text (max 0 (- window (b :total))))
                           " (" grade ")" (if (b :estimated) " · no provider round yet, estimated from the record" "") "\n"
                           "parts: " (tokens-text (+ ((get (b :parts) 0) :tokens) ((get (b :parts) 1) :tokens))) " standing (prompt "
                           (tokens-text ((get (b :parts) 0) :tokens)) " · tools " (tokens-text ((get (b :parts) 1) :tokens)) ") · "
                           (tokens-text (history "tokens")) " history (" (length units) " turn" (if (= 1 (length units)) "" "s")
                           " kept) · evictable: " (if (pos? evictable) (string evictable " turns") "none"))
            "context" data})))))
