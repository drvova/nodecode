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
        (array/push out @["tool" [@{"type" "tool_result" "id" (p "call-id") "name" (p "tool-name")
                                    "text" (string (p "result") "\n" (seq-line (e "seq"))) "is_error" (p "failed")}] id t])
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

(defn- edited-fragment
  "FRAG as ITEM reads it: its calls cut to ITEM's \"calls\", its text to
  ITEM's \"text\"; FRAG itself when nothing changes."
  [frag item]
  (def calls (item "calls"))
  (def has-text (not (nil? (item "text"))))
  (if (not (or calls has-text)) frag
    (let [[role blocks id t] frag
          kept (seq [b :in blocks
                     :when (case (b "type")
                             "tool_call" (or (nil? calls) (index-of (b "id") calls))
                             "text" (not has-text)
                             true)]
                 b)
          text (item "text")
          blocks (if (and has-text (not (empty? text)))
                   [(if (= role "tool")
                      (merge (first blocks) {"text" (string text "\n" (seq-line id))})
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

(defn context
  "(context :drop SPANS :keep IDS :note TEXT): edit your context without
  losing anything. DROP names the blocks that go -- true for every block, or
  seqs and '(FROM .. TO) spans of the seq every tool result ends with, or
  ids (\"n1\" a note) -- KEEP the seqs held back from the drop, NOTE your
  note at the end, alone when nothing else changes. The next model request
  reads it; (recall-entry N) reads a dropped block back."
  [&named drop keep note]
  (def sid (get (dyn :nc/ctx) :session-id))
  (unless (and sid (organism/state :store)) (error "context: requires a durable session"))
  (unless (or drop keep note)
    (error "context: name the edit -- (context :drop '(12 .. 56) :keep [57] :note \"...\"); this port has no context.txt file to edit"))
  (edit-context (organism/store) sid :drop drop :keep keep :note note))

(evolve/expose 'context context (get (dyn 'context) :doc))
