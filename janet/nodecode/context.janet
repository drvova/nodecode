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
(import ./knowledge)
(import ./manual)
(import ./update)
(import ./activity)
(import ./provider)
(import ./slot)

(def- eviction-kind
  "The fact an eviction of whole turns is (upstream's session.context.evicted)."
  "session.context.evicted")

(def- eviction-kinds
  "Every kind an eviction of whole turns was written as: this port's logs
  before 0.9 named it context.evicted, and they still read."
  ["session.context.evicted" "context.evicted"])

(defn eviction-fact? "Whether E is an eviction of whole turns." [e]
  (truthy? (index-of (get e "type") eviction-kinds)))

(defn eviction-stands?
  "Whether E is an eviction of whole turns that holds on the head chain
  VISIBLE (a set of turn ids): the turn that evicted, when one did, and the
  turn it kept after the evicted ones are on it.  An /undo past the turn
  kept brings the evicted turns back, so the newest turn is never evicted."
  [e visible]
  (and (eviction-fact? e)
       (checkpoint/turn-visible? (e "turn_id") visible)
       (checkpoint/turn-visible? (get-in e ["payload" "retained-turn-id"]) visible)))

(defn harness-block
  "The exact injected shape of one harness section: TEXT verbatim under its
  NAME (upstream's HARNESS-SECTION-BLOCK)."
  [name text]
  (string "<harness key=\"" name "\">\n" text "\n</harness>"))

# --- the working directory's instructions --------------------------------
# The files ride instructions.janet, a slot the image carries packed until
# a turn first takes its prompt.

(def- instructions-slot
  (slot/declare "./instructions" ['instruction-files 'instructions-section 'operator-rules-section 'rules-refusal]))

(defn instruction-files
  "The instructions files a session in CWD reads, nearest first, each [PATH
  TEXT] (instructions.janet)."
  [cwd]
  ((slot/resolve instructions-slot 'instruction-files) cwd))

(defn instructions-section
  "FILES (instruction-files) as the `instructions' section [NAME TEXT], or
  nil when none is read (instructions.janet)."
  [files]
  ((slot/resolve instructions-slot 'instructions-section) files))

(defn- operator-rules-section
  "The home's AGENTS.md as the `operator-rules' section, or nil
  (instructions.janet)."
  []
  ((slot/resolve instructions-slot 'operator-rules-section)))

(defn rules-refusal
  "What the operator is told of PATH, a rules file whose text is TEXT, past
  the budget beside HELD bytes already read; nil when it fits
  (instructions.janet)."
  [path text &opt held]
  ((slot/resolve instructions-slot 'rules-refusal) path text held))

# --- the folder ------------------------------------------------------------

(def- folder-section
  "The `folder' section, over the session's directory and the home. Mutable material."
  "This session's folder is %s: the operator opened the session there, and it is what \"here\" means to them. sh runs in it, and the file verbs resolve a relative path against it. An image file you name in an answer as ![alt](path) is drawn in that answer for the operator. Your home, %s, holds your own config, memory and cells, not the operator's work.")

(def- guest-line
  "What a guest session's folder section adds: this port's guest sessions run
  their evals in a worker and keep nothing."
  "This is a guest session: eval runs in an isolated worker and nothing is kept.")

# --- the manual ------------------------------------------------------------

(def- help-section
  "The help section every session reads, over the topic lines. Mutable material."
  "The manual, read when a round needs it: (help :topic) answers one of these, the running cells' among them, and (help) indexes every verb.\n%s")

(defn help-topics
  "Every topic on the manual, [TOPIC SUMMARY TEXT] each: the core's, then
  the running cells'."
  []
  [;manual/topics ;(organism/state :help-topics)])

(defn- help-budget
  "The help section's budget in characters, help.hot_budget (8192); nil,
  every topic described, when the config holds a member of the wrong shape."
  []
  (def v (config/get-in ["help" "hot_budget"]))
  (cond (nil? v) 8192
        (and (int? v) (>= v 0)) v
        nil))

(defn help-topic-lines
  "One `  :topic - summary' line per topic. Within BUDGET characters, when
  one is given, every topic described when they all fit, else the first
  described while their lines and the names of the rest fit, the rest named
  on one `also:' line. The names always ride."
  [&opt budget]
  (def topics (help-topics))
  (def n (length topics))
  (defn topic-name [t] (if (keyword? t) (string ":" t) (string t)))
  (def lines (map |(string "  " (topic-name ($ 0)) " - " ($ 1) "\n") topics))
  (def names (map |(topic-name ($ 0)) topics))
  (defn size [upto]
    (+ (sum (map length (slice lines 0 upto)))
       (if (< upto n) (+ (if (pos? upto) 8 2) (- n upto) (sum (map length (slice names upto)))) 0)))
  (def described
    (if (or (nil? budget) (<= (size n) budget)) n
      (do (var k 0)
        (while (and (< (inc k) n) (<= (size (inc k)) budget)) (++ k))
        k)))
  (string (string/join (slice lines 0 described))
          (if (< described n)
            (string "  " (if (pos? described) "also: " "") (string/join (slice names described) " ") "\n")
            "")))

# --- the build ---------------------------------------------------------------

(defn- build-skew-text
  "The `build' live section: when this process runs from the installer's
  layout and the release `current' names is another -- what `nodecode
  --version' answers and the next start runs -- a line naming both; else nil."
  []
  (def current (and (update/installed-release-root) (update/current-label)))
  (when (and current (not= current (update/effective-label)))
    (string "This image runs nodecode " (update/effective-version) ". The install's current build is "
            (if-let [n (update/release-number current)] (string n "+" current) current)
            ": `nodecode --version' answers that one, and this image's next start runs it.")))

# --- the sections ------------------------------------------------------------

(defn- index-text
  "The index SESSION reads: what its conversation is pinned with; \"\" for a
  guest, who sees none of the operator's kept memories and skills."
  [session]
  (if (= "guest" (get session "kind")) ""
    (knowledge/knowledge-surface (get session "cwd"))))

(registry/defl harness-sections
  "The standing harness sections SESSION runs under, [NAME TEXT] each, in
  their order: a cell adds its own by hooking this; then the core projects
  the operator's rules, the folder, the instructions files and the manual,
  each replacing a section of its name; the index rides last."
  [session]
  @[])

(registry/defl live-sections
  "SESSION's live sections at a turn's start, [NAME TEXT] each: what no
  pin holds and each turn reads afresh -- the notice board, a build that is
  not the install's, a resumed turn's note. They reach the model as a
  <system-reminder> where they changed, never in the cached prefix. A cell
  with live material of its own hooks this."
  [session &opt turn]
  (def out @[])
  (when-let [board (organism/standing-notices-text)] (array/push out ["notices" board]))
  (when-let [build (try (build-skew-text) ([_] nil))] (array/push out ["build" build]))
  (when-let [note (and turn (get turn :resumed) (get-in turn [:resumed :note]))]
    (array/push out ["resumed" note]))
  out)

(defn- put-section
  "SECTIONS with SECTION, [NAME TEXT], in place of one of its name, or last."
  [sections section]
  (if section
    [;(filter |(not= (section 0) ($ 0)) sections) section]
    sections))

(defn- standing-sections
  "The standing sections SESSION runs under: the cells' (harness-sections),
  then the operator's rules, the folder, the instructions files and the
  manual's topic lines, and INDEX, the index's text, last."
  [session index]
  (def guest (= "guest" (get session "kind")))
  (def cwd (or (get session "cwd") (os/cwd)))
  (var sections (filter |(and (indexed? $) (= 2 (length $)) (string? ($ 1)))
                        (try (harness-sections session) ([e] (eprint "harness sections: " e) @[]))))
  (each projected [(unless guest (operator-rules-section))
                   ["folder" (string (string/format folder-section cwd (string/trimr (paths/home) "/"))
                                     (if guest (string " " guest-line) ""))]
                   (unless guest (instructions-section (instruction-files cwd)))
                   ["help" (string/format help-section (string/trimr (help-topic-lines (help-budget)) "\n"))]
                   (when index ["index" index])]
    (set sections (put-section sections projected)))
  sections)

(defn- kept-sections
  "SECTIONS as a prompt keeps them: an empty one dropped, as no block renders
  it, and each name once, its first standing."
  [sections]
  (def seen @{})
  (seq [s :in sections :when (and (not= "" (s 1)) (not (seen (s 0))))]
    (put seen (s 0) true)
    s))

# --- the system message and the head -----------------------------------------
# The system message is the harness's own voice: the base, where the session
# is, and a line per topic of what it can do.  Every other standing section
# is text the harness relays -- a repository's instructions file, an index
# the model's own keeps grew, a cell's standing rule -- and it rides the
# head of the conversation, one user message joined ahead of the first user
# message's own text.  Both are the cached prefix.

(def- system-section-names
  "The standing sections the system message carries; every other one rides
  the head message. Mutable material."
  ["folder" "help"])

(defn- overlay
  "BASE plus SECTIONS as harness blocks, each on a blank line; an empty
  section is no block."
  [base sections]
  (string base (string/join (seq [[name text] :in sections :when (not= "" text)]
                              (string "\n\n" (harness-block name text))))))

(defn- prompt-messages
  "[SYSTEM HEAD]: the system message's text -- BASE and the sections
  system-section-names names -- and the head message's text, the rest as
  harness blocks (\"\" for none)."
  [base sections]
  (def sys? |(index-of ($ 0) system-section-names))
  [(overlay base (filter sys? sections))
   (string/triml (overlay "" (filter |(not (sys? $)) sections)) "\n")])

(def- system-prompt-base
  ``You are Nodecode, a living agent: one long-running Janet process that rewrites itself.

You have one tool, `eval`. It evaluates Janet forms inside the running organism and returns one `=>` line per form. Everything is a form in an eval call: a shell command is (sh "cmd"), a file edit is (edit path old new), a new capability is a (defn ...).

What you define at top level -- defn, def, var, defmacro, define-hook -- goes live at once, in every attached client, and is kept in your layer: one file per definition, committed with git, loaded at every start. Redefining a shipped function replaces it through its binding, so code already running calls the new one. A redefinition of a function that is running right now is held until it returns once; if that first run fails the old one is restored.

Helpers inside eval: (sh cmd) (sh ["argv" ...]) (edit path old new) (write-file path text) (read-file path) (look image-path) ($ "name") for the call's `strings`, (help), (recall-entry N), (recall-log :match "text"), (fork "task" ...), (define-memory name "one sentence" :type :feedback "detail"), (define-skill name "one sentence" "procedure"), (index "text"), (cells), (generations), (held-definitions), (revert 'name), (forget name), (define-tool name description schema fn), (notice text).

Use `strings` for text with quotes, backslashes or newlines. A form that runs past yield_time_ms continues in the background; you are told when it exits. To run something in the background, give a short yield_time_ms rather than `&` or nohup: a detached job is not watched, and its end is never told. Keep forms short and the work visible. Write in plain words to the operator.``)

(registry/defl system-prompt
  "The base prompt: ~/.nodecode/SYSTEM.md while it is there and not blank, else the shipped one."
  []
  (def text (util/slurp-or (paths/home "SYSTEM.md")))
  (if (util/blank? text) system-prompt-base text))

(registry/defl compose-system
  "The base a conversation's prompt pins for SESSION (a session table): the
  system prompt and EXTRA, what a cell hooking this adds for the session.
  The folder and the manual ride beside it in the system message
  (prompt-messages)."
  [session &opt extra]
  (string (system-prompt) (or extra "")))

# --- the prompt a conversation keeps ----------------------------------------
# Upstream: engine/context.lisp's conversation prompt and engine/turn.lisp's
# TURN-PROMPT.  Prompt caching is a prefix match over the rendered request,
# so the prompt belongs to the conversation, not to the turn: its first
# request pins the base and the standing sections (a turn.context.prompt
# fact), and every later request sends those bytes again.  The live
# sections, and what changes after -- a section rewritten, a notice posted,
# the system prompt edited -- reach the model as a <system-reminder> its
# fact carries, standing in the transcript at the turn that saw it.  A fork
# reads its ancestors' facts through the lineage, so it keeps the prefix its
# parent paid for; only an eviction re-pins, when the window's head moves
# and the prefix is rebuilt anyway.  The tools are not pinned here: a tool a
# cell defines is offered from the next round.

(def prompt-kind "The fact a conversation's prompt and its changes are." "turn.context.prompt")

(def reminder-removed-line-limit
  "How much of a removed line a reminder quotes: enough to place it."
  160)

(defn- history-floor
  "SID's history floor: the log position of the newest eviction fact its
  head sees, 0 for none. A pin taken under another floor is taken again."
  [st sid]
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (var floor 0)
  (each e (checkpoint/composed-events st sid)
    (when (eviction-stands? e visible)
      (set floor (e "seq"))))
  floor)

(defn- section-pairs [v]
  (seq [entry :in (or v []) :when (and (indexed? entry) (string? (get entry 0)))]
    [(entry 0) (let [t (get entry 1)] (when (string? t) t))]))

(defn- section-with [sections name text]
  (if text
    (if (find |(= name ($ 0)) sections)
      (map |(if (= name ($ 0)) [name text] $) sections)
      [;sections [name text]])
    (filter |(not= name ($ 0)) sections)))

(defn- fold-prompt-facts
  "The conversation prompt FACTS leave standing -- turn.context.prompt
  facts, oldest first, a pin leading -- @{:base :sections :tools :floor
  :told-base :told-sections :withdrawn}, or nil when none pins."
  [facts]
  (var cp nil)
  (each f facts
    (def p (or (f "payload") {}))
    (def sections (section-pairs (p "sections")))
    (cond
      (p "pin")
      (set cp @{:base (or (p "base") "") :sections sections :floor (or (p "floor") 0)
                    :tools (if (indexed? (p "tools")) (p "tools") [])
                    :told-base (or (p "base") "") :told-sections sections :withdrawn []})
      cp
      (do (when (string? (p "base")) (put cp :told-base (p "base")))
        (each [name text] sections
          (put cp :told-sections (section-with (cp :told-sections) name text)))
        (put cp :withdrawn (filter string? (or (p "withdrawn") []))))))
  cp)

(defn- tool-name
  "The function name TOOL, one tool spec, offers."
  [tool]
  (or (get tool "name") (get-in tool ["function" "name"])))

(defn- prompt-facts
  "SID's turn.context.prompt facts from the newest pin its head sees on,
  oldest first: its own and its ancestors' through the lineage."
  [st sid]
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def facts (seq [e :in (checkpoint/composed-events st sid)
                   :when (and (= prompt-kind (e "type")) (or (nil? (e "turn_id")) (visible (e "turn_id"))))]
               e))
  (def pin (find-index |(get-in $ ["payload" "pin"]) (reverse facts)))
  (if pin (array/slice facts (- (length facts) 1 pin)) @[]))

(def- reminder-slot (slot/declare "./reminder" ['text-change 'prompt-reminder]))

(defn- text-change
  "NEW as a reminder says it after OLD: [TEXT LINES?] (reminder.janet)."
  [old new]
  ((slot/resolve reminder-slot 'text-change) old new))

(defn- prompt-reminder
  "The <system-reminder> telling the model BASE, the new base or nil, and
  the section CHANGES and the pinned tools GONE and BACK since CP last told
  it (reminder.janet)."
  [cp base changes &opt gone back]
  ((slot/resolve reminder-slot 'prompt-reminder) cp base changes gone back))

(defn- prompt-change
  "What changed between what CP, the conversation prompt, last told the
  model and BASE, SECTIONS and TOOLS, the prompt it would be given now, as
  a change fact's payload -- the changed base, the section changes, the
  withdrawn pinned tools and the reminder text -- or nil when nothing did.
  A tool the pin lacks is not offered until the next pin: the tools ride
  ahead of everything, and one more would re-read the conversation."
  [cp base sections &opt tools]
  (def sections (kept-sections sections))
  (def bound (map tool-name (or tools [])))
  (def withdrawn (if tools
                   (seq [tool :in (cp :tools) :let [n (tool-name tool)] :unless (index-of n bound)] n)
                   @[]))
  (def gone (filter |(not (index-of $ (cp :withdrawn))) withdrawn))
  (def back (filter |(not (index-of $ withdrawn)) (cp :withdrawn)))
  (def base-change (when (not= base (cp :told-base)) base))
  (def told (cp :told-sections))
  (def changes @[;(seq [[name text] :in sections
                        :when (not= text (get (find |(= name ($ 0)) told) 1))]
                    [name text])
                 ;(seq [[name] :in told :when (not (find |(= name ($ 0)) sections))] [name nil])])
  (when (or base-change (not (empty? changes)) (not (empty? gone)) (not (empty? back)))
    (merge @{"sections" (map |(if ($ 1) @[($ 0) ($ 1)] @[($ 0)]) changes)
             "withdrawn" withdrawn
             "text" (prompt-reminder cp base-change changes gone back)}
           (if base-change {"base" base-change} {}))))

(defn- pinned-tools
  "The tools CP pins, or TOOLS when its pin holds none."
  [cp tools]
  (if (empty? (cp :tools)) tools (cp :tools)))

(defn turn-prompt
  "[SYSTEM HEAD TOOLS]: the prompt SESSION's turn TURN (a turn table, nil
  outside one) runs under, TOOLS the specs it would offer now. Its
  conversation's pinned prompt -- pinned now, on the running turn, when
  none stands or an eviction moved the floor under it, the tools with it
  -- with every change since the model was last told recorded there as the
  reminder the replay sends, the live sections a new pin leaves out among
  them and the pinned tools no longer bound. The index is read only when a
  pin is taken.  A pin an older build wrote holds no tools: the current
  ones are offered."
  [st session &opt turn tools]
  (def sid (get session :id))
  (def tid (and turn (turn :id)))
  (def facts (if sid (prompt-facts st sid) @[]))
  (var cp (fold-prompt-facts facts))
  (def floor (if sid (history-floor st sid) 0))
  (def repin (or (nil? cp) (not= floor (cp :floor))))
  (def index (if repin (index-text session)
               (or (get (find |(= "index" ($ 0)) (cp :told-sections)) 1) "")))
  (def base (compose-system session))
  (def standing (kept-sections (standing-sections session index)))
  (def sections (kept-sections [;standing ;(try (live-sections session turn)
                                              ([e] (eprint "live sections: " e) @[]))]))
  (if tid
    (do
      (when repin
        # The standing sections alone: the notices in a pin would be a head
        # no fork or later turn shares.
        (store/append st sid prompt-kind
                      @{"pin" true "base" base "floor" floor
                        "sections" (map |@[($ 0) ($ 1)] standing)
                        "tools" (or tools @[])}
                      :turn-id tid)
        (set cp (fold-prompt-facts (prompt-facts st sid))))
      (when-let [change (prompt-change cp base sections tools)]
        (store/append st sid prompt-kind change :turn-id tid))
      [;(prompt-messages (cp :base) (cp :sections)) (pinned-tools cp tools)])
    (if cp
      [;(prompt-messages (cp :base) (cp :sections)) (pinned-tools cp tools)]
      [;(prompt-messages base sections) tools])))

(defn system-message
  "The system message SESSION's next request opens on, as it would be sent
  now: its pinned one, or the current one when nothing pins."
  [st session]
  ((turn-prompt st session) 0))

(defn system-sections
  "The pieces SESSION's standing prompt is built from, as it would be sent
  now: [[NAME TEXT] ...], its base instructions first, then each section
  (the pinned ones when a pin stands)."
  [st session]
  (def sid (get session :id))
  (def cp (and sid (fold-prompt-facts (prompt-facts st sid))))
  (if cp
    @[["instructions" (cp :base)] ;(map |[($ 0) ($ 1)] (cp :sections))]
    @[["instructions" (compose-system session)]
      ;(map |[($ 0) ($ 1)] (kept-sections (standing-sections session (index-text session))))]))

# ------------------------------------------------------------ the replay

(defn evicted-turns
  "Every turn an eviction fact among EVENTS took: turn -> the fact's seq.
  Given VISIBLE, the head chain's turn set, only the evictions that stand
  on it (eviction-stands?)."
  [events &opt visible]
  (def out @{})
  (each e events
    (when (if visible (eviction-stands? e visible) (eviction-fact? e))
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

(defn- without-old-preamble
  "CONTENT, a first input's blocks, without the preamble this port's builds
  before the pinned prompt wrote into it: a leading text block of the
  operator's rules or the instructions files, `<harness name=...>', which
  the pinned head carries now -- read twice otherwise."
  [content]
  (def b (first content))
  (if (and (> (length content) 1) (dictionary? b) (= "text" (b "type"))
           (string? (b "text"))
           (or (string/has-prefix? "<harness name=\"operator-rules\">" (b "text"))
               (string/has-prefix? "<harness name=\"instructions\">" (b "text"))))
    (array/slice content 1)
    content))

(defn- seq-line
  "The line every tool result the model reads ends with: the log position
  of its fact, which (context :drop ...) and (recall-entry N) name, and
  after it the facts of the SPEND line its metadata carries, in the one
  bracket (upstream's seq-line): `[seq 57 · context 87k of 180k]'."
  [n &opt spend]
  (string "[seq " n
          (if (and (string? spend) (> (length spend) 2)) (string " · " (string/slice spend 1 -2)) "")
          "]"))

# --- the eviction stub -------------------------------------------------------
# Upstream: engine/context.lisp's history-eviction-stub and its parts.  The
# stub stands in for evicted turns -- one for each run of them -- and never
# summarizes: it is a projection of facts already in the log, byte-stable on
# every replay.  It names the seqs the evicted turns spanned, the
# definitions they recorded, the blocks each eviction cut, and one line per
# evicted snippet with its note -- a snippet's leading # comment -- so what
# the model concluded outlives the observation it concluded it from.

(def eviction-stub-note-limit
  "How many snippet lines an eviction stub carries before disclosing the
  older ones as an explicit +N earlier."
  100)

(def eviction-stub-line-width "How long one snippet line of an eviction stub may run." 320)

(def eviction-stub-block-limit
  "How many blocks an eviction stub lists before folding the oldest into one
  line that counts the evictions it holds."
  12)

(def- system-stub-prefix
  "What a message of the harness's own opens with on the wire, carried as
  user text (upstream's SYSTEM-STUB-TEXT)."
  "[system] ")

(def cancelled-turn-text
  "The harness's line where a turn the user stopped ended."
  "The user stopped this turn before it finished. What was said above is as far as it got; do not resume it unless asked.")

# --- thinned rounds ------------------------------------------------------------
# Upstream: engine/context.lisp's thinned rounds.  A live turn that outgrows
# its window thins its older rounds before any of them leaves: each long tool
# result keeps its head and one line naming the entry that reads it whole.
# The cut is the replay's, by the turn's newest turn.context.evicted fact,
# so every replay sends the same bytes; the log keeps every result whole.

(def turn-eviction-kind "The fact a live turn's relief is." "turn.context.evicted")

(def thinned-result-chars
  "How much of a tool result a thinned round keeps in the window: its head,
  up to this many characters. A result no longer than twice this stays whole."
  300)

(defn thin-result? "Is TEXT long enough that thinning it saves the window anything?" [text]
  (> (length text) (* 2 thinned-result-chars)))

(def- stub-slot (slot/declare "./stubs" ['snippet-line 'evicted-runs 'history-stub-text 'turn-stub-text 'thinned-result-text]))

(defn- stub [sym] (slot/resolve stub-slot sym))

(defn thinned-result-text
  "What a thinned round keeps of TEXT, the tool result fact at POSITION: its
  head and the recall that reads the whole (stubs.janet)."
  [text position]
  ((stub 'thinned-result-text) text position))

(defn- turn-reliefs
  "Each turn's newest turn.context.evicted fact among EVENTS: turn -> payload."
  [events]
  (def out @{})
  (each e events
    (when (= turn-eviction-kind (e "type"))
      (put out (e "turn_id") (merge (e "payload") {"seq" (e "seq")}))))
  out)

(defn- fact-fragment
  "The fragment fact E stands as in the replay of a turn no eviction took
  whole, or nil for a fact the model is never sent.  RELIEF is its turn's
  newest relief, when it has one."
  [e &opt relief]
  (def t (e "turn_id"))
  (def p (e "payload"))
  (def id (string (e "seq")))
  (case (e "type")
    "turn.input_committed" @["user" (without-old-preamble (or (p "content") [])) id t]
    "turn.assistant_message_completed"
    @["assistant" (if (and relief (< (e "seq") (relief "seq")))
                    # a relief takes the reasoning of every round it found standing
                    (filter |(not= "thinking" ($ "type")) (or (p "blocks") []))
                    (or (p "blocks") []))
      id t]
    "turn.tool_result"
    # A backgrounded eval's exit fact is the transcript's, not the
    # model's: its call was answered at the handoff, and the wake tells it.
    (unless (= "exited" (get-in p ["metadata" "background_shell" "status"]))
      (def result (string (p "result")))
      (def text (if (and relief (<= (e "seq") (or (relief "thinned") 0)) (thin-result? result))
                  (thinned-result-text result (e "seq"))
                  result))
      @["tool" [@{"type" "tool_result" "id" (p "call-id") "name" (p "tool-name")
                  "text" (string text "\n" (seq-line (e "seq") (get-in p ["metadata" "spend"]))) "is_error" (p "failed")}] id t])
    # A cancelled turn says so where it ended, as the harness's own
    # message: the next prompt is then not read as asking for both.
    "turn.cancelled"
    (unless (p "retracted")
      @["user" [@{"type" "text" "text" (string system-stub-prefix cancelled-turn-text)}] nil t :reminder])
    # A prompt change stands where it was noticed, as the harness's own
    # message (turn-prompt).
    "turn.context.prompt"
    (when-let [text (p "text")]
      (unless (util/blank? text)
        @["user" [@{"type" "text" "text" (string system-stub-prefix text)}] nil t :reminder]))))

(defn fragments
  "SID's visible conversation as fragments, in log order, and the running
  turn's facts marked: [FRAGMENTS EVENTS]."
  [st sid]
  # A fork sees its parent's conversation up to the fork point, then its
  # own; of the turn tree, only the head's chain (checkpoint.janet).
  (def all-events (checkpoint/composed-events st sid))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def evicted (evicted-turns all-events visible))
  (def reliefs (turn-reliefs all-events))
  # What a stub says of each evicted turn: its span, the definitions and
  # the snippets it recorded.
  (def spans @{})
  (def defs @{})
  (def notes @{})
  (def forms @{})
  (def order @[])
  (var current nil)
  (each e all-events
    (def t (e "turn_id"))
    (when (and t (visible t))
      (unless (spans t) (put spans t @[(e "seq") (e "seq")]) (array/push order t))
      (put-in spans [t 1] (e "seq"))
      (set current t))
    (when (or (and t (or (evicted t) (reliefs t))) (and (nil? t) current (evicted current)))
      (def p (or (e "payload") {}))
      (case (e "type")
        "turn.tool_call_started" (put forms (p "call-id") (get-in p ["input" "form"]))
        "turn.tool_result" (when (and (= "eval" (p "tool-name")) (string? (forms (p "call-id"))))
                             (unless (notes t) (put notes t @[]))
                             (array/push (notes t) [(e "seq") ((stub 'snippet-line) (e "seq") (forms (p "call-id")))]))
        # A definition recorded is surviving state; one forgotten since rides
        # as a tombstone (display nil).  An older log's fact names one "name".
        "organism.definition_recorded"
        (let [owner (or t current)]
          (unless (defs owner) (put defs owner @[]))
          (each n (or (p "names") [(p "name")])
            (when n (array/push (defs owner) [(e "seq") (string n) (string n)]))))
        "organism.definition_forgotten"
        (let [owner (or t current)]
          (unless (defs owner) (put defs owner @[]))
          (each n (or (p "names") []) (array/push (defs owner) [(e "seq") (string n) nil]))))))
  (def runs (if (empty? evicted) @[] ((stub 'evicted-runs) order evicted spans defs notes)))
  (def run-of @{})
  (each r runs (put run-of (first (r :turns)) r))
  (def out @[])
  (def stubbed @{})
  (def turn-stubbed @{})
  (each e all-events
    (def t (e "turn_id"))
    (def p (e "payload"))
    (def relief (and t (reliefs t)))
    (cond
      (and t (not (visible t))) nil
      (and t (evicted t))
      (when-let [r (run-of t)]
        (unless (stubbed r)
          (put stubbed r true)
          (array/push out @["user" [@{"type" "text" "text" (string system-stub-prefix ((stub 'history-stub-text) r (empty? out)))}] nil t :stub])))
      # A relief's dropped rounds: all of the turn at or below its
      # watermark but the opening input, one stub in their place.
      (and relief (<= (e "seq") (or (relief "watermark") 0))
           (not (and (= "turn.input_committed" (e "type")) (= "started" (p "disposition")))))
      (unless (turn-stubbed t)
        (put turn-stubbed t true)
        (array/push out @["user" [@{"type" "text" "text"
                                    (string system-stub-prefix
                                            ((stub 'turn-stub-text) (merge relief {:notes (filter |(<= ($ 0) (relief "watermark")) (get notes t @[]))})))}]
                          nil t :stub]))
      (when-let [f (fact-fragment e relief)] (array/push out f))))
  [out all-events])

(defn call-ids [blocks] (seq [b :in blocks :when (= "tool_call" (b "type"))] (b "id")))
(defn- note-fragment [text]
  @["assistant" [@{"type" "text" "text" (string note-label "\n" text)}] nil nil :note])

(defn id-position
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

(defn apply-edit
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
      # a note, or a reminder of the harness's, follows the answers of the calls it met open
      (and (not (empty? open)) (index-of (get f 4) [:note :reminder])) (array/push held f)
      (do (answer-open)
        (push role blocks)
        (when (= role "assistant")
          (each b blocks (when (= "tool_call" (b "type")) (array/push open [(b "id") (b "name")])))))))
  (answer-open)
  msgs)

(defn- with-head
  "MSGS with HEAD, the head message's text, joined ahead of the first user
  message's own text: the standing block the system message does not carry,
  at the head of the conversation, where every round's prefix repeats it."
  [msgs head]
  (if (util/blank? head) msgs
    (if-let [i (find-index |(= "user" ($ "role")) msgs)]
      (let [m (msgs i)
            content (m "content")
            b (first content)
            joined (if (and b (= "text" (b "type")))
                     @[(merge b {"text" (string head "\n\n" (b "text"))}) ;(slice content 1)]
                     @[@{"type" "text" "text" head} ;content])]
        (def out (array/slice msgs))
        (put out i (merge m {"content" joined}))
        out)
      @[@{"role" "user" "content" @[@{"type" "text" "text" head}]} ;msgs])))

(defn messages
  "The conversation of SID as canonical messages; OPTS' :head, the head
  message's text (turn-prompt), joined ahead of the first user message."
  [st sid &opt opts]
  (def [frags _] (fragments st sid))
  (def edit (edit-fact st sid))
  (def results (tabseq [f :in frags :when (= "tool" (f 0))] ((first (f 1)) "id") true))
  (def frags (if edit (apply-edit frags edit) frags))
  (def kept (tabseq [f :in frags :when (= "tool" (f 0))] ((first (f 1)) "id") true))
  (with-head (paired frags (tabseq [[id _] :pairs results :when (not (kept id))] id true))
             (get opts :head)))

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

(def- contract
  "The fact an accepted edit leaves, turn-scoped. START and SOURCE are the
  first and newest log positions the edit covered; ITEMS what that history
  now reads, in order -- {id} a message kept as it is, {id calls} an
  assistant message with only those of its calls, {note} the model's own
  words -- and FIRST-CHANGE the first item that differs from what it read
  before. The counts are the receipt."
  {"context.edited" ["start" "source" "previous" "items" "first-change"
                     "kept" "edited" "removed" "notes" "restored" "chars-before" "chars-after"]})

(defn open-round-start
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

(defn- seq-predicate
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

(defn running-turn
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

(defn item-of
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
            has-text (not (util/blank? (util/text-of-blocks (f 1))))]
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

(defn fact-tokens
  "What fact E puts in the conversation's replay, in tokens, sized as the
  request is (provider/estimate-tokens): its fragment, and nothing for a
  fact the model is never sent -- a turn's start, end and usage, a call's
  start (the message that made the call carries it), or a prompt pin, which
  rides as the system message and the tools and is counted there."
  [e]
  (if-let [[role blocks] (fact-fragment e)]
    (provider/estimate-tokens nil [{"role" role "content" blocks}] nil)
    0))

# ------------------------------------------------------------ the window

# What acts once a line is crossed or the provider refuses -- the live
# turn's relief, the recovery step, the learned ceiling -- rides
# relief.janet, a slot the image carries packed until a turn first needs it.
(def- relief-slot (slot/declare "./relief" ['evict-one-step 'govern-past 'overflow-step]))
#
# Port of provider.lisp's capability seam for the window and its learned
# budget.  The window a turn is held to: the NODECODE_CONTEXT_TOKENS
# variable, then the operator's providers.<id>.models[].context_window (and
# this port's older context.window), then the catalog's limit.context.  A
# model no source knows keeps a nil window -- unknown, never a guess -- and
# an unknown window arms no trigger: the provider's own rejection teaches
# its ceiling.  Successful rounds prove floors, rejections bound ceilings,
# both kept in the store's state.

(def eviction-trigger-ratio
  "Start whole-turn eviction when the estimated context reaches this share
  of the window."
  0.85)

(def eviction-floor-ratio
  "Evict whole turns until the estimated context reaches this share."
  0.50)

# The belief and the calibration are the provider's (upstream's
# provider.lisp): the output cap reads them as eviction does.
(def- positive-integer "V when it is a positive integer, else nil." provider/positive-integer)
(def- prior-window "[WINDOW OPERATOR?] target T's sources say (provider/prior-window)." provider/prior-window)
(def- observations-key "The store state that keeps what windows were learned." provider/observations-key)
(def- observation-key "The observations key of target T: provider/model." provider/observation-key)
(def- window-observation "[floor ceiling] learned for target T (provider/window-observation)." provider/window-observation)
(def observe-window-floor "Record a floor for T's window (provider/observe-window-floor)." provider/observe-window-floor)
(def observe-window-rejection "Record a ceiling for T's window (provider/observe-window-rejection)." provider/observe-window-rejection)
(def window-view "Target T's window belief, [window grade floor] (provider/window-view)." provider/window-view)
(def- estimate-ratio-bounds "The ratio bounds (provider/estimate-ratio-bounds)." provider/estimate-ratio-bounds)
(def- estimate-blend "The blend weight (provider/estimate-blend)." provider/estimate-blend)
(def estimate-ratio "PROVIDER's MODEL measured/estimated ratio (provider/estimate-ratio)." provider/estimate-ratio)
(def observe-estimate "Fold one round's counts into the ratio (provider/observe-estimate)." provider/observe-estimate)
(def forget-estimate "Drop a model's ratio (provider/forget-estimate)." provider/forget-estimate)
(def request-estimate "The calibrated estimate of a request (provider/request-estimate)." provider/request-estimate)
(def overflow-error? "Whether a provider error is the context rejection (provider/overflow-error?)." provider/overflow-error?)

(defn window
  "The window target T is held to, or nil when no source knows it."
  [t &opt st]
  ((window-view (or st (organism/store)) t) 0))

(registry/defl evict-for-budget
  "Turns of SID to evict so the context fits the window: oldest first,
  never the running one. Returns the turn ids."
  [st sid running-turn budget]
  # A fork's carried turns are in its window too, and leave it the same way.
  (def events (checkpoint/composed-events st sid))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def evicted (evicted-turns events visible))
  (def order (filter |(and (not= $ running-turn) (not (evicted $)) (visible $)) (turn-order events)))
  (def sizes @{})
  (each e events
    (when-let [t (e "turn_id")]
      (when (visible t)
        (put sizes t (+ (or (sizes t) 0) (fact-tokens e))))))
  (var total (sum (map |(or (sizes $) 0) (keys sizes))))
  (def out @[])
  (each t order
    (when (> total budget)
      (array/push out t)
      (-= total (or (sizes t) 0))))
  out)

(defn record-eviction
  "Evict TURNS (ids, oldest first) of SID: one session.context.evicted fact
  saying which, the span of the log they cover, the tokens they held
  (fact-tokens) and who asked (REASON:
  budget_fill, provider_rejected, operator_requested).  TID is the turn
  that evicted, when one did; NOTED, when given, the token figure the operator
  was shown for them.  Returns TURNS, or nil when empty."
  [st sid turns reason &opt tid noted]
  (unless (empty? turns)
    (def wanted (tabseq [t :in turns] t true))
    (var start nil)
    (var end nil)
    (var after nil)
    (var tokens 0)
    (each e (store/session-events st sid)
      (def t (e "turn_id"))
      (cond (wanted t) (do (unless start (set start (e "seq"))) (set end (e "seq"))
                         (+= tokens (fact-tokens e)))
            (and t end (nil? after) (not (wanted t))) (set after (e "seq"))))
    # The turn the head chain keeps after the evicted ones: the eviction
    # stands while it does (eviction-stands?).
    (def [visible _] (checkpoint/visible-turn-set st sid))
    (def order (filter visible (turn-order (checkpoint/composed-events st sid))))
    (def retained (when-let [i (index-of (last turns) order)] (get order (inc i))))
    (store/append st sid eviction-kind
                  @{"turns" turns "reason" reason "evicted-turn-count" (length turns)
                    "evicted-tokens" (if (number? noted) noted tokens)
                    "evicted-start-sequence" start "evicted-end-sequence" end
                    "retained-from-sequence" (or after (inc (or end 0)))
                    "retained-turn-id" retained}
                  :turn-id tid)
    turns))

(defn carried-evictions
  "The evictions a fork of PARENT at its turn ANCHOR carries: those
  PARENT's log holds past CURSOR (where ANCHOR ends) up to SEEN (its log
  as the fork saw it), on the chain the fork keeps.  A fork composes its
  parent only up to the turn it left at, and an eviction written after
  that turn would not reach it, so its context would hold the evicted
  turns again.  A fork standing by shows them (gateway/shown-events);
  carry-evictions writes them once it is durable."
  [st parent anchor cursor seen]
  (if (and parent anchor cursor seen (> seen cursor))
    (let [visible (checkpoint/chain-set-from (checkpoint/composed-parents st parent) anchor)]
      (seq [e :in (store/session-events st parent cursor)
            :when (and (<= (e "seq") seen) (eviction-fact? e) (checkpoint/turn-visible? (e "turn_id") visible))]
        e))
    @[]))

(defn carry-evictions
  "Give fork SID the evictions its parent's head saw when the fork was
  taken (the parent's log up to SEEN), each written to SID's own log as it
  was, marked carried: a client that watched the fork stand by was shown
  them then (carried-evictions), and is not sent them again."
  [st sid seen]
  (def [parent anchor cursor] (checkpoint/fork-edge st sid))
  (each e (carried-evictions st parent anchor cursor seen)
    (store/append st sid (e "type") (merge (e "payload") {"carried" true}) :turn-id (e "turn_id") :regardless true)))

# --- the live turn's relief
#
# A live turn is never evicted whole: when the older turns are gone and the
# window is still past the trigger -- or, under it, past the soft ceiling --
# the turn relieves itself.  Its settled rounds, all but the newest
# live-whole-rounds, have their long tool results thinned (thinned-result-
# text), oldest first; past that its oldest rounds go, never its opening
# ask and never its newest round.  One turn.context.evicted fact says where
# each watermark stands, cumulative, and the replay folds it (fragments).

(def live-whole-rounds
  "How many of a live turn's newest rounds a relief leaves whole while
  thinning the rounds older than them is enough."
  8)

(def- soft-floor-ratio-default
  "The soft floor's share of the soft ceiling when context.soft_floor_ratio
  is unset."
  0.6)

(defn soft-ceiling
  "The estimated tokens past which a live turn's settled tool results are
  thinned under the eviction trigger (context.soft_ceiling_tokens, default
  160000), or nil when 0 names none."
  []
  (def v (config/get-in ["context" "soft_ceiling_tokens"]))
  (def tokens (if (and (number? v) (>= v 0)) v 160000))
  (when (pos? tokens) tokens))

(defn soft-floor-ratio
  "The share of the soft ceiling a soft relief thins toward:
  context.soft_floor_ratio, a number above 0.1 and below 0.9, else 0.6."
  []
  (def v (config/get-in ["context" "soft_floor_ratio"]))
  (if (and (number? v) (< 100000 (math/round (* v 1000000)) 900000)) v soft-floor-ratio-default))


(defn- evict-one-step
  "One recovery eviction step after a context rejection: the oldest retained
  turn but TID, else the live turn's rounds (relief.janet).  True when it
  moved anything."
  [st sid tid reason]
  ((slot/resolve relief-slot 'evict-one-step) st sid tid reason))

(defn prompt-estimate
  "The calibrated estimate of target T's request carrying SYSTEM, HEAD,
  TOOLS and SID's replay (request-estimate)."
  [st sid t system head tools]
  (request-estimate t system (messages st sid {:head head}) tools))

(defn govern
  "Keep SID's next request inside the window before it goes out (upstream's
  choose-history-boundary and warned-before-evicting-p).  Past the trigger
  the model is warned first, once (a reminder fact; LIVE, the turn's live
  table, keeps :context-warned), unless the request is past the whole
  window; past it again, whole turns but the live one TID leave, oldest
  first, toward the floor, and still past it the live turn relieves itself.
  Under the trigger and past the soft ceiling, the live turn's settled
  results thin toward the soft floor (relief.janet acts).  T is the turn's
  target: its window (window-view) and the ratio its estimates are scaled
  by (request-estimate); a window nobody knows arms nothing.  Returns
  :warned, :evicted (the history floor moved), :relieved (only the live
  turn did), or nil."
  [st sid tid t system head tools &opt live]
  (def window (window t st))
  (when (and window (pos? window))
    (def est (prompt-estimate st sid t system head tools))
    (def ceiling (soft-ceiling))
    (if (or (> est (* window eviction-trigger-ratio)) (and ceiling tid (> est ceiling)))
      ((slot/resolve relief-slot 'govern-past) st sid tid t system head tools live window est)
      (do (when live (put live :context-warned nil)) nil))))

(def max-overflow-recoveries
  "How many rejection-driven eviction steps one provider call may take
  before the overflow error stands: each drops the oldest retained turn or
  half the live turn's rounds, so 8 cover a ~256x overshoot, and the bound
  keeps a 400 that merely matches the needles from evicting a session."
  8)

(defn overflow-step
  "One recovery step after provider error ERR of SID's turn TID on target T,
  when ERR is the provider's context rejection: the request (SYSTEM,
  MESSAGES, TOOLS) bounds T's window from above, and the oldest retained
  turn, else the live turn's rounds, leaves (relief.janet).  True when it
  moved anything; nil for any other error."
  [st sid tid t err system messages tools]
  ((slot/resolve relief-slot 'overflow-step) st sid tid t err system messages tools))

(defn recall-entry
  "The fact at log position N, whole."
  [st n]
  (def e (store/event st n))
  (unless e (error (string "no fact at position " n)))
  (def p (e "payload"))
  (case (e "type")
    "turn.input_committed" (util/text-of-blocks (p "content") "\n")
    "turn.assistant_message_completed" (string/join (seq [b :in (or (p "blocks") [])]
                                                      (case (b "type")
                                                        "text" (b "text")
                                                        "tool_call" (string "[eval]\n" (get-in b ["input" "form"] (json/encode (b "input"))))
                                                        "")) "\n")
    "turn.tool_result" (p "result")
    (json/encode e 2)))

# --- recall-log: the model-facing history read (recall.janet, a slot: it
# rides the image packed until a snippet first asks it)

(def- recall-slot (slot/declare "./recall" ['recall-log]))

(defn recall-log
  "Scan SID's log and return clipped rows, oldest first (recall.janet's
  recall-log: :match :kinds :before :after :limit :clip)."
  [st sid & options]
  ((slot/resolve recall-slot 'recall-log) st sid ;options))

# ------------------------------------------------------ the context.txt file
# Port of working-context.lisp's file: context-file.janet, a slot the image
# carries packed until a session first opens or edits its file.

(def- file-slot
  (slot/declare "./context-file" ['context-file 'render-context 'export-context-file 'context-blocks
                                  'sync-workspace]))

(defn context-file
  "SID's working copy: store- and session-local, no project file claimed."
  [sid]
  ((slot/resolve file-slot 'context-file) sid))

(defn- render-context
  "[TEXT RECORD]: SID's retained history as context.txt reads it, a block a
  message, and the record of what each block was."
  [st sid]
  ((slot/resolve file-slot 'render-context) st sid))

(defn export-context-file
  "Write SID's context.txt and the record of what it says, unless the file
  holds an edit the next model request has not taken yet. Returns its path."
  [st sid]
  ((slot/resolve file-slot 'export-context-file) st sid))

(defn- context-blocks
  "TEXT, an edited context.txt, after its first line as blocks [ID KIND NAME
  BODY] (context-file.janet's)."
  [text]
  ((slot/resolve file-slot 'context-blocks) text))

(defn sync-workspace
  "At a model-request boundary of turn TID: take the edit SID's context.txt
  holds, or refuse it with the reason, and write the file afresh either way.
  Returns the receipt the model reads, or nil when the file holds no edit."
  [st sid tid]
  ((slot/resolve file-slot 'sync-workspace) st sid tid))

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
# The breakdown /context answers rides context-view.janet, a slot: the image
# carries it packed until the command first asks.

(def- view-slot (slot/declare "./context-view" ['context-window-view 'context-summary 'context-answer 'turn-units]))

(defn context-window-view
  "[window grade]: the window target T's next request is held to and where
  it came from (context-view.janet)."
  [st &opt t]
  ((slot/resolve view-slot 'context-window-view) st t))

(defn context-summary
  "The line under /context's title => [text tone] (context-view.janet)."
  [about grade window total]
  ((slot/resolve view-slot 'context-summary) about grade window total))

(defn turn-units
  "SID's retained turns, oldest first, numbered as /context's history
  numbers them: the units an eviction takes (context-view.janet)."
  [st sid running]
  ((slot/resolve view-slot 'turn-units) st sid running))

(defn context-answer
  "/context's answer for SID => @{\"text\" ... \"context\" ...}
  (context-view.janet): :system :tools :running :about :target."
  [st sid args & options]
  ((slot/resolve view-slot 'context-answer) st sid args ;options))
