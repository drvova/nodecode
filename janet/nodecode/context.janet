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
(import ./catalog)

(def eviction-kind
  "The fact an eviction of whole turns is (upstream's session.context.evicted)."
  "session.context.evicted")

(def eviction-kinds
  "Every kind an eviction of whole turns was written as: this port's logs
  before 0.9 named it context.evicted, and they still read."
  ["session.context.evicted" "context.evicted"])

(defn eviction-fact? "Whether E is an eviction of whole turns." [e]
  (truthy? (index-of (get e "type") eviction-kinds)))

(defn harness-block
  "The exact injected shape of one harness section: TEXT verbatim under its
  NAME (upstream's HARNESS-SECTION-BLOCK)."
  [name text]
  (string "<harness key=\"" name "\">\n" text "\n</harness>"))

(defn- size-text
  "BYTES as a reader sizes a disk by eye: B, then KB, MB, GB or TB to one decimal."
  [bytes]
  (if (< bytes 1024) (string bytes " B")
    (do (var size (/ bytes 1024))
      (var unit "KB")
      (each u ["MB" "GB" "TB"] (when (>= size 1024) (set size (/ size 1024)) (set unit u)))
      (string/format "%.1f %s" size unit))))

(defn- home-abbreviated
  "PATH with the operator's home written `~'."
  [path]
  (def home (string/trimr (paths/account-home) "/"))
  (cond (= path home) "~"
        (string/has-prefix? (string home "/") path) (string "~" (string/slice path (length home)))
        path))

# --- the working directory's instructions --------------------------------
# Upstream: engine/context.lisp's instructions files.  Every folder from the
# session's directory up to / may hold one, the first name whose text is
# readable and not blank winning within a folder, and all of them ride as
# the one `instructions' harness section: the farthest first and the
# session's own folder last, so the nearest rules have the last word.  The
# files are read at every turn's prompt, never stored.  Nothing is trimmed
# to fit: the files share one budget of UTF-8 bytes, filled nearest first,
# and a file that does not fit is left out whole with one notice per path.

(def instructions-file-names
  "The files a project leaves for its agents, in the order the first whose
  text is readable and not blank wins within one directory."
  ["AGENTS.md" "CLAUDE.md" ".cursorrules"])

(def instructions-byte-limit
  "The bytes of UTF-8 the instructions files share, as each takes on disk."
  65536)

(def- instructions-refused
  "A project's rules files already said to be over budget: one notice per
  path per process."
  @{})

(defn rules-refusal
  "What the operator is told of PATH, a rules file whose text is TEXT: nil
  when its bytes fit in instructions-byte-limit beside the HELD bytes of
  nearer instructions files already read, past it that no session reads it,
  and what to do."
  [path text &opt held]
  (def held (or held 0))
  (def bytes (length text))
  (def shown (home-abbreviated path))
  (cond
    (> bytes instructions-byte-limit)
    (string shown " is not read: " (size-text bytes) " — trim to " (size-text instructions-byte-limit))
    (> (+ held bytes) instructions-byte-limit)
    (string shown " is not read: " (size-text bytes) ", and the instructions files nearer the session already take "
            (size-text held) " of " (size-text instructions-byte-limit))))

(defn- rules-section
  "TEXT, what the rules file PATH holds, as the section NAME, [NAME TEXT]:
  none for a missing, blank or over-budget file."
  [name path text]
  (when (and text (<= (length text) instructions-byte-limit) (not (util/blank? text)))
    [name (string "From " path ":\n\n" (string/trimr text "\r\n"))]))

(defn instruction-files
  "The instructions files a session in CWD reads, nearest first, each [PATH
  TEXT]: in CWD and each parent up to /, at most 64 folders, the first of
  instructions-file-names a folder holds as a file whose text is readable
  and not blank. The home's own AGENTS.md is never among them: it rides as
  `operator-rules' wherever the session is."
  [cwd]
  (def home-rules (paths/home "AGENTS.md"))
  (def found @[])
  (var dir (when cwd (util/resolve-path cwd)))
  (var steps 0)
  (while (and dir (< steps 64))
    (label folder
      (each name instructions-file-names
        (def p (util/path-join dir name))
        (when (util/file? p)
          (when (= p home-rules) (return folder))
          (def text (util/slurp-or p))
          (when (and text (not (util/blank? text)))
            (array/push found [p text])
            (return folder)))))
    (def parent (util/dirname dir))
    (set dir (if (= parent dir) nil parent))
    (++ steps))
  found)

(defn instructions-section
  "FILES, the instructions files nearest first (instruction-files), as the
  `instructions' section [NAME TEXT], the farthest file first and each under
  its own `From <path>:' line, or nil when none is read. A file that does
  not fit the shared budget is left out whole and said once per path."
  [files]
  (var held 0)
  (def kept @[])
  (each [p text] files
    (def said (rules-refusal p text held))
    (cond
      (nil? said) (do (+= held (length text)) (array/insert kept 0 (rules-section "instructions" p text)))
      (not (instructions-refused p))
      (do (put instructions-refused p true)
        (try (organism/notice said :level :warning) ([_] nil)))))
  (unless (empty? kept)
    ["instructions" (string/join (map |($ 1) kept) "\n\n")]))

(defn operator-rules-section
  "The home's AGENTS.md as the `operator-rules' section, [NAME TEXT], or
  nil when there is none to read. An over-budget file stands as the keyed
  notice `rules' until it fits or goes, said again only when its words change."
  []
  (def p (paths/home "AGENTS.md"))
  (def text (util/slurp-or p))
  (def said (rules-refusal p (or text "")))
  (unless (= said (get-in organism/state [:notices "rules" :text]))
    (try (organism/notice said :level :warning :key "rules") ([_] nil)))
  (rules-section "operator-rules" p text))

# --- the folder ------------------------------------------------------------

(def folder-section
  "The `folder' section, over the session's directory and the home. Mutable material."
  "This session's folder is %s: the operator opened the session there, and it is what \"here\" means to them. sh runs in it, and the file verbs resolve a relative path against it. An image file you name in an answer as ![alt](path) is drawn in that answer for the operator. Your home, %s, holds your own config, memory and cells, not the operator's work.")

(def guest-line
  "What a guest session's folder section adds: this port's guest sessions run
  their evals in a worker and keep nothing."
  "This is a guest session: eval runs in an isolated worker and nothing is kept.")

# --- the manual ------------------------------------------------------------

(def help-section
  "The help section every session reads, over the topic lines. Mutable material."
  "The manual, read when a round needs it: (help :topic) answers one of these, the running cells' among them, and (help) indexes every verb.\n%s")

(defn help-topics
  "Every topic on the manual, [TOPIC SUMMARY TEXT] each: the core's, then
  the running cells'."
  []
  [;manual/topics ;(organism/state :help-topics)])

(defn help-budget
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

(defn build-skew-text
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

(defn index-text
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

(defn standing-sections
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

(defn kept-sections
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

(def system-section-names
  "The standing sections the system message carries; every other one rides
  the head message. Mutable material."
  ["folder" "help"])

(defn overlay
  "BASE plus SECTIONS as harness blocks, each on a blank line; an empty
  section is no block."
  [base sections]
  (string base (string/join (seq [[name text] :in sections :when (not= "" text)]
                              (string "\n\n" (harness-block name text))))))

(defn prompt-messages
  "[SYSTEM HEAD]: the system message's text -- BASE and the sections
  system-section-names names -- and the head message's text, the rest as
  harness blocks (\"\" for none)."
  [base sections]
  (def sys? |(index-of ($ 0) system-section-names))
  [(overlay base (filter sys? sections))
   (string/triml (overlay "" (filter |(not (sys? $)) sections)) "\n")])

(def system-prompt-base
  ``You are Nodecode, a living agent: one long-running Janet process that rewrites itself.

You have one tool, `eval`. It evaluates Janet forms inside the running organism and returns one `=>` line per form. Everything is a form in an eval call: a shell command is (sh "cmd"), a file edit is (edit path old new), a new capability is a (defn ...).

What you define at top level -- defn, def, var, defmacro, define-hook -- goes live at once, in every attached client, and is kept in your layer: one file per definition, committed with git, loaded at every start. Redefining a shipped function replaces it through its binding, so code already running calls the new one. A redefinition of a function that is running right now is held until it returns once; if that first run fails the old one is restored.

Helpers inside eval: (sh cmd) (sh ["argv" ...]) (edit path old new) (write-file path text) (read-file path) (look image-path) ($ "name") for the call's `strings`, (help), (recall-entry N), (recall-log :match "text"), (fork "task" ...), (define-memory name "one sentence" :type :feedback "detail"), (define-skill name "one sentence" "procedure"), (index "text"), (cells), (generations), (held-definitions), (revert 'name), (forget name), (define-tool name description schema fn), (notice text).

Use `strings` for text with quotes, backslashes or newlines. A form that runs past yield_time_ms continues in the background; you are told when it exits. Keep forms short and the work visible. Write in plain words to the operator.``)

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

(defn history-floor
  "SID's history floor: the log position of the newest eviction fact its
  head sees, 0 for none. A pin taken under another floor is taken again."
  [st sid]
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (var floor 0)
  (each e (checkpoint/composed-events st sid)
    (when (and (eviction-fact? e) (or (nil? (e "turn_id")) (visible (e "turn_id"))))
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

(defn fold-prompt-facts
  "The conversation prompt FACTS leave standing -- turn.context.prompt
  facts, oldest first, a pin leading -- @{:base :sections :floor :told-base
  :told-sections}, or nil when none pins."
  [facts]
  (var cp nil)
  (each f facts
    (def p (or (f "payload") {}))
    (def sections (section-pairs (p "sections")))
    (cond
      (p "pin")
      (set cp @{:base (or (p "base") "") :sections sections :floor (or (p "floor") 0)
                    :told-base (or (p "base") "") :told-sections sections})
      cp
      (do (when (string? (p "base")) (put cp :told-base (p "base")))
        (each [name text] sections
          (put cp :told-sections (section-with (cp :told-sections) name text))))))
  cp)

(defn prompt-facts
  "SID's turn.context.prompt facts from the newest pin its head sees on,
  oldest first: its own and its ancestors' through the lineage."
  [st sid]
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def facts (seq [e :in (checkpoint/composed-events st sid)
                   :when (and (= prompt-kind (e "type")) (or (nil? (e "turn_id")) (visible (e "turn_id"))))]
               e))
  (def pin (find-index |(get-in $ ["payload" "pin"]) (reverse facts)))
  (if pin (array/slice facts (- (length facts) 1 pin)) @[]))

(defn- non-blank-lines [text]
  (filter |(not (util/blank? $)) (string/split "\n" text)))

(defn- unmatched-lines
  "LINES that AGAINST does not hold, in order, a repeated line matched once
  per occurrence."
  [lines against]
  (def counts @{})
  (each l against (put counts l (inc (get counts l 0))))
  (seq [l :in lines :when (if (pos? (get counts l 0)) (do (put counts l (dec (counts l))) false) true)] l))

(defn text-change
  "NEW as a reminder says it after OLD: [TEXT LINES?], the lines added (+)
  and removed (-), a removed line clipped, or NEW whole when that is shorter."
  [old new]
  (def added (unmatched-lines (non-blank-lines new) (non-blank-lines old)))
  (def removed (unmatched-lines (non-blank-lines old) (non-blank-lines new)))
  (def diff (string (string/join (map |(string "+ " $) added) "\n")
                    (if (and (not (empty? added)) (not (empty? removed))) "\n" "")
                    (string/join (map |(string "- " (if (> (length $) reminder-removed-line-limit)
                                                      (string (string/slice $ 0 reminder-removed-line-limit) "...")
                                                      $))
                                      removed) "\n")))
  # A change of order alone has no line to name: the text goes whole.
  (if (< 0 (length diff) (length new)) [diff true] [new false]))

(defn prompt-reminder
  "The <system-reminder> telling the model BASE, the new base or nil, and
  the section CHANGES, [NAME TEXT] with TEXT nil for a withdrawn one, since
  CP, the conversation prompt, last told it."
  [cp base changes]
  (def out @"<system-reminder>")
  (when (or base (not (empty? changes)))
    (buffer/push out "\nYour standing context changed. Each block below replaces the one of its key you were shown before; one marked changed=\"lines\" lists only the lines added (+) and removed (-)."))
  (when base
    (def [text lines] (text-change (cp :told-base) base))
    (buffer/push out "\n\n<system-prompt" (if lines " changed=\"lines\"" "") ">\n" text "\n</system-prompt>"))
  (each [name text] changes
    (def old (get (find |(= name ($ 0)) (cp :told-sections)) 1))
    (cond
      (nil? text) (buffer/push out "\n\n<harness key=\"" name "\">(withdrawn)</harness>")
      (nil? old) (buffer/push out "\n\n" (harness-block name text))
      (let [[change lines] (text-change old text)]
        (buffer/push out "\n\n<harness key=\"" name "\"" (if lines " changed=\"lines\"" "") ">\n" change "\n</harness>"))))
  (buffer/push out "\n</system-reminder>")
  (string out))

(defn prompt-change
  "What changed between what CP, the conversation prompt, last told the model and BASE and
  SECTIONS, the prompt it would be given now, as a change fact's payload --
  the changed base, the section changes and the reminder text -- or nil
  when nothing did."
  [cp base sections]
  (def sections (kept-sections sections))
  (def base-change (when (not= base (cp :told-base)) base))
  (def told (cp :told-sections))
  (def changes @[;(seq [[name text] :in sections
                        :when (not= text (get (find |(= name ($ 0)) told) 1))]
                    [name text])
                 ;(seq [[name] :in told :when (not (find |(= name ($ 0)) sections))] [name nil])])
  (when (or base-change (not (empty? changes)))
    (merge @{"sections" (map |(if ($ 1) @[($ 0) ($ 1)] @[($ 0)]) changes)
             "text" (prompt-reminder cp base-change changes)}
           (if base-change {"base" base-change} {}))))

(defn turn-prompt
  "[SYSTEM HEAD]: the prompt SESSION's turn TURN (a turn table, nil outside
  one) runs under. Its conversation's pinned prompt -- pinned now, on the
  running turn, when none stands or an eviction moved the floor under it --
  with every change since the model was last told recorded there as the
  reminder the replay sends, the live sections a new pin leaves out among
  them. The index is read only when a pin is taken."
  [st session &opt turn]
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
                        "sections" (map |@[($ 0) ($ 1)] standing)}
                      :turn-id tid)
        (set cp (fold-prompt-facts (prompt-facts st sid))))
      (when-let [change (prompt-change cp base sections)]
        (store/append st sid prompt-kind change :turn-id tid))
      (prompt-messages (cp :base) (cp :sections)))
    (if cp
      (prompt-messages (cp :base) (cp :sections))
      (prompt-messages base sections))))

(defn system-message
  "The system message SESSION's next request opens on, as it would be sent
  now: its pinned one, or the current one when nothing pins."
  [st session]
  ((turn-prompt st session) 0))

# ------------------------------------------------------------ the replay

(defn- evicted-turns [events]
  (def out @{})
  (each e events
    (when (eviction-fact? e)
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

(defn stub-clip "TEXT cut to WIDTH characters with an ellipsis, or whole." [text width]
  (if (> (length text) width) (string (string/slice text 0 (dec width)) "…") text))

(defn recall-example
  "The recall a stub spells for the seqs strictly between AFTER and BEFORE."
  [after before]
  (string "(recall-log :match \"text\"" (if (pos? after) (string " :after " after) "") " :before " before ")"))

(defn- standing-clause
  "`LBL: ...' naming what ENTRIES -- [POSITION NAME] pairs, oldest first --
  left standing: the newest of each name first, capped with +N more."
  [lbl entries]
  (unless (empty? entries)
    (def names (distinct (map |($ 1) (reverse entries))))
    (def shown (slice names 0 (min 24 (length names))))
    (string lbl ": " (string/join shown " · ")
            (if (> (length names) (length shown)) (string " +" (- (length names) (length shown)) " more") ""))))

(defn- notes-block
  "The block a stub carries for NOTES -- [POSITION LINE] entries, oldest
  first -- or nil: the newest eviction-stub-note-limit lines, the older ones
  disclosed with the recall that reaches them."
  [notes]
  (unless (empty? notes)
    (def shown (slice notes (max 0 (- (length notes) eviction-stub-note-limit))))
    (def earlier (- (length notes) (length shown)))
    (string "[the evicted snippets noted and judged, oldest first; (recall-entry seq) reads one whole"
            (if (pos? earlier) (string "; +" earlier " earlier: (recall-log :before " ((first shown) 0) ")") "")
            "]"
            (string/join (map |(string "\n " ($ 1)) shown)))))

(defn- blocks-block
  "The block list a stub carries for BLOCKS -- [START END TURNS EVICTIONS]
  per eviction, oldest first -- or nil when they are one block."
  [blocks]
  (when (> (length blocks) 1)
    (def blocks (if (<= (length blocks) eviction-stub-block-limit) blocks
                  (let [folded (slice blocks 0 (- (length blocks) eviction-stub-block-limit -1))]
                    [[((first folded) 0) ((last folded) 1) (sum (map |($ 2) folded)) (sum (map |($ 3) folded))]
                     ;(slice blocks (length folded))])))
    (def newest (last blocks))
    (string "[evicted in " (length blocks) " blocks, oldest first; a block's seqs aim a recall: "
            (recall-example (dec (newest 0)) (inc (newest 1))) "]"
            (string/join (seq [[a b n k] :in blocks]
                           (string "\n seq " a "–" b " · " n " turns" (if (> k 1) (string " · " k " evictions") "")))))))

(defn- snippet-line
  "One stub line for the eval whose result is at POSITION and whose form is FORM."
  [position form]
  (def note (activity/snippet-note form))
  (stub-clip (string "seq " position (if note (string " · " note) "")) eviction-stub-line-width))

(defn- evicted-runs
  "The runs of evicted turns among ORDER, the visible turns in their order,
  each @{:turns :start :end :defs :notes :blocks}: what one stub stands for.
  SPANS is turn -> [first last] seq, DEFS and NOTES each turn's [POSITION
  LINE] entries, BY-FACT turn -> the eviction fact that took it."
  [order evicted spans defs notes]
  (def runs @[])
  (var run nil)
  (each t order
    (if (evicted t)
      (do (unless run (set run @{:turns @[] :defs @[] :notes @[] :facts @[]}) (array/push runs run))
        (array/push (run :turns) t)
        (array/concat (run :defs) (get defs t @[]))
        (array/concat (run :notes) (get notes t @[]))
        (array/push (run :facts) (evicted t)))
      (set run nil)))
  (each r runs
    (put r :start (min ;(map |(get-in spans [$ 0] 0) (r :turns))))
    (put r :end (max ;(map |(get-in spans [$ 1] 0) (r :turns))))
    # A block per eviction fact: the turns it took, their span.
    (def blocks @[])
    (eachp [i t] (r :turns)
      (def fact ((r :facts) i))
      (if (and (not (empty? blocks)) (= fact (get (last blocks) 4)))
        (let [b (last blocks)] (put b 1 (get-in spans [t 1] 0)) (put b 2 (inc (b 2))))
        (array/push blocks @[(get-in spans [t 0] 0) (get-in spans [t 1] 0) 1 1 fact])))
    (put r :blocks (map |[($ 0) ($ 1) ($ 2) ($ 3)] blocks)))
  runs)

(defn history-stub-text
  "The stub text standing in for RUN, a run of evicted turns (evicted-runs);
  FIRST when nothing visible comes before it."
  [run first]
  (string "[history evicted: seq " (run :start) "–" (run :end) " · " (length (run :turns)) " turns"
          (if-let [d (standing-clause "defined" (run :defs))] (string " · " d) "")
          " · recall: " (recall-example (if first 0 (dec (run :start))) (inc (run :end))) "]"
          (if-let [b (blocks-block (run :blocks))] (string "\n" b) "")
          (if-let [n (notes-block (run :notes))] (string "\n" n) "")))

(def system-stub-prefix
  "What a message of the harness's own opens with on the wire, carried as
  user text (upstream's SYSTEM-STUB-TEXT)."
  "[system] ")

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

(defn- comma-number [n]
  (def s (string n))
  (def out @"")
  (eachp [i c] s
    (when (and (pos? i) (zero? (% (- (length s) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(defn thinned-result-text
  "What a thinned round keeps of TEXT, the tool result fact at POSITION: its
  head -- cut at a line end inside thinned-result-chars when one falls past
  the middle of it -- and the recall that reads the whole."
  [text position]
  (def limit thinned-result-chars)
  (def newline (last (string/find-all "\n" (string/slice text 0 (min limit (length text))))))
  (def end (if (and newline (> newline (div limit 2))) newline limit))
  (string (string/slice text 0 end) (if (= end newline) "" "…")
          "\n[thinned from " (comma-number (length text)) " characters; (recall-entry " position ") reads it whole]"))

(defn- turn-reliefs
  "Each turn's newest turn.context.evicted fact among EVENTS: turn -> payload."
  [events]
  (def out @{})
  (each e events
    (when (= turn-eviction-kind (e "type"))
      (put out (e "turn_id") (merge (e "payload") {"seq" (e "seq")}))))
  out)

(defn- turn-stub-text [relief]
  (def start (relief "evicted-start-sequence"))
  (def end (relief "watermark"))
  (def rounds (relief "evicted-round-count"))
  (string "[turn history evicted: " rounds " round" (if (= 1 rounds) "" "s") " · seq " start "–" end
          " · recall: " (recall-example (dec start) (inc end)) "]"
          (if-let [n (notes-block (or (relief :notes) []))] (string "\n" n) "")))

(defn- fragments
  "SID's visible conversation as fragments, in log order, and the running
  turn's facts marked: [FRAGMENTS EVENTS]."
  [st sid]
  # A fork sees its parent's conversation up to the fork point, then its
  # own; of the turn tree, only the head's chain (checkpoint.janet).
  (def all-events (checkpoint/composed-events st sid))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def evicted (evicted-turns all-events))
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
                             (array/push (notes t) [(e "seq") (snippet-line (e "seq") (forms (p "call-id")))]))
        "organism.definition_recorded"
        (let [owner (or t current)]
          (unless (defs owner) (put defs owner @[]))
          (array/push (defs owner) [(e "seq") (string (p "name"))])))))
  (def runs (evicted-runs order evicted spans defs notes))
  (def run-of @{})
  (each r runs (put run-of (first (r :turns)) r))
  (def out @[])
  (def stubbed @{})
  (def turn-stubbed @{})
  (each e all-events
    (def t (e "turn_id"))
    (def p (e "payload"))
    (def id (string (e "seq")))
    (def relief (and t (reliefs t)))
    (cond
      (and t (not (visible t))) nil
      (and t (evicted t))
      (when-let [r (run-of t)]
        (unless (stubbed r)
          (put stubbed r true)
          (array/push out @["user" [@{"type" "text" "text" (string system-stub-prefix (history-stub-text r (empty? out)))}] nil t :stub])))
      # A relief's dropped rounds: all of the turn at or below its
      # watermark but the opening input, one stub in their place.
      (and relief (<= (e "seq") (or (relief "watermark") 0))
           (not (and (= "turn.input_committed" (e "type")) (= "started" (p "disposition")))))
      (unless (turn-stubbed t)
        (put turn-stubbed t true)
        (array/push out @["user" [@{"type" "text" "text"
                                    (string system-stub-prefix
                                            (turn-stub-text (merge relief {:notes (filter |(<= ($ 0) (relief "watermark")) (get notes t @[]))})))}]
                          nil t :stub]))
      (case (e "type")
        "turn.input_committed" (array/push out @["user" (or (p "content") []) id t])
        "turn.assistant_message_completed"
        (array/push out @["assistant" (if (and relief (< (e "seq") (relief "seq")))
                                        # a relief takes the reasoning of every round it found standing
                                        (filter |(not= "thinking" ($ "type")) (or (p "blocks") []))
                                        (or (p "blocks") []))
                          id t])
        "turn.tool_result"
        # A backgrounded eval's exit fact is the transcript's, not the
        # model's: its call was answered at the handoff, and the wake tells it.
        (unless (= "exited" (get-in p ["metadata" "background_shell" "status"]))
          (def result (string (p "result")))
          (def text (if (and relief (<= (e "seq") (or (relief "thinned") 0)) (thin-result? result))
                      (thinned-result-text result (e "seq"))
                      result))
          (array/push out @["tool" [@{"type" "tool_result" "id" (p "call-id") "name" (p "tool-name")
                                      "text" (string text "\n" (seq-line (e "seq"))) "is_error" (p "failed")}] id t]))
        # A prompt change stands where it was noticed, as the harness's own
        # message (turn-prompt).
        "turn.context.prompt"
        (when-let [text (p "text")]
          (unless (util/blank? text)
            (array/push out @["user" [@{"type" "text" "text" (string system-stub-prefix text)}] nil t :reminder])))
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
      # a note, or a reminder of the harness's, follows the answers of the calls it met open
      (and (not (empty? open)) (index-of (get f 4) [:note :reminder])) (array/push held f)
      (do (answer-open)
        (push role blocks)
        (when (= role "assistant")
          (each b blocks (when (= "tool_call" (b "type")) (array/push open [(b "id") (b "name")])))))))
  (answer-open)
  msgs)

(defn with-head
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

# ------------------------------------------------------------ the window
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

(defn- positive-integer [v] (when (and (number? v) (= v (math/floor v)) (pos? v)) v))

(defn- env-window []
  (when-let [v (os/getenv "NODECODE_CONTEXT_TOKENS")] (positive-integer (scan-number (string/trim v)))))

(defn configured-window
  "The operator's own window for target T (a provider/target table: \"spec\"
  \"model\"): providers.<id>.models[].context_window, else context.window."
  [t]
  (def row (find |(= (get t "model") (get $ "id")) (or (get-in t ["spec" "models"]) [])))
  (or (positive-integer (get row "context_window"))
      (positive-integer (config/get-in ["context" "window"]))))

(defn- catalog-window [t]
  (positive-integer (get-in (catalog/entry (get t "model") (get t "provider")) ["limit" "context"])))

(def- observations-key "The store state that keeps what windows were learned." "context-window-observations")

(defn- observation-key [t] (string (get t "provider") "/" (get t "model")))

(defn window-observation
  "[floor ceiling] learned for target T's provider and model."
  [st t]
  (def o (when st (store/state-get st observations-key (observation-key t))))
  [(get o "floor") (get o "ceiling")])

(defn observe-window-floor
  "Record that T's model processed TOKENS in one request: the window is at
  least that.  The floor only rises, and clears a ceiling it contradicts."
  [st t tokens]
  (def [floor ceiling] (window-observation st t))
  (when (and (string? (get t "provider")) (string? (get t "model")) (positive-integer tokens)
             (> tokens (or floor 0)))
    (store/state-put st observations-key (observation-key t)
                     @{"floor" tokens "ceiling" (when (and ceiling (< tokens ceiling)) ceiling)})))

(defn observe-window-rejection
  "Record that T's model rejected a request estimated at ESTIMATE tokens as
  over its window: a ceiling, never below a proven floor.  A floor over the
  declared window that this rejection falls beneath is withdrawn first."
  [st t estimate]
  (when (and (string? (get t "provider")) (string? (get t "model")) (positive-integer estimate)
             (not (or (env-window) (configured-window t))))
    (var [floor _] (window-observation st t))
    (def declared (catalog-window t))
    (when (and floor declared (> floor declared) (< estimate floor)) (set floor nil))
    (store/state-put st observations-key (observation-key t)
                     @{"floor" floor "ceiling" (max estimate (or floor 0))})))

(defn window-view
  "Target T's window belief => [window grade floor]: GRADE configured,
  learned, default or unknown; WINDOW nil when no source knows."
  [st t]
  (def operator (or (env-window) (configured-window t)))
  (def prior (or operator (catalog-window t)))
  (def [floor ceiling] (window-observation st t))
  (def window
    (cond operator operator
          (nil? prior) (when ceiling (max (or floor 0) ceiling))
          ceiling (max (or floor 0) (min (max prior (or floor 0)) ceiling))
          (max prior (or floor 0))))
  [window
   (cond (nil? window) "unknown"
         operator "configured"
         (or floor ceiling) "learned"
         "default")
   floor])

(defn window
  "The window target T is held to, or nil when no source knows it."
  [t &opt st]
  ((window-view (or st (organism/store)) t) 0))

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

(defn record-eviction
  "Evict TURNS (ids, oldest first) of SID: one session.context.evicted fact
  saying which, the span of the log they cover and who asked (REASON:
  budget_fill, provider_rejected, operator_requested).  TID is the turn
  that evicted, when one did.  Returns TURNS, or nil when empty."
  [st sid turns reason &opt tid]
  (unless (empty? turns)
    (def wanted (tabseq [t :in turns] t true))
    (var start nil)
    (var end nil)
    (var after nil)
    (each e (store/session-events st sid)
      (def t (e "turn_id"))
      (cond (wanted t) (do (unless start (set start (e "seq"))) (set end (e "seq")))
            (and t end (nil? after) (not (wanted t))) (set after (e "seq"))))
    (store/append st sid eviction-kind
                  @{"turns" turns "reason" reason "evicted-turn-count" (length turns)
                    "evicted-start-sequence" start "evicted-end-sequence" end
                    "retained-from-sequence" (or after (inc (or end 0)))}
                  :turn-id tid)
    turns))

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

(def soft-floor-ratio-default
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

(defn- live-rounds
  "Turn TID's retained rounds as @[start whole bare thin messages], oldest
  first, and its newest relief payload: a round opens at an assistant
  message and holds what follows it until the next.  WHOLE is its estimate,
  BARE without its reasoning, THIN with its long results thinned too."
  [st sid tid]
  (def rounds @[])
  (var relief nil)
  (each e (store/session-events st sid)
    (when (= tid (e "turn_id"))
      (def p (or (e "payload") {}))
      (case (e "type")
        turn-eviction-kind (set relief p)
        "turn.assistant_message_completed"
        (let [blocks (or (p "blocks") [])
              whole (estimate-tokens blocks)
              bare (estimate-tokens (filter |(not= "thinking" ($ "type")) blocks))]
          (array/push rounds @[(e "seq") whole bare bare 1]))
        "turn.tool_result"
        (when-let [r (last rounds)]
          (def text (string (p "result")))
          (def whole (estimate-tokens text))
          (+= (r 1) whole)
          (+= (r 2) whole)
          (+= (r 3) (if (thin-result? text) (estimate-tokens (thinned-result-text text (e "seq"))) whole))
          (++ (r 4)))
        "turn.input_committed"
        (when-let [r (last rounds)]
          (def whole (estimate-tokens (or (p "content") [])))
          (each i [1 2 3] (+= (r i) whole))
          (++ (r 4))))))
  (def watermark (or (get relief "watermark") 0))
  [(filter |(> ($ 0) watermark) rounds) relief])

(defn- relief-payload
  "The turn.context.evicted payload that leaves retained ROUNDS with their
  oldest THIN thinned and their oldest DROP gone, cumulative over RELIEF,
  the turn's newest; nil when it moves neither watermark."
  [rounds relief thin drop reason]
  (def n (length rounds))
  (def before (or (get relief "watermark") 0))
  (def thinned-before (or (get relief "thinned") 0))
  (when (and (< thin n) (< drop n))
    (def watermark (if (pos? drop) (dec ((rounds drop) 0)) before))
    (def thinned (max watermark thinned-before (if (pos? thin) (dec ((rounds thin) 0)) 0)))
    (when (or (> watermark before) (> thinned thinned-before))
      @{"watermark" watermark "thinned" thinned "reason" reason
        "evicted-start-sequence" (or (get relief "evicted-start-sequence") (when (pos? drop) ((rounds 0) 0)))
        "evicted-round-count" (+ (or (get relief "evicted-round-count") 0) drop)
        "evicted-message-count" (+ (or (get relief "evicted-message-count") 0)
                                   (sum (map |($ 4) (array/slice rounds 0 drop))))})))

(defn- thinned-count [rounds relief]
  (count |(<= ($ 0) (or (get relief "thinned") 0)) rounds))

(defn live-relief-plan
  "How live turn TID gives back OVER estimated tokens within itself: [thin
  drop], its oldest THIN retained rounds thinned and its oldest DROP gone,
  all but the newest live-whole-rounds thinned first; nil when it has fewer
  than two rounds."
  [st sid tid over]
  (def [rounds relief] (live-rounds st sid tid))
  (def n (length rounds))
  (when (>= n 2)
    (def thinned (thinned-count rounds relief))
    (var thin-to (max thinned (- n live-whole-rounds)))
    (var drop 0)
    (defn recovered []
      (sum (seq [i :range [0 n] :let [r (rounds i)]]
             (- (r 1) (cond (< i drop) 0 (< i thin-to) (r 3) (r 2))))))
    # one round at the least, so the relief is a fact
    (while (and (< thin-to (dec n)) (or (= thin-to thinned) (< (recovered) over))) (++ thin-to))
    (while (and (< (recovered) over) (< drop (dec n))) (++ drop))
    # with nothing left to thin, the oldest round goes
    (when (and (= thin-to thinned) (zero? drop)) (set drop 1))
    [thin-to drop]))

(defn soft-relief-plan
  "How live turn TID gives back OVER estimated tokens with no round leaving:
  [thin 0], its oldest THIN rounds thinned, or nil when the rounds it may
  thin, all but the newest live-whole-rounds, give back less than LEAST --
  a relief rewrites the prompt cache from its first thinned round on, so
  one that gives back less is no relief."
  [st sid tid over least]
  (def [rounds relief] (live-rounds st sid tid))
  (def n (length rounds))
  (def cap (- n (max 1 live-whole-rounds)))
  (when (pos? cap)
    (def thinned (thinned-count rounds relief))
    (var thin-to thinned)
    (var recovered (sum (seq [i :range [thinned n] :let [r (rounds i)]] (- (r 1) (r 2)))))
    (while (and (< thin-to cap) (or (= thin-to thinned) (< recovered over)))
      (def r (rounds thin-to))
      (+= recovered (- (r 2) (r 3)))
      (++ thin-to))
    (when (and (> thin-to thinned) (>= recovered least))
      [thin-to 0])))

(defn record-relief
  "Record the relief PLAN ([thin drop]) of live turn TID of SID for REASON:
  one turn.context.evicted fact.  Returns its payload, or nil when the plan
  moves nothing."
  [st sid tid plan reason]
  (def [rounds relief] (live-rounds st sid tid))
  (when-let [p (and plan (relief-payload rounds relief (plan 0) (plan 1) reason))]
    (store/append st sid turn-eviction-kind p :turn-id tid)
    p))

(defn evict-one-step
  "One recovery eviction step after a provider's context rejection (or the
  governor's, REASON saying which): the oldest retained turn but the live
  one TID when one exists, else the live turn's rounds thinned while any
  but its newest live-whole-rounds is still whole, and half its retained
  rounds once none is.  Returns true when it moved anything."
  [st sid tid reason]
  (def step (take 1 (evict-for-budget st sid tid -1)))
  (if (not (empty? step))
    (do (record-eviction st sid step reason tid) true)
    (when tid
      (def [rounds relief] (live-rounds st sid tid))
      (def n (length rounds))
      (def thinned (thinned-count rounds relief))
      (def thin (max thinned (- n live-whole-rounds)))
      (truthy? (record-relief st sid tid
                              (if (> thin thinned) [thin 0] [thinned (max 1 (div n 2))])
                              reason)))))

(defn- prompt-estimate
  "The estimate of a request carrying SYSTEM, HEAD, TOOLS and SID's replay."
  [st sid system head tools]
  (+ (estimate-tokens (or system "")) (estimate-tokens (or tools []))
     (estimate-tokens (messages st sid {:head head}))))

(defn- tokens-text [v]
  (def v (or v 0))
  (defn tenths-of [unit suffix]
    (def tenths (math/floor (/ (+ (* v 10) (math/floor (/ unit 2))) unit)))
    (string (math/floor (/ tenths 10)) (if (pos? (% tenths 10)) (string "." (% tenths 10)) "") suffix))
  (cond (< v 1000) (string/format "%d" v) (< v 999950) (tenths-of 1000 "k") (tenths-of 1000000 "M")))

(def context-warning
  "What the model reads once its window crosses the eviction line: the
  size, the line, and the one call that moves first."
  "[context %s of %s, past the %d%% line: the next request evicts your oldest history unless it shrinks first. (context :drop SPANS :keep IDS :note TEXT) shrinks it in one call, and the note keeps what you still need. One warning until it shrinks.]")

(defn govern
  "Keep SID's next request inside WINDOW before it goes out (upstream's
  choose-history-boundary and warned-before-evicting-p).  Past the trigger
  the model is warned first, once (a reminder fact; LIVE, the turn's live
  table, keeps :context-warned), unless the request is past the whole
  window; past it again, whole turns but the live one TID leave, oldest
  first, toward the floor, and still past it the live turn relieves itself.
  Under the trigger and past the soft ceiling, the live turn's settled
  results thin toward the soft floor.  A nil WINDOW is unknown and arms
  nothing.  Returns :warned, :evicted (the history floor moved), :relieved
  (only the live turn did), or nil."
  [st sid tid window system head tools &opt live]
  (when (and window (pos? window))
    (def trigger (* window eviction-trigger-ratio))
    (def floor (* window eviction-floor-ratio))
    (def fixed (+ (estimate-tokens (or system "")) (estimate-tokens (or tools []))))
    (def est (prompt-estimate st sid system head tools))
    (cond
      (and (> est trigger) live tid (not (live :context-warned)) (<= est window))
      (do (store/append st sid prompt-kind
                        @{"text" (string/format context-warning (tokens-text (math/round est)) (tokens-text window)
                                                (math/round (* 100 eviction-trigger-ratio)))}
                        :turn-id tid)
          (put live :context-warned true)
          :warned)
      (> est trigger)
      (let [out (evict-for-budget st sid tid (- floor fixed))
            evicted (record-eviction st sid out "budget_fill" tid)
            after (if evicted (prompt-estimate st sid system head tools) est)
            relieved (when (> after trigger)
                       (record-relief st sid tid (live-relief-plan st sid tid (- after floor)) "budget_fill"))]
        (cond evicted :evicted relieved :relieved))
      (do
        (when live (put live :context-warned nil))
        (when-let [ceiling (soft-ceiling)]
          (when (and tid (< ceiling est trigger))
            (def soft-floor (* ceiling (soft-floor-ratio)))
            (when (record-relief st sid tid (soft-relief-plan st sid tid (- est soft-floor) (- ceiling soft-floor))
                                 "soft_ceiling")
              :relieved)))))))

(def max-overflow-recoveries
  "How many rejection-driven eviction steps one provider call may take
  before the overflow error stands: each drops the oldest retained turn or
  half the live turn's rounds, so 8 cover a ~256x overshoot, and the bound
  keeps a 400 that merely matches the needles from evicting a session."
  8)

(def overflow-needles
  "What a 400's detail says when the request was over the model's window."
  ["context" "prompt is too long" "input token count"])

(defn overflow-error?
  "Whether provider error ERR (a {:provider-error :status} table) is the
  provider's context rejection: a 413, or a 400 (or an in-stream error
  with no status) whose detail names one of overflow-needles."
  [err]
  (when (dictionary? err)
    (def status (err :status))
    (def detail (string/ascii-lower (string (or (err :provider-error) ""))))
    (or (= status 413)
        (and (or (= status 400) (and (nil? status) (not (err :transport)))) (err :provider-error)
             (truthy? (some |(string/find $ detail) overflow-needles))))))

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

# --- recall-log: the model-facing history read
#
# Port of recall.lisp.  The log is lossless and eviction only moves what
# the window shows: what leaves the window never leaves the log.  Scan
# large, return small: recall-log matches over the payloads and returns
# clipped one-line rows, because its output prints straight back into the
# window eviction just freed; recall-entry returns one body whole.

(def recall-kinds
  "The conversational kinds recall-log scans by default: operator input,
  assistant answers, and the tool traffic between them."
  ["turn.input_committed" "turn.assistant_message_completed" "turn.tool_call_started" "turn.tool_result"])

(defn- like-peg
  "SQL LIKE PATTERN (% any run, _ one character) as a PEG finding it
  anywhere in a lowercased text: ASCII case-insensitive."
  [pattern]
  (def parts @[])
  (var lit @"")
  (defn flush [] (unless (empty? lit) (array/push parts (string lit)) (set lit @"")))
  (each c (string/ascii-lower pattern)
    (case c
      (chr "%") (do (flush) (array/push parts '(any 1)))
      (chr "_") (do (flush) (array/push parts '(+ (range "\x00\x7F") (* (range "\xC0\xFF") (any (range "\x80\xBF"))) 1)))
      (buffer/push-byte lit c)))
  (flush)
  (peg/compile ~(* ,;parts)))

(defn- without-reasoning
  "PAYLOAD less the message's thinking: recall never hands the model its
  own thinking back."
  [p]
  (if (and (dictionary? p) (p "blocks"))
    (merge p {"blocks" (filter |(not= "thinking" (get $ "type")) (p "blocks"))})
    p))

(defn- recall-text [e]
  (def p (or (e "payload") {}))
  (case (e "type")
    "turn.input_committed" [:role (or (p "role") "user")
                            (string/join (seq [b :in (or (p "content") []) :when (b "text")] (b "text")) "\n")]
    "turn.assistant_message_completed" [:role "assistant"
                                        (string/join (seq [b :in (or (p "blocks") []) :when (= "text" (b "type"))] (b "text")) "")]
    "turn.tool_call_started" [:tool (p "tool-name") (or (p "arguments") (json/encode (or (p "input") {})))]
    "turn.tool_result" [:tool (p "tool-name") (string (or (p "result") ""))]
    [nil nil nil]))

(defn- clip-row-text [text n]
  (def cut (if (> (length text) n)
             (let [end (do (var i n) (while (and (pos? i) (= 0x80 (band (text i) 0xC0))) (-- i)) i)]
               (string (string/slice text 0 end) "…"))
             text))
  (string/join (string/split "\n" (string/replace-all "\t" " " (string/replace-all "\r" " " cut))) " "))

(defn recall-row
  "One row of event E: @{:seq :at :kind [:turn] [:role R | :tool T]
  [:duration-ms] [:text]} -- never the message's thinking.  CLIP cuts the
  body to that many characters on one line; nil leaves it whole."
  [e &opt clip]
  (def [key speaker text] (recall-text e))
  (def row @{:seq (e "seq") :at (e "occurred_at") :kind (e "type")})
  (when (e "turn_id") (put row :turn (e "turn_id")))
  (when key (put row key speaker))
  (when-let [ms (and (= "turn.tool_result" (e "type")) (get-in e ["payload" "duration-ms"]))] (put row :duration-ms ms))
  (when (and text (not (empty? text))) (put row :text (if clip (clip-row-text text clip) text)))
  row)

(defn recall-log
  "Scan SID's log and return clipped rows, oldest first.  :match is a SQL
  LIKE fragment (%% and _ wildcards, ASCII case-insensitive) tested against
  the payload less its thinking; :kinds narrows to a kind or a list of them
  (default recall-kinds); :before and :after bound by :seq, the numbers
  eviction stubs cite.  The scan reads the events the session composes --
  its own and each ancestor's up to its fork -- including turns an undo
  hid.  When more rows match than :limit (20), the newest are returned and
  the first element is (:matched N :showing M): page older with :before.
  Each body is clipped to :clip (200) characters; (recall-entry seq) reads
  one whole."
  [st sid & options]
  (def {:match pattern :kinds kinds :before before :after after :limit limit :clip clip} (table ;options))
  (unless sid (error "recall-log has no session scope: no ambient session is bound (evaluate inside a turn) and no :session-id was passed"))
  (def limit (or limit 20))
  (unless (and (int? limit) (pos? limit)) (error "recall-log's :limit must be a positive integer"))
  (def kinds (cond (nil? kinds) recall-kinds (indexed? kinds) (if (empty? kinds) recall-kinds kinds) [kinds]))
  (def kinds (map string kinds))
  (def pat (when pattern (like-peg (string pattern))))
  (def found @[])
  (each e (checkpoint/composed-events st sid)
    (when (and (index-of (e "type") kinds)
               (or (nil? before) (< (e "seq") before))
               (or (nil? after) (> (e "seq") after))
               (or (nil? pat) (peg/find pat (string/ascii-lower (json/encode (without-reasoning (e "payload")))))))
      (array/push found e)))
  (def shown (array/slice found (max 0 (- (length found) limit))))
  (def rows (map |(recall-row $ (if (nil? clip) 200 clip)) shown))
  (if (> (length found) (length rows))
    @[[:matched (length found) :showing (length rows)] ;rows]
    rows))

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
# the history here).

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
      "session.context.evicted" (set pending true)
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
    (def evicted-after (and newest (find |(and (eviction-fact? $) (> ($ "seq") (newest "seq"))) events)))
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
  "[window grade]: the window target T's next request is held to and where
  it came from (window-view); nil and unknown without a target."
  [st &opt t]
  (if (and t (get t "model")) (let [[w g] (window-view st t)] [w g]) [nil "unknown"]))

(defn- percent-text [n whole]
  (if (and whole (pos? whole)) (string/format "%.1f%%" (* 100 (/ n whole))) "?"))

(defn context-summary
  "The line under /context's title => [text tone]: what it runs on, where
  the window came from and where eviction starts -- or, in the danger
  tone, that the next request evicts."
  [about grade window total]
  (def trigger (math/round (* 100 eviction-trigger-ratio)))
  (cond
    (nil? window)
    [(string (if about (string about " · ") "") "window unknown · nothing evicts until a window is known") :muted]
    (>= total (* window eviction-trigger-ratio))
    [(string "past the " trigger "% line: the next request evicts the oldest turns") :danger]
    [(string (if about (string about " · ") "") grade " window · evicts at " trigger "% ("
             (tokens-text (math/floor (* window eviction-trigger-ratio))) "), down to "
             (math/round (* 100 eviction-floor-ratio)) "%") :muted]))

(defn context-answer
  "/context's answer for SID => @{\"text\" ... \"context\" ...}: the
  occupancy readout, and the breakdown a shell draws its picker from.
  ARGS opens a part (prompt, tools, history) or `time', each round's
  prompt from the log.  ABOUT names the target."
  [st sid args &named system tools running about target]
  (def asked (string/ascii-lower (string/trim (or args ""))))
  (def part (find |(= asked (string ($ 0))) context-parts))
  (def [window grade] (context-window-view st target))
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
                           "occupancy: " mark (tokens-text (b :total))
                           (if window
                             (string " / " (tokens-text window)
                                     " (" (percent-text (b :total) window) ") · free " (tokens-text (max 0 (- window (b :total))))
                                     " (" grade ")")
                             " · window unknown")
                           (if (b :estimated) " · no provider round yet, estimated from the record" "") "\n"
                           "parts: " (tokens-text (+ ((get (b :parts) 0) :tokens) ((get (b :parts) 1) :tokens))) " standing (prompt "
                           (tokens-text ((get (b :parts) 0) :tokens)) " · tools " (tokens-text ((get (b :parts) 1) :tokens)) ") · "
                           (tokens-text (history "tokens")) " history (" (length units) " turn" (if (= 1 (length units)) "" "s")
                           " kept) · evictable: " (if (pos? evictable) (string evictable " turns") "none"))
            "context" data})))))
