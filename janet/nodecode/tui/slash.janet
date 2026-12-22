# slash.janet -- the slash command catalog: every builtin's name, aliases,
# description and help words, the gateway's cell commands beside them, the
# dropdown's suggestions, the parse of a typed line and the no-arguments
# gate.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/slash.lisp's catalog half.  The entries carry upstream's
# names, aliases, descriptions and help words; what each runs lives in
# tui/commands.janet (`slash-handlers` there) and tui/home-commands.janet,
# the line shell's handlers (shell/slash-command) answering what has no
# dialog.

(import ../registry)
(import ../catalog)
(import ../cells)
(import ../util)
(import ../verbs)

(defn entry
  "One catalog entry: NAME (no slash), DESCRIPTION, and :aliases
  :help-detail :keybind :owner :trigger :guarded among KVS.  :args is
  what a command that takes words takes, as its usage line shows them;
  :own-help marks one whose own words include help (/profile help)."
  [name description & kvs]
  (merge @{:name name :description description :aliases [] :args nil :own-help false :help-detail "" :keybind nil
           :owner nil :trigger nil :guarded false}
         (table ;kvs)))

(registry/defl slash-catalog :value
  "The builtin catalog, in the dropdown's and the help dialog's order."
  @[(entry "help" "Show commands and key bindings" :args "[WORDS]" :own-help true :keybind :help)
    (entry "clear" "Start a fresh session" :aliases ["new"])
    (entry "sessions" "Pick a session and switch to it" :args "[ID|NAME]" :aliases ["agents" "resume"] :keybind :sessions-dialog
           :help-detail "A session's id, or its name in any case, opens that session; alone, it lists the sessions to pick from")
    (entry "rename" "Name this session, or show its name" :args "[NAME]"
           :help-detail "The name /sessions and the web sidebar show: one line, at most 64 characters. It shows the name, asks for a new one, or gives back the name the first prompt makes. F2 on a row in /sessions renames that session")
    (entry "export" "Save this session as Markdown" :args "[PATH]"
           :help-detail "The prompts, the answers, the plans and one line per call, as the transcript shows them, in a file named after the session: in this session's folder (the one the footer names), or in a folder or at a file it asks for, a relative path read from that folder. Reasoning and a call's output stay out; the web page's Markdown button saves the same file")
    (entry "execs" "Watch an exec's live output or how it ended, or interrupt it"
           :help-detail "The band shows a pending exec in a five-line window; /execs opens the exec's retained output at panel height, live while it runs. Ctrl+X there interrupts it (the soft abort), Delete the same; Esc closes, or goes back to the list it was opened from. The last execs that ended here stay listed with how each ended and its last lines. With more than one exec, a picker opens first, running ones on top, and Enter opens one")
    (entry "answer" "Answer the oldest open question"
           :help-detail "A question put away with Esc stays open: /answer puts it back up, as a click on the status line's question count does. Typing a choice's number or words and pressing Enter answers it too")
    (entry "cancel" "Stop the running turn, as Esc does"
           :help-detail "Prompts queued behind the turn come back to the composer")
    (entry "tree" "Browse the session tree: continue from a turn, or rewind" :aliases ["checkpoints" "rewind"] :guarded true)
    (entry "undo" "Rewind the last turn" :guarded true)
    (entry "redo" "Return to the branch the last rewind left" :guarded true)
    (entry "fork" "Fork a new session at the current head")
    (entry "changes" "List every file this session's calls changed" :guarded true
           :help-detail "Newest first, with the lines added and removed and the turns that touched each; Enter opens the file, Right lists its calls")
    (entry "history" "Pick a past prompt into the composer" :keybind :history-dialog :guarded true)
    (entry "themes" "List themes or switch the active theme" :args "[THEME]")
    (entry "settings" "Browse and change settings" :guarded true
           :help-detail "The settings this organism reads on one sheet in the middle of the window, each one's value on its row: the theme, the transcript view, the default model, its reasoning effort, the providers, the chat channels, the notifications (popups and the bell at a turn's end) and the account. Enter opens the dialog that changes it")
    (entry "models" "Show or change the main, auxiliary, decider and backup models" :args "[main|auxiliary|decider|backup|PROVIDER MODEL]" :guarded true :aliases ["model"]
           :help-detail "Opens on Main, each provider's models under its name: Main is this session's model and the one new sessions start on, and after choosing one its reasoning effort view opens too. Tab moves to Auxiliary, the model side work runs on, to Decider, and to Backup, the models tried in order when one fails. Connect a provider… saves a provider's key. /model PROVIDER MODEL (or provider/model) sets this session's model, and the one new sessions start on, at once, when the provider lists it; /models backup, or another tab's name, opens on that tab")
    (entry "evict" "Drop the oldest turns from the model's context" :args "[all|half|quarter|three quarters|PERCENT|through TURN]" :aliases ["compact"]
           :help-detail "Drop the oldest turns of this session from the model's context: half, a quarter, three quarters or all of them, or every turn through one picked in /context's history list")
    (entry "context" "Show this session's context window and usage" :args "[prompt|tools|history|time]"
           :help-detail "Occupancy (the newest provider round's prompt) over the effective window -- configured or the default -- split into its parts: the standing prompt, the tools and the history. A part opens to what it holds, history to its turns, where Enter evicts through one; over time charts each round's prompt from the log")
    (entry "btw" "Ask a quick side question about this session, outside its turns" :args "QUESTION"
           :help-detail "The auxiliary model answers from the session's recent turns in a pane over the composer; nothing joins the conversation. Type a line there and Enter to follow up; Esc closes")
    (entry "status" "Nodecode right now: attention, runtime, services and today's usage" :guarded true
           :help-detail "A read-only overview of the serving organism: warnings first, version/profile/uptime, default model, active turns and today's API-equivalent usage across this store. Enter refreshes; Esc closes")
    (entry "usage" "What every session spent: today, 7 days, 30 days or all" :args "[today|7 days|30 days|all]"
           :help-detail "Spend at catalog prices, model calls, the cache share and what it saved across every session. Tab moves between today, 7 days, 30 days and all")
    (entry "account" "Your nodecode.ai account: the plan's requests left and the API credit" :guarded true
           :help-detail "The plan's slab and the API credit's side by side, read again from nodecode.ai when it opens. Not signed in, it says so: /login signs in")
    (entry "privacy" "Who can read a prompt to the chosen model, and how it gets there" :guarded true
           :help-detail "Measured once when a model is chosen: TLS, post-quantum key exchange, interception and Cloudflare in front; then what the provider's terms say about storing, training and ZDR. Private only for NODECODE's own endpoint; a provider not on the list reads unknown")
    (entry "login" "Sign in to your nodecode.ai account, to run on its API credit" :guarded true
           :help-detail "nodecode.ai opens in your browser with this machine's code in the page, and you sign in with your nodecode.ai account and allow the machine. Over ssh, open the page the status line names on any device. The key is saved in this home's auth.json")
    (entry "logout" "Sign out of your nodecode.ai account on this machine" :guarded true
           :help-detail "Takes the account's key out of this home's auth.json and forgets the machine link, so nothing here reaches the account any more. Same as nodecode logout; /login signs in again")
    (entry "details" "Set the transcript view: Developer or Standard" :args "[developer|standard]"
           :help-detail "Ctrl+O switches between the two views. Standard (default) groups a turn's calls under one line, each with a plain comment. Developer shows every call on its own as its code and previews its output. It offers the two, the one in use marked")
    (entry "cells" "Every cell: turn one on or off, see why one failed, make a new one" :args "[new NAME|new WHAT IT DOES]" :guarded true
           :help-detail "A sheet in the middle of the window: this machine's cells, those that need a look first. The chosen one is laid open beside the list: what it is for, its failure whole, the commands it adds, whether it runs, its folder. Space turns it on or off; Enter on a shipped cell not installed installs it")
    (entry "generations" "The history of this organism, and the way back to a change in it" :guarded true
           :help-detail "A generation is the organism as it stood once a fresh child proved its folder. A sheet of them, newest first; the one you stand on is marked, and Enter on an older one goes back to it after a confirm")
    (entry "snapshot" "Take a snapshot: this organism frozen whole, values and all" :guarded true)
    (entry "snapshots" "Your snapshots: switch between them, rename, delete" :args "[switch NAME|fresh|restore NAME|delete NAME|rename NAME NEW]" :guarded true
           :help-detail "The snapshots this machine keeps, newest first, and Fresh from files. Enter switches the organism to a row in place; F2 renames a snapshot; Delete removes one after a confirm")
    (entry "doctor" "What this organism is missing, and what to do about it"
           :help-detail "The model pin this shell will actually bind, every cell folder that failed and why; then it looks: the store read back whole, the build, git, config.jsonc -- each with the remedy where there is one")
    (entry "backup" "Back this home up whole: sessions, config, keys, memory, skills, cells"
           :help-detail "One archive in this home's backups/ folder (~/.nodecode/backups/ by default), readable by you alone: a copy of the store taken while it runs, config.jsonc, auth.json and secrets/, memory, skills, SOUL.md and the cell folders. It holds your keys; the web page's Settings pane lists, downloads and restores them")
    (entry "profile" "Profiles: walk your homes and switch to one, or run a verb on them" :args "[NAME|VERB]" :own-help true :aliases ["profiles"]
           :help-detail "A profile is a home of its own -- config, secrets, store, layer -- under ~/.nodecode/profiles/<name>/. /profile opens the roster: Enter relaunches this shell in the home you picked; Right on a home offers the rest -- run it here, boot it by default, delete it -- and the row under the homes makes another")
    (entry "gateway" "Set up a chat channel (Telegram, Slack, Discord) or see which run" :args "[setup [CHANNEL]]"
           :help-detail "Where it stands, and a chat channel -- Telegram, Slack, Discord -- set up step by step: the bot's token, the people it answers, a test message")
    (entry "web" "Show the web page's link and open it in a browser tab"
           :help-detail "Shows the link to this organism's web page and opens it in your browser; with no display here, open the link in a browser on this machine. The operator token rides after the link's #, which a browser never sends to a server: keep the link to yourself. Needs the web cell: turn web on in /cells")
    (entry "setup" "Set up the organism" :guarded true
           :help-detail "Connect a provider, pick a model and its reasoning effort")
    (entry "import" "Bring another coding agent's home into this one: preview first, then apply" :args "[AGENT|FOLDER|OWNER/REPO]"
           :help-detail "Reads another harness's home -- providers, instructions, memory, skills, MCP servers, channels, cron, sessions -- and shows what would land before anything does. It asks where to read from first: every agent found here, or a folder; the preview then lands it as planned. /import AGENT (claude, codex, …) or /import FOLDER reads that one without asking; /import OWNER/REPO (or an https URL) brings a GitHub repository's skills and MCP servers")
    # Its help asks the model for the rungs it offers (commands/set-effort-named).
    (entry "think" "Set how hard the model reasons" :args "[EFFORT]" :aliases ["effort"] :own-help true
           :help-detail (string "The model's reasoning rungs, default and those of "
                                (string/join (array/slice catalog/effort-ladder 0 -2) ", ") " and " (last catalog/effort-ladder)
                                " it offers: the one picked applies from the next turn, and in new sessions too while this one runs the default model; Default picks the model's own"))
    (entry "gc" "Show collection cost and stall attribution" :args "[show|reset]"
           :help-detail "The collection counters and the UI spans a collection stalled, or a fresh window to count them in")
    (entry "exit" "Exit the organism" :aliases ["quit"] :guarded true)])

(var gateway-commands
  "The cell commands the attached gateway serves, as catalog entries."
  @[])

(defn- names-of [e] [(e :name) ;(e :aliases)])

(defn find-builtin "The builtin NAME or an alias of it names, else nil." [name]
  (when (string? name)
    (def n (string/ascii-lower name))
    (find |(index-of n (names-of $)) slash-catalog)))

(defn set-gateway-commands
  "Replace the copy of the gateway's cell commands with ENTRIES, as GET
  /api/gateway/slash lists them ({\"name\" \"description\" \"session\"
  \"trigger\" \"reads\" \"args\"} each); a name a builtin answers to, or a blank one,
  is dropped.  Of a command's reads the ones this shell knows are kept
  (:draft); a newer gateway's others drop."
  [entries]
  (set gateway-commands
       (seq [e :in (or entries [])
             :let [name (get e "name")
                   trigger (get e "trigger")
                   reads (get e "reads")
                   args (get e "args")]
             :when (and (string? name) (pos? (length name)) (not (find-builtin name)))]
         (entry name (let [d (get e "description")] (if (string? d) d "")) :owner :gateway
                :session (not= false (get e "session"))
                :trigger (when (and (string? trigger) (pos? (length trigger))) trigger)
                :reads (if (and (indexed? reads) (index-of "draft" reads)) [:draft] [])
                :args (when (and (string? args) (pos? (length args))) args)))))

(var fallback-names
  "Names the line shell's handlers answer (tui/commands fills it): a line
  naming one is no unknown command."
  @[])

(defn find-gateway-command "The cell command NAME names, else nil." [name]
  (when (string? name)
    (def n (string/ascii-lower name))
    (find |(= n (string/ascii-lower ($ :name))) gateway-commands)))

(defn find-command "The entry NAME or an alias of it names, else nil." [name]
  (or (find-builtin name) (find-gateway-command name)))

(defn command-label "ENTRY's display form, its /name." [e] (string "/" (e :name)))

(defn- near-names
  "The command names WORD is a slip of (`stauts' -> status, `sett' ->
  settings): verbs/nearest-words over every name and alias, or nil."
  [word]
  (verbs/nearest-words (string/ascii-lower word) (mapcat names-of [;slash-catalog ;gateway-commands])))

(def- wide-spaces
  "The Unicode spaces a line pasted from a page or a chat carries where a
  space is meant (no-break, en to hair, narrow no-break, ideographic, the
  zero-width one): each ends a command's name as a space does."
  ["\u00a0" "\u1680" "\u2000" "\u2001" "\u2002" "\u2003" "\u2004" "\u2005" "\u2006"
   "\u2007" "\u2008" "\u2009" "\u200a" "\u200b" "\u202f" "\u205f" "\u3000"])

(defn- plain-spaced "TEXT with each wide space a plain one." [text]
  (var t (string (or text "")))
  (each w wide-spaces (when (string/find w t) (set t (string/replace-all w " " t))))
  t)

(defn- prefix? [prefix name]
  (and (<= (length prefix) (length name))
       (= (string/ascii-lower prefix) (string/ascii-lower (string/slice name 0 (length prefix))))))

(defn suggestions
  "Catalog entries whose name or an alias starts with TEXT's bare /prefix:
  a whole-name match first, then those whose own name starts with it, then
  those only an alias matches, each in catalog order; nil once the text
  holds a blank.  Blanks before the slash are passed over, as
  parse-slash-input passes them: ` /sta' runs /status on Enter, so the
  menu offers it."
  [text]
  (def value (string/triml (plain-spaced text)))
  (when (and (string/has-prefix? "/" value) (not (find |(index-of $ [32 9 10 13]) value)))
    (def p (string/slice value 1))
    (def matched (filter (fn [e] (some |(prefix? p $) (names-of e))) [;slash-catalog ;gateway-commands]))
    (def whole (filter (fn [e] (some |(= (string/ascii-lower p) (string/ascii-lower $)) (names-of e))) matched))
    (def rest (filter |(not (index-of $ whole)) matched))
    [;whole ;(filter |(prefix? p ($ :name)) rest) ;(filter |(not (prefix? p ($ :name))) rest)]))

(defn begun-name
  "The name of entry E that PREFIX begins, as the slash menu matched it:
  its own name when that begins with PREFIX, else the first alias that
  does (`eff' -> effort, not think)."
  [e prefix]
  (find |(prefix? prefix $) (names-of e)))

(defn- begun-names
  "The names the commands WORD begins go by, each as the slash menu
  matched it (begun-name): what an unknown-command answer names."
  [word]
  (distinct (map |(begun-name $ word) (suggestions (string "/" word)))))

(defn parse-slash-input
  "[name args typed] of a slash TEXT, NAME lowercased without its slash,
  ARGS the trimmed tail, TYPED the name as typed (a refused line goes back
  as it was); nil when TEXT is no slash command.  A first word holding
  another / names no command but a path (`/etc/hosts explain this'), and
  `//' escapes a line meant as text: both are prompts.  A command's name
  with a slash after it and no such folder (`/help/') is a slip, kept as
  the name typed so it is refused as an unknown command, not sent; so
  is one with words after that slash (`/status/x'), a near spelling of a
  command's name before it (`/sett/STAT', `/stauts/x'), a command's first
  letters before it (`/se/import zzz', never one letter: `/c/Users/me' and
  `/d/x' are drive paths), and a single word with a slash after it
  (`/sts/'), when no such top folder is there."
  [text]
  (def t (string/trim (plain-spaced text)))
  (when (string/has-prefix? "/" t)
    (def rest (string/slice t 1))
    (def end (or (find-index |(index-of $ [32 9 10 13]) rest) (length rest)))
    (def name (string/slice rest 0 end))
    (def top (first (string/split "/" name)))
    (def slip (and (string/find "/" name) (> (length top) 1) (not (os/stat (string "/" top)))
                   (or (let [begun (length (begun-names top))]
                         (if (zero? begun) (near-names top) (<= begun 4)))
                       (and (string/has-suffix? "/" name) (= 1 (length (string/find-all "/" name)))))))
    (when (or slip (not (string/find "/" name)))
      [(string/ascii-lower name) (string/trim (string/slice rest end)) name])))

(defn prompt-text
  "TEXT as the prompt it sends: a line escaped with `//' loses one slash."
  [text]
  (def t (string/triml (or text "") " \t"))
  (if (string/has-prefix? "//" t) (string/slice t 1) text))

(defn slash-input?
  "Whether TEXT is a command line: its first non-blank character the
  command prefix, and no path or `//' escape (parse-slash-input)."
  [text]
  (truthy? (parse-slash-input text)))

(defn escaped-text
  "A prompt TEXT as it is typed to send it again: one the composer would
  read as a command (`/hello') or strip (`//x') gets its `//' escape back,
  so prompt-text gives TEXT again.  For prompts going back into the
  composer or its history."
  [text]
  (def t (string/triml (or text "") " \t"))
  (if (or (slash-input? text) (string/has-prefix? "//" t)) (string "/" t) text))

(def- action-verbs
  "What a command that acts rather than opens a dialog does alone, for the
  no-arguments gate's line."
  {"clear" "starts a fresh session" "undo" "rewinds the last turn"
   "redo" "returns to the branch the last rewind left" "fork" "forks here"
   "snapshot" "takes a snapshot of this organism" "backup" "backs this home up" "web" "opens a browser tab"
   "cancel" "stops the running turn" "answer" "opens the oldest open question"
   "execs" "lists this window's execs" "login" "starts a sign-in to nodecode.ai"
   "logout" "signs you out of nodecode.ai on this machine"
   "doctor" "lists what this organism is missing"})

(defn words-required?
  "Whether entry E runs only with words: its :args not in brackets
  (`QUESTION', not `[WORDS]')."
  [e]
  (truthy? (and e (e :args) (not (string/has-prefix? "[" (e :args))))))

(defn- arg-opens-on?
  "Whether one of entry E's :args' choices opens on one of PLACEHOLDERS."
  [e placeholders]
  (truthy? (when-let [a (and e (e :args))]
             (some (fn [choice] (index-of (first (string/split " " (string/trim choice))) placeholders))
                   (string/split "|" (string/trim a "[] "))))))

(defn takes-text?
  "Whether entry E's words may be any text, so a trailing ? or help is part
  of them (`/rename Why ?', `/btw what ?'): it runs only with words
  (words-required?), or one of its :args' choices opens on a NAME, an ID, a
  PATH, a FOLDER or WORDS (`[ID|NAME]', `[AGENT|FOLDER|OWNER/REPO]'), not a
  verb or a pick from a list (`[EFFORT]', `[switch NAME|fresh]')."
  [e]
  (or (words-required? e) (arg-opens-on? e ["NAME" "ID" "PATH" "FOLDER" "WORDS"])))

(defn takes-path?
  "Whether entry E's words may be a path: one of its :args' choices opens on
  a PATH or a FOLDER (`[PATH]', `[AGENT|FOLDER|OWNER/REPO]')."
  [e]
  (arg-opens-on? e ["PATH" "FOLDER"]))

(defn quote-refusal
  "What the command typed as NAME, entry E, says of ARGS opening with a
  quote it never closes (verbs/unclosed-quote-text), or being quotes round
  nothing (verbs/empty-quotes-text), or nil: asked before any command that
  takes a word reads it.  A question (/btw) is any text, its quotes its
  own; one whose words may be any text (takes-text?) reads quotes round
  nothing itself: `/rename \"\"' clears the name, `/help \"\"' searches for
  nothing."
  [e name args]
  (when (and (e :args) (not (words-required? e)))
    (def what (cond (takes-path? e) "path" (arg-opens-on? e ["NAME"]) "name" "word"))
    (or (verbs/unclosed-quote-text args what name)
        (when (and (not (util/blank? args)) (util/blank? (util/unquoted args)) (not (takes-text? e)))
          (verbs/empty-quotes-text what name)))))

(defn arg-choices
  "The fixed words entry E's :args writes out, as [WORDS MORE HOLE REST] in
  their order: each choice's lowercase words before any placeholder
  (`today', `7 days', `switch' of `switch NAME'), MORE true when a
  placeholder follows them, HOLE that placeholder without its brackets
  (`NAME', `CHANNEL' of `setup [CHANNEL]'), else nil, REST all that follows
  the words, as the usage writes it (`NAME NEW'), a second choice of the same
  words beside it (`NAME|WHAT IT DOES').  A choice that opens
  on a placeholder gives WORDS empty (`THEME' of `[THEME]'), so a
  catalogue of its names can be offered there; each such placeholder is
  kept (`NAME' and `VERB' of `[NAME|VERB]')."
  [e]
  (def out @[])
  (when-let [a (and e (e :args) (string/trim (e :args)))]
    # The one pair of brackets round it all says it may be left out.
    (each choice (string/split "|" (if (and (string/has-prefix? "[" a) (string/has-suffix? "]" a)) (string/slice a 1 -2) a))
      (def words (filter |(not (empty? $)) (string/split " " choice)))
      (def n (or (find-index |(not (peg/match ~(* (some (+ (range "az" "09") "-")) -1) $)) words) (length words)))
      (def said (string/join (array/slice words 0 n) " "))
      (def hole (when-let [w (get words n)] (string/trim w "[]")))
      (def rest (when hole (string/join (array/slice words n) " ")))
      (def same (unless (empty? said) (find-index |(= said ($ 0)) out)))
      (cond
        same (let [[_ more first-hole first-rest] (out same)]
               (when (and rest first-rest) (put out same [said more first-hole (string first-rest "|" rest)])))
        (not (or (and (empty? said) (nil? hole)) (find |(and (= said ($ 0)) (= hole ($ 2))) out)))
        (array/push out [said (truthy? hole) hole rest]))))
  out)

(defn- arg-words
  "The words of ARGS, split at blanks and tabs."
  [args]
  (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (or args "")))))

(defn help-word?
  "Whether ARGS asks for the usage of command E (its catalog entry, when
  known): help or ? alone; a help flag (verbs/help-flag?: --help, -h,
  -help) alone or before words; or, after the words of one choice
  (`setup -h', `high ?', `7 days help'), a help flag, ? or help: an option,
  never a name, a path or a channel.  `help me' stays words, a question or
  a name.  A command whose words are any text (takes-text?) keeps `what ?'
  and `what does ls -h' its words.  One whose choices are known takes a
  flag at the end after any words (`setup telegram -h', `show ID -h'); a
  cell command that names no :args may take text, and keeps them."
  [args &opt e]
  (def words (arg-words (string/ascii-lower (or args ""))))
  (def lead (drop -1 words))
  (def final (last words))
  (def sentence (takes-text? e))
  (defn one-choice? []
    (or (one? (length lead)) (find |(= (string/join lead " ") ($ 0)) (arg-choices e))))
  (truthy? (or (verbs/help-flag? (first words))
               (if (verbs/help-flag? final)
                 (or (one-choice?) (and e (not sentence) (or (e :args) (not= :gateway (e :owner)))))
                 (and (index-of final ["?" "help"])
                      (or (empty? lead) (and (not sentence) (one-choice?))))))))

(defn help-lead
  "The words before the help word of ARGS, which ask for help (help-word?):
  the line a usage answer puts back to type on.  `setup' of `setup -h',
  `7 days' of `7 days -h', empty for `-h', `help' or `-h extra'."
  [args]
  (def words (arg-words args))
  (if (verbs/help-flag? (string/ascii-lower (get words 0 ""))) ""
    (string/join (drop -1 words) " ")))

(defn usage-text
  "The usage line of NAME (as typed, an alias say): /NAME, the words it
  takes, and what it does -- the /help line, so a bare `Usage: /x' never
  stands alone."
  [name]
  (def e (find-command name))
  (string "Usage: /" name
          (if-let [a (and e (e :args))] (string " " a) "")
          (if-let [d (and e (e :description))] (string " · " d) "")))

(defn no-args-guard
  "nil when ARGS is empty; the usage line for a help argument; the
  rejection line otherwise (VERB what NAME alone does, `opens it' unless
  given)."
  [name args &opt verb]
  (when (pos? (length (or args "")))
    (def e (find-command name))
    (if (help-word? args)
      (usage-text name)
      (string "/" name " takes no argument; /" name " alone "
              (or verb (get action-verbs (and e (e :name))) "opens it")))))

(defn begun-entry
  "The one catalog entry NAME begins, by its name or an alias (`stat' ->
  status), as the slash menu offers it; nil when NAME begins none, or
  several (`snap': /snapshot and /snapshots)."
  [name]
  (unless (empty? (or name ""))
    (def begun (distinct (or (suggestions (string "/" name)) [])))
    (when (one? (length begun)) (first begun))))

(defn known-name?
  "Whether NAME is a builtin, a gateway cell command, or one the line
  shell's handlers answer."
  [name]
  (truthy? (or (find-builtin name) (find-gateway-command name)
               (index-of (string/ascii-lower (or name "")) fallback-names))))

(defn unrun-text
  "What the command NAME, which nobody answers to, says when a cell of this
  home, or shipped with this build, declares it (cells/command-cell): whose
  it is, and where to turn that on or read why it does not run; else nil."
  [name]
  (when-let [[cell on] (cells/command-cell name)]
    (string "/" name " belongs to the " cell " cell, which is "
            (if on "not running: /cells says why" "off: turn it on in /cells"))))

(defn unknown-text
  "The words for a command nobody answers to (none named: `/ words'): one
  that a cell which is off declares says so, and where to turn it on; the
  commands it begins, each by the name or alias it begins as the slash
  menu matched it (`/re': /rename, /redo, /resume or /rewind: type more
  of it), or how many when they are too many to name (`/s begins 7
  commands'); else the names closest to it when a slip explains it
  (`/stauts': did you mean /status?).  ESCAPE where the line could go as
  a prompt instead (the composer's): the `//' escape is named."
  [name &named escape]
  # A slip past a slash (`/status/x') is measured by its first word.
  (def n (when (not (empty? (or name ""))) (first (string/split "/" (string/ascii-lower name)))))
  (def begun (if n (begun-names n) []))
  # Letters that begin a command are its start, not a slip of another's.
  (def meant (cond (empty? begun) (when n (near-names n))
                   (<= (length begun) 4) begun))
  # Only the first letters, nothing past them: more of it picks one.
  (def bare (= n (string/ascii-lower (or name ""))))
  (defn listed [names]
    (def l (map |(string "/" $) names))
    (if (one? (length l)) (l 0) (string (string/join (slice l 0 -2) ", ") " or " (last l))))
  (or
    (when bare (unrun-text n))
    (string (cond (empty? (or name ""))
                  "No command after /: /help lists them"
                  (and bare (> (length begun) 4))
                  (string "/" name " begins " (length begun) " commands: type more of it, or /help lists them")
                  (and bare (> (length begun) 1))
                  (string "/" name " could be " (listed begun) ": type more of it")
                  meant (string "Unknown command /" name ": did you mean " (listed meant) "? /help lists them")
                  (string "Unknown command /" name ": /help lists them"))
            (if escape "; start with // to send it as text" ""))))
