# main.janet -- the `nodecode` command line.
#
# SPDX-License-Identifier: MIT
#
# Exit codes: 0 success (and help, --version); 1 an error or a refused
# request; 2 a bad command line, or no terminal for a command that needs
# one; 130 interrupted.  A refusal goes to stderr, an answer to stdout.

(import ./util)
(import ./json)
(import ./paths)
(import ./store)
(import ./config)
(import ./registry)
(import ./evolve)
(import ./exec)
(import ./turn)
(import ./cells)
(import ./generations)
(import ./boot)
(import ./gateway)
(import ./observe)
(import ./profiles)
(import ./crash)
(import ./client)
(import ./organism)
(import ./tasks)
(import ./sandbox)
(import ./secrets)
(import ./home-sandbox)
(import ./rpc)
(import ./mcp)
(import ./slot)
(import ./tui/slash)
# Eager for what a slot's pack and the eager image share: the cells hub
# (cells install reaches it with no gateway asked) and the time formats
# both the TUI's pack and api.janet's read.
(import ./hub)
(import ./tui/format)
# The activity engine (the gateway's reads, the cards and the live bar)
# registers its head table (registry/defl), so it loads before the seal, as
# the slash catalog does; the rest of the TUI is packed.
(import ./activity)
(import ./term/terminal)
(import ./sys)
(import ./term/console-events)
(import ./http)
(import ./import/route :as import-route)
(import ./freeze)
(import ./launch)
(import ./file-lock)
(import ./images)
(import ./account)
(import ./update)
(import ./restart)
(import ./usage)
(import ./import/takeover :as import-takeover)
(import ./lazy)
(import ./background)
(import ./verbs)
(import ./launch-args)

# Seal the shipped organism into the snapshot dictionary now: in the built
# executable this runs at build time, so the dictionary ships in the image.
(freeze/seal-shipped!)

# The modules eager ones reach through a slot (slot.janet) -- the import
# walk, the image codecs, the ACP agent, the gateway's HTTP routes
# (api.janet) -- packed into the image now.
(def- acp (slot/declare "./acp" ['main]))
(def- jail (slot/declare "./jail" ['preflight 'run-main]))
(lazy/pack-slots!)

# The full-screen TUI is a client's alone: the built image carries it packed
# (lazy.janet), unpacked when a shell opens, so no other command -- and no
# organism -- loads it.  Its slash catalog is an evolvable definition, so it
# loads eagerly above.
(def- tui (lazy/pack "./tui/app" ['run 'line-shell]))
(defn- tui-run [& args] ((lazy/resolve tui 'run) ;args))
# The line shell is a client's alone too, and the TUI's own modules hold
# it: it rides the TUI's pack.
(defn- shell/main [& args] ((lazy/resolve tui 'line-shell) ;args))

(defn- http-probe []
  (def r (http/request {:url (or (os/getenv "NODECODE_PROBE_URL") "https://example.com/") :timeout 15}))
  (string "HTTP " (r :status)))

(var offer-sandbox
  "Whether the launch offers `--sandbox` and the two commands that serve
  it, `sandbox` and `secrets` (upstream's *OFFER-SANDBOX*, a build-time
  switch). Off until the jail ships: help names none of the three, and the
  parser refuses `--sandbox` and `secrets` as it does any word it does not
  hold. `sandbox` is still taken, so a home a jailed run marked on an
  earlier build can be reviewed and released. The code behind the three
  stays (jail.janet, secrets.janet, home-sandbox.janet), run by its tests."
  false)


(defn line-shell-asked?
  "Whether NODECODE_LINE_SHELL=1 asks for the line-mode shell."
  []
  (= "1" (os/getenv "NODECODE_LINE_SHELL")))

(defn full-screen?
  "Whether the shell is the full-screen TUI: the process has a terminal
  (/dev/tty opens) and NODECODE_LINE_SHELL is not set to 1.  The TUI draws on
  and reads /dev/tty, as upstream's does, so stdin and stdout are free: text
  piped into stdin leads the first prompt."
  []
  (and (not (line-shell-asked?)) (terminal/terminal-present?)))

(defn- verb [& args] (verbs/make-verb ;args))

(def launch-verbs
  "The executable's commands, in help's order: what parse-args resolves,
  what `nodecode --help' prints, what a mistyped command is matched against
  (upstream's *launch-verbs*, with this port's own commands beside them)."
  [(verb "serve" "run this home's organism headless: a gateway and no shell"
         :arguments "[--store PATH]"
         :detail "It owns the store and serves its gateway until stopped, or exits at once when another process already owns it. A reconnecting shell spawns one; it is also the way to run an organism with no terminal.")
   (verb "login" "sign in to your nodecode.ai account, to run on its API credit"
         :detail "Opens nodecode.ai in your browser with this machine's code in the page, and waits there for you to sign in with your nodecode.ai account and allow the machine; over ssh, open the printed page on any device. The key is saved locally and the account's meter printed. No terminal UI or session is opened. /login does the same from inside the shell; /models is for other providers.")
   (verb "logout" "sign this machine out of your nodecode.ai account"
         :detail "Takes the account's key out of this home's auth.json and forgets the machine link; the key stays on the account until you remove the machine at https://nodecode.ai/account/machines. No terminal UI or session is opened. /logout does the same from inside the shell; nodecode login signs in again.")
   (verb "machine" "link this machine to your nodecode.ai account with a code from its Machines page"
         :label "machine link [CODE]" :arguments "link [CODE]"
         :detail "Bring the code from https://nodecode.ai/account/machines, or omit CODE to get one to type there. Approve the machine on the account page; its key is saved locally. No terminal UI or session is opened. nodecode login signs in with a browser instead.")
   (verb "setup" "open the setup walk on the first frame" :terminal true
         :detail "Connect a provider, pick a model and its reasoning effort. /setup does the same from inside the shell.")
   (verb "import" "read another coding agent's home into this one; a preview until --yes"
         :label "import [WORLD]"
         :arguments "[WORLD] [--source PATH] [--only KINDS] [--dry-run] [--overwrite] [--keep-running] [--yes]")
   (verb "add" "install a cell from the hub, or one this release ships, and turn it on"
         :label "add nc://NAME" :arguments "nc://NAME [--yes] [--wait SECONDS]"
         :detail "NAME is the cell's name, its nodecode- prefix optional: nc://channel-slack; a cell's folder or a git URL (#REF pinning a commit) installs too. Code from outside this release is asked about first and installed on a yes; --yes says it on the line, and with no terminal to ask nothing is installed without it. With the organism running it is turned on there, live in every attached shell; with none running it loads at the next launch. --wait is how long add waits, 600 s unless it says: the organism fits the turn-on into it, keeping up to 30 s for loading and answering, and when the rest runs out it stops and says so rather than go on after add has stopped waiting.")
   (verb "profile" "list, create, use, delete, export, import and install profiles"
         :aliases ["profiles"] :label "profile [VERB]" :arguments "[VERB] [ARGUMENTS]")
   (verb "secrets" "keep each API key in a file of its own, out of auth.json"
         :label "secrets [split | list]" :arguments "split [--dry-run] | list"
         :detail "split moves every api_keys entry of auth.json into secrets/providers.<id>.api_key, one 0600 file per key, and leaves the rest of auth.json (sign-in tokens) where it is; --dry-run says what would move. list names the files, never a value. --sandbox needs it: a key in a file of its own is a stand-in inside the jail, and the real one is put back only on its way to that provider.")
   (verb "sandbox" "review what a sandboxed organism wrote, or release the home"
         :label "sandbox [review | release]" :arguments "review | release [--yes]"
         :detail "A home that has run under --sandbox is marked: a launch that would load its folder outside the jail refuses, since the jail could have written code into the layer or cells. review lists what cells/ gained since the mark -- new folders, new commits and the files they touch; release --yes lifts the mark after you have read it.")
   (verb "gateway" "keep this home's organism running in the background, and at login"
         :label "gateway [VERB]" :arguments "[VERB]")
   (verb "update" "move this home's organism to the latest release, or to VERSION"
         :label "update [VERSION]" :arguments "[VERSION] [--check]"
         :detail "The release is fetched beside the running build, checked against the sha256 its release publishes, unpacked and probed where it lies; then `current' moves to it and the next launch runs it. A Janet release is one executable, so nothing goes live in a running organism: one serving headless (nodecode serve) hands this home to it once no turn is in flight, and a shell's organism keeps its build until the shell's next launch. --check stages without linking. Naming a VERSION holds this home there -- the way back after an update -- until a bare `update' lifts it. The organism also looks at the release channel by itself: `update.mode' in the config sets auto (the default for an installed build), ask, or off.")
   (verb "generations" "list the sealed generations of this home's organism"
         :detail "A generation is the organism as it stood once its folder was proven: the binary's version and the layer at its revision, numbered from 1 and never pruned (~/.nodecode/generations/). (generations) inside the shell answers the same.")
   (verb "rollback" "restore this home's organism to generation N"
         :label "rollback N" :arguments "N"
         :detail "The layer goes back to what generation N recorded, in one commit whose tree is N's (its history kept, so forward is the same verb). With the organism running it rolls back there once no turn is in flight; with none running, the next launch runs N. (rollback N) inside the shell does the same.")
   (verb "snapshot" "take a snapshot: this home's running organism frozen whole, values and all"
         :label "snapshot [NAME]" :arguments "[NAME]"
         :detail "A snapshot is the running organism's state frozen as it stands -- its values, closures and definitions no file holds -- kept under ~/.nodecode/snapshots/NAME/ beside the folder, which loads, keeps and shares as before. It stops the organism's cells for a moment, keeps its state under NAME or a dated name, and runs straight on from that snapshot in place: the same process, the shells attached staying attached. A value that cannot be frozen (a socket, a running fiber, an OS handle) is named in the answer and left out. A snapshot holds whatever the organism held, its secrets among them, so it never leaves this machine: no profile export, clone or backup carries it.")
   (verb "snapshots" "list this home's snapshots, and switch between them"
         :label "snapshots [VERB]" :arguments "[switch NAME|fresh | restore NAME | delete NAME | rename NAME NEW]"
         :detail "Bare, it prints the list. switch NAME has the running organism become that snapshot in place, and switch fresh takes it back to fresh from files. restore NAME has the next launch that owns the organism boot that snapshot in place of the folder, once (with one running, it exits once no turn is in flight for it); delete removes one; rename gives one a new name. A snapshot boots only on the build that took it: one from another build is refused, naming it.")
   (verb "web" "open this home's organism in a browser tab"
         :arguments "[--print]"
         :detail "Prints the page's link and opens it where there is a display. The operator token rides after the link's #, which a browser never sends to a server: keep the link to yourself. Needs the organism running (nodecode, or nodecode serve) and the web cell: nodecode add web. --print prints the link alone and opens nothing: the line a program reads.")
   (verb "resume" "open the shell on that session, or pick one"
         :label "resume [SESSION-ID]" :arguments "[SESSION-ID]" :terminal true
         :detail "With no SESSION-ID the shell opens on the session picker (/sessions): its This folder tab lists the sessions begun in this folder, All every one, and Enter opens the highlighted one. A SESSION-ID this home holds no session under opens the picker too, and says so. -c (--continue) opens the session the shell was last left on in this folder (else the newest begun here) without asking. The shell prints the resume line when it exits.")
   (verb "rpc" "drive this home's organism from a program: JSON lines in and out"
         :label "rpc [SESSION-ID]" :arguments "[SESSION-ID [--cursor N]] [--store PATH | --ephemeral]"
         :detail "Each line on stdin is one gateway command, the object a client_command frame carries: {\"type\":\"start_turn\",\"request\":{\"prompt\":\"...\"}}, which may also name the provider, model and effort a session not yet begun runs on (the default stays where it is), or steer_turn, cancel_turn, withdraw_prompt, interrupt_exec, navigate_checkpoint, get_state (the session as it stands, in its result), set_session_subscriptions. A command_id is minted when a line names none, and a command naming no session_id goes to SESSION-ID, or to a fresh session. Each line on stdout is one gateway frame as the gateway sent it: the session's replay first, then its facts as they land (session_stream_event; turn.completed, turn.failed or turn.cancelled ends a turn), each command's gateway_turn_command_result, and a sync_protocol_error for a line that is not a command. --cursor N, the newest cursor a program read, resumes: the replay carries only what landed past it. With no organism running it starts one, which stops when stdin closes; one already running keeps running.")
   (verb "acp" "run this home's organism as an agent in Zed, JetBrains or any ACP client"
         :label "acp" :arguments "[--store PATH | --ephemeral]"
         :detail "Speaks the Agent Client Protocol (agentclientprotocol.com, version 1) on stdin and stdout, one JSON-RPC message a line: the editor starts it and talks to it, and nothing else should write to it. Each session the editor opens is one of this home's sessions, which the shell and the web page show too: session/new opens one in the editor's folder, session/load sends one's conversation again, session/list lists them, and a session's model and reasoning effort are its config options. A question the organism puts to whoever watches -- the guard's ask -- is the editor's permission prompt. With no organism running it starts one, which stops when stdin closes; one already running keeps running.")
   (verb "mcp" "serve this home's organism as a Model Context Protocol server on stdio"
         :label "mcp" :arguments "[--store PATH | --ephemeral]"
         :detail "Speaks the Model Context Protocol (modelcontextprotocol.io, version 2024-11-05) on stdin and stdout, one JSON-RPC message a line: another agent (Claude Code, Codex, Cline, any MCP host) starts it and talks to it, and nothing else should write to it. One tool is advertised, `evaluate-in-nodecode', whose argument is a prompt: the call becomes a start_turn on a fresh session this shell mints, and the session's final assistant message answers the call, so the caller's own model delegates to this organism's model, cells and kept definitions. With no organism running it starts one, which stops when stdin closes; one already running keeps running. Register in the MCP host as: command=nodecode args=[\"mcp\"].")
   # This port's own commands.
   (verb "remove" "take a cell out of this home" :arguments "NAME"
         :detail "Moves the cell's folder aside (the answer names where) and unloads it from the organism when one runs.")
   (verb "cells" "list this home's cells"
         :detail "Each cell's name and version, or why it is broken; with the organism running, its report of what loaded.")
   (verb "sessions" "list this home's sessions"
         :detail "The newest 50: each session's id, when it began, its folder and its title.")
   (verb "doctor" "check the build: TLS, git, the home"
         :detail "Prints the version, the OpenSSL it links, the home, git, and one HTTPS request's answer.")
   (verb "help" "this text, or one command's" :arguments "[COMMAND]")
   (verb "version" "the version" :internal true)
   (verb "worker" "an isolated evaluator (sandbox.janet)" :internal true)
   (verb "jail-run" "Windows: run a serve in --sandbox's jail (jail.janet)" :arguments "SETTINGS -- ARGV" :internal true)
   (verb "trial" "a fresh process of the folder that answers one form (launch.janet)" :internal true)
   (verb "warm" "the warm-image supervisor (launch.janet)" :internal true)
   (verb "warm-dump" "build a warm image at PATH (launch.janet)" :arguments "PATH" :internal true)
   (verb "lock" "run COMMAND through the shell holding FILE's lock: flock(1) for scripts (file-lock.janet)"
         :arguments "FILE COMMAND" :internal true)
   (verb "append" "append LINE to FILE in one write under FILE.lock (file-lock.janet)"
         :arguments "FILE LINE" :internal true)])

(def launch-options
  "The executable's options, in help's order (upstream's *launch-options*)."
  [(verb "--profile" "run profile NAME: its own home and its own organism"
         :aliases ["-p"] :arguments "NAME" :label "-p, --profile NAME"
         :detail "Read anywhere on the line. $NODECODE_HOME names a home the same way; with neither, the profile `nodecode profile use' chose boots, else ~/.nodecode/.")
   (verb "--continue" "open the shell on the session last left in this folder"
         :aliases ["-c"] :label "-c, --continue"
         :detail "The newest session a shell, the web page or a program began in this folder. With none yet, the shell opens on a fresh session and says so. `nodecode resume' picks among them instead; -- PROMPT sends a prompt in the session it opens.")
   (verb "--store" "run on the store at PATH" :arguments "PATH")
   (verb "--ephemeral" "run on a throwaway store of this process's own"
         :detail "The store only: config, the layer and the knowledge cells are still this profile's. HOME=$(mktemp -d) nodecode is a throwaway organism.")
   (verb "--pristine" "run generation 0: the binary alone, no folder loaded"
         :detail "Nothing of the cell folder loads, and keeps are refused while it runs: the floor to stand on when the folder itself is the problem. (generations) lists what was sealed and (rollback N) restores one, the next launch running it.")
   (verb "--sandbox" "run the organism in an OS jail; the shell stays outside"
         :detail "Linux, with srt (npm install -g @anthropic-ai/sandbox-runtime), bubblewrap and socat; on Windows, a restricted token and file ACLs (no network allowlist there, and the keys in secrets/ read as themselves). The organism's eval, sh and file verbs can write only this folder, the home and the caches, read nothing of ~/.ssh, cloud credentials or other agents' homes, and reach only the providers configured, nodecode.ai and GitHub; a key kept in secrets/ is a stand-in inside and the real one is put back only on its way to that provider. <home>/sandbox.jsonc adds allowed_domains, deny_read, allow_read and allow_write. The shell runs the binary alone, outside, and loads nothing the organism writes; it refuses a home an unsandboxed organism or the background gateway already runs.")
   (verb "--provider" "open the shell's fresh session on provider P"
         :arguments "P" :label "--provider P"
         :detail "--model PROVIDER/MODEL says the same; this says it outright, for a model id whose own prefix names a provider. Alone it runs the default model only when that is P's own; another provider's default is refused, naming P's models, so name one with --model.")
   (verb "--model" "open the shell's fresh session on model M: [PROVIDER/]MODEL[:EFFORT]"
         :arguments "M" :label "--model M"
         :detail "This session alone runs on it: the default and every other session stay where they are. M is a model id as /models lists it, behind PROVIDER/ for another provider and before :EFFORT for a reasoning effort: --model openai-codex/gpt-6.1-sol:high. A prefix is the provider only when it names one, and a suffix the effort only when it names a rung and the id without it is no listed model, so ids like openrouter's deepseek/deepseek-r1:free stay whole; --provider and --effort say either part outright. The organism checks the target before the session opens; one it refuses is said in the shell, and nothing runs on the default instead.")
   (verb "--effort" "open the shell's fresh session at reasoning effort E"
         :arguments "E" :label "--effort E"
         :detail "--model MODEL:E says the same; this says it outright.")
   (verb "@FILE" "add FILE to the shell's first prompt: its text, or an image"
         :label "@FILE..."
         :detail "Each @FILE ahead of `--' joins the first prompt in its order, after any text piped in and before the prompt itself: a text file as a <file name=\"PATH\"> block holding its text, an image (png, jpeg, gif or webp, 5 MB at most) attached to the message, its block naming it [Image #N]. PATH is the file's absolute path; a relative FILE is the caller's folder's, ~/ the home's, and @<(command) a command's output. Read before anything starts: a FILE that is missing, a folder, no plain file, neither UTF-8 text nor an image, or a first prompt past the 100,000 characters a turn takes refuses the launch; an empty one adds nothing. After `--' an @ is the prompt's own word.")
   (verb "--prompt-file" "send FILE's text as the shell's first prompt"
         :arguments "FILE" :label "--prompt-file FILE"
         :detail "Read before anything starts; one that cannot be read, or holds no text, refuses the launch. Its trailing newlines go, as $(cat FILE) drops them. Keeps a long prompt off the command line.")
   (verb "--" "send every word after it as the shell's first prompt"
         :arguments "PROMPT..." :label "-- PROMPT..."
         :detail "The words join with one space; quote the prompt to keep it exactly. Nothing after it is read as a command or an option, -p and --help included. The prompt sends once the session stands, as if typed; edited in the composer before then, it waits there instead. nodecode resume SESSION-ID -- PROMPT sends it in that session. Text piped in -- git diff | nodecode -- review this, nodecode < notes.md -- leads the first prompt, ahead of any @FILE, and the full-screen shell still runs on the terminal.")
   (verb "--help" "this text" :aliases ["-h"] :label "-h, --help")
   (verb "--version" "the version")])

(defn withheld?
  "Whether NAME, a launch command or option, is held back from help and its
  suggestions: `--sandbox', `sandbox' or `secrets' while offer-sandbox is
  off (upstream's withheld-launch-verb-p)."
  [name]
  (and (not offer-sandbox) (truthy? (index-of name ["--sandbox" "sandbox" "secrets"]))))

(defn offered
  "TABLE, a launch table, without the verbs held back (withheld?): what help
  lists and a refusal suggests from."
  [table]
  (filter |(not (withheld? ($ :name))) table))

(defn launch-name
  "The name of the launch command or option WORD spells in TABLES, its
  aliases resolved, or nil -- nil too for a verb held back that the parser
  refuses (offer-sandbox): every one but `sandbox', which a marked home
  needs to lift its mark."
  [word & tables]
  (when-let [v (some |(verbs/find-verb word $) tables)]
    (unless (and (withheld? (v :name)) (not= "sandbox" (v :name)))
      (v :name))))

(defn usage
  "`nodecode --help': the commands and options offered."
  []
  (string "usage: nodecode [-p NAME] [COMMAND] [OPTIONS] [@FILE...] [-- PROMPT]\n\n"
          "With no command, nodecode opens the shell on this home's organism, and starts the organism first when none is running. --model M -- PROMPT opens it on a fresh session running on M, its first prompt sent; @FILE adds a file to that prompt, and text piped in leads it. The shell is full-screen on the terminal; NODECODE_LINE_SHELL=1 gives the line-mode shell."
          "\n\ncommands\n" (verbs/verbs-text (offered launch-verbs))
          "\noptions\n" (verbs/verbs-text (offered launch-options))
          "\nRun \"nodecode help COMMAND\" to read one command.\n"))

(defn launch-help-text
  "`nodecode --help': the commands and the options, from the tables; or
  TOPIC's own help, a command's or an option's.  MORE is the words after a
  `profile' or `gateway' topic, theirs to read."
  [&opt topic more]
  (cond
    (nil? topic) (usage)
    (= topic "profile") (try (profiles/profile-command ["help" ;(or more [])] :command "nodecode profile")
                          ([e] (error (or (profiles/usage-refusal e) e))))
    (= topic "gateway") (background/gateway-help ["help" ;(or more [])] :command "nodecode gateway")
    (= topic "import") (import-route/entry 'help)
    (verbs/verb-help-text (or (verbs/find-verb topic launch-verbs) (verbs/find-verb topic launch-options))
                          :command "nodecode")))

(defn verb-help
  "help VERB's text, or nil for no such verb."
  [verb]
  (when (launch-name verb launch-verbs launch-options) (launch-help-text (launch-name verb launch-verbs launch-options))))

(defn- answer-and-quit
  "Print TEXT -- on stdout for an :output answer, as a refusal on stderr
  otherwise -- then exit with CODE."
  [[text code stream]]
  (if (= stream :output)
    (do (prin text) (unless (string/has-suffix? "\n" text) (print)))
    (eprint "nodecode: " text))
  (flush) (eflush)
  (os/exit code true))

(defn- refuse [code & msg]
  (eprint "nodecode: " ;msg)
  (when (= code 2) (eprint "Run \"nodecode --help\" to see every command."))
  (os/exit code))

(def- own-words
  "The commands the rest of the line belongs to: their flags are their own
  and the launch parser has no business reading them."
  ["secrets" "sandbox" "web" "login" "logout" "machine" "update" "profile" "add" "generations"
   "rollback" "snapshot" "snapshots"])

(def- shell-commands
  "The commands that open a shell, which a launch's target and first prompt are for."
  [nil "resume" "setup"])

(defn parse-args
  "The command line as a table, or a refusal (upstream's
  parse-launch-arguments): :command and :rest, the options read, :prompt
  the first prompt and :images its @FILE images, :target the session's
  --provider, --model and --effort, :help [TOPIC MORE] for a help request."
  [args]
  (def o @{:positional @[] :prompt nil})
  (var args (array ;args))
  # Every word after the first `--' is the prompt's, cut off before any pass
  # reads the line: no word of a prompt is ever a profile, a help request or
  # a command.
  (when-let [cut (index-of "--" args)]
    (put o :prompt (string/join (slice args (inc cut)) " "))
    (set args (array/slice args 0 cut))
    (when (util/blank? (o :prompt))
      (refuse 2 "-- needs the PROMPT after it: nodecode -- \"what the session should do\"")))
  # -p NAME comes out wherever it sits.
  (def kept @[])
  (var i 0)
  (while (< i (length args))
    (def a (args i))
    (cond
      # --home HOME: NODECODE_HOME for this process, as a Windows task's
      # command line carries it (a task has no environment of its own).
      (= a "--home")
      (let [v (or (get args (inc i)) (refuse 2 "--home needs a HOME"))]
        (os/setenv "NODECODE_HOME" v)
        (+= i 2))
      (index-of a ["-p" "--profile"])
      (let [v (or (get args (inc i)) (refuse 2 a " needs a NAME"))]
        (when (o :profile) (refuse 2 a " names a second profile, " v "; a launch runs one"))
        (unless (paths/profile-name? v)
          (refuse 2 "\"" v "\" is not a profile name: names take a-z, 0-9, _ and -, 64 at most, starting with a letter or digit"))
        (put o :profile v)
        (+= i 2))
      (do (array/push kept a) (++ i))))
  (set args kept)
  # --help or -h anywhere ahead of a `profile', a `gateway' or a `help'
  # (each reads its own) is help for the first command on the line;
  # --version is the version.  Both outrank the rest of the line.
  (def head (take-while |(not (index-of (launch-name $ launch-verbs) ["profile" "gateway" "help"])) args))
  (cond
    (some verbs/help-flag? head)
    (do (put o :help [(some |(launch-name $ launch-verbs) args)]) (break o))
    (index-of "--version" head) (do (put o :version true) (break o)))
  (def target @{})
  (def files @[])
  (var prompt-file nil)
  (set i 0)
  (def n (length args))
  (defn value-for [refusal] (or (get args (++ i)) (refuse 2 refusal)))
  (while (< i n)
    (def a (args i))
    (def name (launch-name a launch-verbs launch-options))
    (cond
      # @FILE, a file the first prompt carries.
      (string/has-prefix? "@" a) (array/push files (string/slice a 1))
      (index-of a ["-c" "--continue"])
      (do (when (or (o :continue) (and (= "resume" (first (o :positional)))))
            (refuse 2 "a launch opens one session: nodecode resume [SESSION-ID], or nodecode -c"))
        (put o :continue true))
      (= a "--store") (put o :store (value-for "--store needs a PATH"))
      (= a "--cursor")
      (let [v (value-for "--cursor needs N, the newest cursor read")]
        (put o :cursor (or (scan-number v) (refuse 2 "--cursor takes a log position, not \"" v "\""))))
      (= a "--policy") (put o :policy (value-for "--policy needs a policy"))
      (= a "--ephemeral") (put o :ephemeral true)
      (= a "--pristine") (put o :pristine true)
      (= name "--sandbox") (put o :sandbox true)
      (= a "--yes") (put o :yes true)
      (= a "--source") (put o :source (value-for "--source needs a PATH"))
      (= a "--only") (put o :only (value-for "--only needs KINDS, comma-separated"))
      (= a "--overwrite") (put o :overwrite true)
      (= a "--keep-running") (put o :keep-running true)
      (= a "--dry-run") (put o :dry-run true)
      (= a "--sources") (put o :sources true)
      (= a "--remove") (put o :remove (value-for "--remove needs a source's label"))
      (index-of name ["--provider" "--model" "--effort"])
      (let [noun (string/ascii-upper (string/slice name 2))
            key (string/slice name 2)
            v (value-for (string name " needs a " noun))]
        (when (target key) (refuse 2 name " names a second " key ", " v "; a session runs on one"))
        (when (or (util/blank? v) (string/has-prefix? "-" v))
          (refuse 2 name " needs a " noun ", not \"" v "\""))
        (put target key v))
      (= name "--prompt-file")
      (do (when prompt-file (refuse 2 "--prompt-file names a second FILE; a launch sends one first prompt"))
        (set prompt-file (value-for "--prompt-file needs a FILE")))
      (string/has-prefix? "-" a)
      (refuse 2 (verbs/unknown-word-text "option" a (offered launch-options)))
      (empty? (o :positional))
      (let [verb (or name (refuse 2 (verbs/unknown-word-text "command" a (offered launch-verbs))))]
        (when (and (= verb "resume") (o :continue))
          (refuse 2 "a launch opens one session: nodecode resume [SESSION-ID], or nodecode -c"))
        (array/push (o :positional) verb)
        # `help WORD': WORD's own help, a command's or an option's, or a refusal.
        (when (= verb "help")
          (def word (get args (inc i)))
          (put o :help [(when word (or (launch-name word launch-verbs launch-options)
                                       (refuse 2 (verbs/unknown-word-text
                                                   (if (string/has-prefix? "-" word) "option" "command")
                                                   word (offered (if (string/has-prefix? "-" word) launch-options launch-verbs))))))
                        (slice args (min n (+ i 2)))])
          (break))
        # The rest of the line is the verb's own: its flags are its to read.
        # `gateway run' and `gateway setup' are the launch's to read on.
        (when (or (index-of verb own-words)
                  (and (= verb "gateway") (or (not (index-of (get args (inc i)) ["run" "setup"]))
                                              (some verbs/help-flag? (slice args (inc i))))))
          (def words (slice args (inc i)))
          (put o :words words)
          (array/concat (o :positional) words)
          (set i n)))
      (array/push (o :positional) a))
    (++ i))
  (def pos (o :positional))
  (put o :command (first pos))
  (put o :rest (if (empty? pos) @[] (slice pos 1)))
  (when (o :help) (break o))
  (def words-prompt (o :prompt))
  (when (and words-prompt prompt-file)
    (refuse 2 "a launch sends one first prompt: -- PROMPT or --prompt-file FILE"))
  (def cmd (o :command))
  (when (or (not (empty? target)) words-prompt prompt-file (not (empty? files)))
    (unless (index-of cmd shell-commands)
      (refuse 2 (cond (not (empty? target)) (string "--" (first (filter target ["provider" "model" "effort"])))
                      prompt-file "--prompt-file"
                      (not (empty? files)) (string "@" (first files))
                      "a first prompt")
              " is the shell's: nodecode [-p NAME] [--provider P] [--model M] [--effort E] [@FILE...] -- PROMPT"))
    (when (and (not (empty? target)) (or (= cmd "resume") (o :continue)))
      (refuse 2 "resume keeps the model " (or (get (o :rest) 0) "the session")
              " began on: /models in the shell picks another"))
    (when (and (= cmd "resume") (empty? (o :rest)) (not (o :continue)) (or words-prompt prompt-file (not (empty? files))))
      (refuse 2 "a bare resume opens the picker, and a first prompt needs its session: nodecode resume SESSION-ID -- PROMPT, or nodecode -c -- PROMPT")))
  # Read now, before anything boots: a prompt that cannot be had stops the
  # launch here, with nothing started.
  (try
    (do
      (def said (if prompt-file (launch-args/prompt-file prompt-file) words-prompt))
      (if (or said (not (empty? files)))
        (let [[text images] (launch-args/launch-files files said)]
          (put o :prompt (launch-args/prompt-text text said))
          (unless (empty? images) (put o :images images)))
        (put o :prompt said)))
    ([e] (refuse 2 (or (launch-args/usage-refusal e) e))))
  (unless (empty? target) (put o :target target))
  o)

(defn- store-of [o]
  (cond
    (and (o :ephemeral) (o :store)) (refuse 2 "--ephemeral chooses the store; --store PATH names one yourself")
    (o :ephemeral) (util/path-join (util/temp-dir) (string "nodecode-ephemeral-" (os/getpid) ".jsonl"))
    (o :store) (util/resolve-path (o :store))
    (paths/store-path)))

# ------------------------------------------------------------------ serve

(def cell-switch-seconds
  "The seconds `nodecode add' waits for a cell's turn-on unless --wait says
  otherwise (upstream's *cell-switch-seconds*)."
  600)

(defn cell-switch-deadline
  "The seconds the organism gives a turn-on whose waiter waits SECONDS: all
  but a margin of 30 s, or half of SECONDS when that is less, kept for the
  load and the answer."
  [seconds]
  (- seconds (min 30 (math/floor (/ seconds 2)))))

(defn- install-within
  "Install SRC (cells/install) within SECONDS, the deadline a waiter of
  WAIT seconds leaves it; past it, the install stops and says so."
  [src wait]
  (def given (cell-switch-deadline wait))
  (def cell (string/replace "nodecode-" "" (string/replace "nc://" "" src)))
  (try (ev/with-deadline given (cells/install src))
    ([e] (error (if (= e "deadline expired") (string cell " was not installed within " given " s") e)))))

(defn admin [op args]
  (case op
    "install" (let [r (install-within (get args 0) (let [w (get args 1)] (if (and (number? w) (pos? w)) w cell-switch-seconds)))] (string (r :name) " " (r :status) (if (r :error) (string ": " (r :error)) "")))
    "remove" (string "moved to " (cells/remove-cell (get args 0)))
    "cells" (cells/report)
    "restart-cells" (cells/restart-cells (get args 0))
    "reload-cell" (let [r (cells/reload-cell (get args 0))] (string (r :name) " " (r :status)))
    "generations" (string/join (map |(string ($ "n") "  " ($ "at") "  " ($ "version") "  " ($ "reason")) (generations/all)) "\n")
    "rollback" (let [n (scan-number (string (get args 0)))]
                 (when (some |(turn/running-turn $) (keys turn/runtime))
                   (error "a turn is running; roll back when it ends"))
                 (string/format "%m" (boot/rollback! n)))
    "import" ((import-route/entry 'admin-op) args (organism/store))
    "account" (account/account-text (account/account-json :fresh true))
    "account-login" (account/login-text (account/login-start (let [m (get args 0)] (if (string? m) m "api"))))
    "account-logout" ((account/organism-logout) "logout")
    "update" (update/organism-update (let [v (get args 0)] (when (string? v) v)) (truthy? (get args 1)))
    "usage" (usage/headless-usage (string/join (filter string? args) " "))
    # The control surface (the channel kit's routes among it), as
    # /gateway setup calls it: [METHOD PATH BODY] -> the answer as JSON.
    # A fourth argument, BODY as JSON text, keeps its null members (a lane
    # frame's decoding drops them): {"model": null} clears, {} does not.
    "api" (json/encode (cells/api (get args 0) (get args 1)
                                  (let [raw (get args 3)] (if (string? raw) (json/decode raw true) (get args 2)))))
    (if (index-of op images/admin-ops)
      (images/admin-op op args)
      (error (string "no admin op " op)))))

(defn serve [store-path]
  (def lock (store/try-own store-path))
  (unless lock
    (print "ready: an organism already serves " store-path)
    (os/exit 0))
  (def auto-exit (= "1" (os/getenv "NODECODE_AUTO_EXIT")))
  (os/setenv "NODECODE_AUTO_EXIT" nil)
  (def done (ev/chan 1))
  (def stop (fn [] (ev/give done :stop)))
  # Known before the cells start: one may ask to keep running (organism/keep-running).
  (put organism/state :fronted auto-exit)
  (def report (boot/start store-path))
  (usage/attach store-path (organism/store))
  (observe/attach store-path (organism/store))
  (put gateway/get-routes "/api/gateway/account" (fn [q] [200 (account/account-json :fresh (= "1" (q "fresh")))]))
  (put gateway/get-routes "/api/gateway/usage" (fn [q] [200 (usage/usage-json (or (q "range") "7d"))]))
  (put gateway/get-routes "/api/gateway/models/frequent" (fn [_] [200 (usage/frequent-models-json)]))
  (put gateway/get-routes "/api/gateway/release" (fn [_] [200 (update/release-json)]))
  # The note on a release this home runs for the first time, said with the boot's.
  (def release (try (update/take-release) ([e] (tasks/log "release note: " e) nil)))
  (update/start-update-poller)
  # The port this store's gateway had last, when it is free: a client of
  # the organism before (an update's restart, a crash) finds this one there.
  (def port (gateway/start :on-stop stop :port (store/state-get (organism/store) "gateway" "port")))
  (unless (= port (store/state-get (organism/store) "gateway" "port"))
    (store/state-put (organism/store) "gateway" "port" port))
  (put gateway/state :admin admin)
  # A call that never yields holds the event loop, the stop asked for it
  # unread: a client left unanswered sends this signal (client/free-loop),
  # which Janet takes between two instructions of whatever runs.
  (unless util/windows? (os/sigaction :usr1 (fn [&] (exec/free-loop)) true))
  (store/publish-endpoint store-path port :frees (not util/windows?))
  # Under its systemd unit: ready, and the watchdog fed while the loop runs.
  (background/serving-heartbeat)
  # The background gateway is on by default: a home nodecode names comes up
  # at every login from its first boot, until the operator turns it off.
  (when (and (background/gateway-unit-path) (background/gateway-by-default?))
    (organism/keep-running "your sessions" :alone true))
  (restart/serving! store-path :auto-exit auto-exit)
  (restart/after-boot)
  # The turns the process before left running run on, now that the cells
  # are up and the gateway listens (restart.janet, turn.janet's recovery).
  (restart/pick-up release)
  # The watch over any bot an earlier import held for a foreign gateway
  # still running: it hands the bots over once that gateway stops.
  (import-takeover/start-watch :serving true)
  (tasks/log "organism " (os/getpid) " serves " store-path " on 127.0.0.1:" port
             " · cells: " (string/join (util/lines (report :cells)) "; ")
             " · layer: " (length (get-in report [:layer :loaded])) " loaded, "
             (length (get-in report [:layer :skipped])) " skipped"
             (if (report :snapshot) (string " · snapshot: " (report :snapshot)) "")
             (if (report :warm) " · warm image" ""))
  (each s (get-in report [:layer :skipped]) (tasks/log "layer skipped " (s :file) ": " (s :reason)))
  # Up: one collection now frees what the boot left behind and the TUI's
  # pack `main` released, rather than carrying both until the first turns
  # have allocated enough to start one.
  (gccollect)
  (launch/start-launch-image-keeper)
  # Windows has no signals to catch (Janet's os/sigaction refuses there):
  # a stop comes as the named event `gateway stop' sets (SIGTERM's part),
  # or as the console's Ctrl-C, Ctrl-Break or its closing (SIGINT's and
  # SIGHUP's), taken through term/console-events; else the shutdown
  # command, or the process is ended whole.
  (var stop-console-events nil)
  (if util/windows?
    (do
      (def event (try (sys/stop-event-open (background/stop-event-name (util/dirname store-path))) ([_] nil)))
      (when event
        (tasks/spawn "stop-event"
                     (fn []
                       (while (not (sys/stop-event-wait event 0)) (ev/sleep 0.25))
                       (put restart/state :stop-reason "a gateway stop")
                       (stop))))
      (set stop-console-events (console-events/watch (fn [_] (stop)))))
    (do
      (os/sigaction :term stop true)
      (os/sigaction :int stop true)))
  (when auto-exit
    # Started by a client: live while one is attached, or a turn, a backup or a
    # restore runs.
    (tasks/spawn "auto-exit"
                 (fn []
                   (var idle 0)
                   (ev/sleep 3)
                   (forever
                     (ev/sleep 0.5)
                     # A cell asked for the work it runs to go on
                     # (organism/keep-running): no longer the shells' alone.
                     (when (organism/state :keep-running) (break))
                     (if (and (zero? (gateway/attached-count)) (not (organism/state :job-running))
                              (not (some |(turn/running-turn $) (keys turn/runtime))))
                       (+= idle 0.5) (set idle 0))
                     (when (>= idle 2) (put restart/state :stop-reason "quit") (stop) (break))))))
  (ev/take done)
  (tasks/log "organism " (os/getpid) " stopping")
  (try (restart/note-stopped (restart/state :stop-reason)) ([e] (tasks/log "run stamp: " e)))
  (update/stop-update-poller)
  (usage/detach)
  (gateway/stop)
  (store/close (organism/store))
  (sys/unlock lock)
  (when stop-console-events (stop-console-events) (console-events/done))
  (os/exit 0))

# ------------------------------------------------------------- commands

(defn- with-organism
  "Call F with a connection to the running organism, or nil when none runs."
  [store-path f]
  (def owner (store/read-owner store-path))
  (if (and (store/owned-elsewhere? store-path) owner (owner "port"))
    (let [conn (client/connect (owner "port"))]
      (defer ((conn :close)) (f conn)))
    (f nil)))

(defn- admin-call [conn op args]
  (def r (client/command conn {"type" "admin" "op" op "args" args}))
  (if (= "accepted" (r "status"))
    (do (print (get-in r ["response" "value"] (r "message"))) 0)
    (do (eprint "nodecode: " (r "message")) 1)))

(defn cmd-add
  "nodecode add nc://NAME [--yes] [--wait SECONDS]: the cell installed and
  turned on -- by the organism serving this home when one does -- within
  SECONDS (600 unless said)."
  [o]
  (def words (or (o :words) []))
  (def at (index-of "--wait" words))
  (def given (when at (get words (inc at))))
  (def wait (cond (nil? at) cell-switch-seconds
                  (and given (peg/match ~(* (some :d) -1) given)) (scan-number given)))
  (unless (and wait (pos? wait))
    (answer-and-quit ["--wait takes the seconds add waits, a whole number above 0" 2 :error]))
  (def named (filter |(not= "--yes" $) (if at [;(slice words 0 at) ;(slice words (min (length words) (+ at 2)))] words)))
  (def yes (or (o :yes) (truthy? (index-of "--yes" words))))
  (unless (and (= 1 (length named)) (not (string/has-prefix? "-" (first named))))
    (answer-and-quit ["add takes one cell: nodecode add nc://NAME [--yes] [--wait SECONDS]" 2 :error]))
  (def src (first named))
  (def bare (string/replace "nodecode-" "" (string/replace "nc://" "" src)))
  (when (and (not (cells/shipped bare)) (not yes) (not (util/dir? (util/resolve-path src))))
    (if (os/isatty stdin)
      (do (prin "nodecode: " src " is code from outside this binary and runs with your authority. Install it? [y/N] ")
        (flush)
        (unless (string/has-prefix? "y" (string/ascii-lower (string (file/read stdin :line))))
          (print "nothing was installed") (os/exit 1)))
      (refuse 1 src " is code from outside this binary and there is no terminal to ask: nothing was installed; add --yes to install it")))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn
        (let [pid (get (store/read-owner (paths/store-path)) "pid")
              [ok r] (try [true (ev/with-deadline wait (client/command conn {"type" "admin" "op" "install" "args" [src wait]}))]
                       ([e] [false e]))]
          (cond
            (not ok) (refuse 1 (if (= r "deadline expired")
                                 (string "the nodecode serving this home" (if pid (string " (pid " pid ")") "")
                                         " did not answer within " wait " s; " bare " may still be coming on there")
                                 r))
            (= "accepted" (r "status")) (do (print (get-in r ["response" "value"] (r "message"))) 0)
            (do (eprint "nodecode: " (r "message")) 1)))
        # No organism runs: the cell is installed now and loads at the next launch.
        (let [rec (try (install-within src wait) ([e] (refuse 1 e)))]
          (print (rec :name) " installed; it loads at the next launch")
          0)))))

(defn cmd-remove [o]
  (def name (or (get (o :rest) 0) (refuse 2 "remove needs a cell name")))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "remove" [name])
        (do (print "moved to " (try (cells/remove-cell name) ([e] (refuse 1 e)))) 0)))))

(defn cmd-generations [o]
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "generations" [])
        (do (each g (generations/all) (print (g "n") "  " (g "at") "  " (g "version") "  " (g "reason"))) 0)))))

(defn cmd-rollback [o]
  (def n (or (scan-number (get (o :rest) 0 "")) (refuse 2 "rollback needs a generation number: nodecode rollback N")))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "rollback" [n])
        (let [changes (try (generations/restore! n) ([e] (refuse 1 e)))]
          (generations/seal! (string "rollback to " n))
          (each c changes (print c))
          (print "restored generation " n "; it loads at the next launch")
          0)))))

(defn cmd-snapshot [o]
  (when (> (length (o :rest)) 1) (refuse 2 "snapshot takes one NAME at most: nodecode snapshot [NAME]"))
  (def name (or (get (o :rest) 0) (images/dated-image-name)))
  (when-let [r (images/new-image-name-refusal name)] (refuse 2 r))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "image-save" [name])
        (refuse 1 "no organism runs in this home to snapshot: start one (nodecode), then take it")))))

(defn cmd-snapshots [o]
  (def words (o :rest))
  (def verb (get words 0 "list"))
  (def [_ name new] words)
  (unless (case verb
            "list" (<= (length words) 1)
            "rename" (= (length words) 3)
            (= (length words) 2))
    (refuse 2 "snapshots takes switch NAME|fresh, restore NAME, delete NAME or rename NAME NEW: "
            "nodecode snapshots [switch NAME|fresh | restore NAME | delete NAME | rename NAME NEW]; bare, the list"))
  (unless (index-of verb ["list" "switch" "restore" "delete" "rename"])
    (refuse 2 "snapshots knows switch, restore, delete and rename, not \"" verb "\""))
  (defn local [f] (print (string/trimr (try (f) ([e] (refuse 1 e))))) 0)
  (with-organism (paths/store-path)
    (fn [conn]
      (case verb
        "list" (if conn (admin-call conn "images" []) (do (prin (images/saved-images-text)) 0))
        "switch" (if conn (admin-call conn "image-switch" [name])
                   (refuse 1 "no organism runs in this home to switch: nodecode snapshots restore " name
                           " has the next launch boot it"))
        "restore" (if conn (admin-call conn "image-restore" [name])
                    (local |(images/restore-image name :restart false)))
        "delete" (if conn (admin-call conn "image-delete" [name]) (local |(images/delete-saved-image name)))
        "rename" (if conn (admin-call conn "image-rename" [name new]) (local |(images/rename-saved-image name new)))))))

(defn cmd-cells [o]
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "cells" [])
        (do (each c (cells/discover)
              (print (c :name) " " (if (c :error) (string "BROKEN: " (c :error)) (get-in c [:manifest :version]))))
          0)))))

(defn cmd-sessions [store-path]
  (def st (store/open store-path))
  (each s (take 50 (store/sessions st))
    (print (s :id) "  " (or (s :created-at) "") "  " (or (s "cwd") "") "  " (or (s "title") "")))
  (store/close st)
  0)

(defn cmd-gateway
  "nodecode gateway [VERB]: the verbs of background/gateway-verbs; with
  none, where the gateway stands.  A refusal of the words exits 2, one of
  the act 1."
  [o store-path]
  (def [kind verb rest] (background/read-gateway-words (o :rest)))
  (case kind
    :help (answer-and-quit [verb 0 :output])
    :refused (answer-and-quit [verb 2 :error]))
  (def force (truthy? (and (index-of verb ["off" "restart"]) (index-of "--force" rest))))
  (def words (if force (filter |(not= "--force" $) rest) rest))
  (def command (background/gateway-command-name))
  (defn report [state] (print (background/gateway-report state :command command)))
  (defn act [f]
    (def [ok v] (try [true (f)] ([e] [false e])))
    (if ok v (refuse 1 "gateway " verb ": " v)))
  (defn nothing-more []
    (unless (empty? words)
      (answer-and-quit [(verbs/usage-fail "nodecode gateway" verb
                                          (string verb " does not take " (string/join (map |(string/format "%j" $) words) " ") "."))
                        2 :error])))
  (case verb
    "status" (do (nothing-more) (report (background/gateway-state)) 0)
    "run" (do (nothing-more)
            # Windows gives a task's console program a console of its own:
            # the gateway lets go of it and writes to its log, as launchd's
            # agent does to its file.
            (when (and util/windows? (= :taskscheduler (background/service-manager)))
              (when-let [log (background/gateway-log-path)]
                (util/mkdirp (util/dirname log))
                (when (> (or (os/stat log :size) 0) (* 8 1024 1024))
                  (try (util/rename-over log (string log ".old")) ([_] nil)))
                (try (sys/console-detach log) ([_] nil)))
              (background/note-gateway-pid))
            (background/await-free-store store-path) (serve store-path))
    "stop" (do (nothing-more)
             (if util/windows?
               # The stop event first (a clean shutdown, as SIGTERM), else
               # the shutdown command, and the process ended past the wait.
               (do (print (case (background/stop-organism
                                  :send (fn [] (with-organism store-path
                                                 (fn [conn] (when conn (client/command conn {"type" "shutdown"}) true)))))
                            :not-running "not running"
                            :ended "stopped: it did not let go in time, and its process was ended"
                            "stopping"))
                 0)
               (with-organism store-path
                 (fn [conn] (if conn (do (client/command conn {"type" "shutdown"}) (print "stopping") 0)
                              (do (print "not running") 0))))))
    "setup" (do (when (> (length words) 1)
                  (refuse 2 "gateway setup takes one CHANNEL: nodecode gateway setup discord"))
              (unless (and (os/isatty stdin) (os/isatty stdout))
                (refuse 2 "nodecode gateway setup needs a terminal (no controlling tty); run it in one."))
              (shell/main store-path :setup (or (get words 0) true)))
    "on" (do (nothing-more) (def st (act |(background/gateway-on)))
           (print "the gateway is on") (report st) 0)
    "off" (do (nothing-more) (def st (act |(background/gateway-off :force force)))
            (print "the gateway is off") (report st) 0)
    "restart" (do (nothing-more) (def st (act |(background/gateway-restart :force force)))
                (print "the gateway restarted") (report st) 0)
    "logs" (let [follow (some |(index-of $ ["--follow" "-f"]) words)]
             (if follow
               (do (unless (background/gateway-unit-path) (refuse 1 "gateway logs: " (background/platform-reason)))
                 (if-let [argv (background/gateway-log-argv :follow true)]
                   (os/execute argv :p)
                   # A log file (launchd, the Task Scheduler): followed in
                   # this process, no tail(1).
                   (do (background/follow-log (background/gateway-log-path)) 0)))
               (do (nothing-more) (print (act |(background/gateway-log-text))) 0)))))

(defn- head-status
  "The status a HEAD of PATH on 127.0.0.1:PORT answers, or nil."
  [port path]
  (try
    (ev/with-deadline 3
      (with [s (net/connect "127.0.0.1" port)]
        (net/write s (string "HEAD " path " HTTP/1.1\r\nHost: 127.0.0.1:" port "\r\nConnection: close\r\n\r\n"))
        (def buf @"")
        (while (and (not (string/find "\r\n" buf)) (net/read s 1024 buf)))
        (when-let [[code] (peg/match ~(* "HTTP/1." 1 " " (capture (3 :d))) buf)] (scan-number code))))
    ([_] nil)))

(defn- open-target
  "Hand URL to the platform's own opener, detached (sys/open-target: the
  shell's open verb on Windows), a POSIX opener's output in the cache's
  nodecode/open-url.log. True when the opener took it; nil on a POSIX
  machine with neither WAYLAND_DISPLAY nor DISPLAY (an ssh session)."
  [url]
  (def log (unless util/windows? (util/path-join (paths/cache-dir) "open-url.log")))
  (when log (util/mkdirp (util/dirname log)))
  (sys/open-target url log))

(defn web-text
  "`nodecode web`: the page's link for the organism serving STORE-PATH,
  opened where there is a display. Returns [answer code stream]."
  [words store-path]
  (def owner (when (store/owned-elsewhere? store-path) (store/read-owner store-path)))
  (def port (when owner (get owner "port")))
  (def token (client/operator-token))
  (def status (when port (head-status port "/web/")))
  (cond
    (index-of "--help" words) [(verb-help "web") 0 :output]
    (some |(not= "--print" $) words) [(string "web takes --print alone, not " (find |(not= "--print" $) words)) 2 :error]
    (nil? port)
    ["nodecode is not running for this home: start it with `nodecode' (or `nodecode serve' to keep it running), then run this again" 1 :error]
    (nil? status)
    ["the nodecode running for this home does not answer yet: run this again in a moment" 1 :error]
    (not= 200 status)
    [(if (util/dir? (util/path-join (paths/cells-dir) "web"))
       "the web cell is installed, and the nodecode running for this home has not loaded it: restart it (`nodecode gateway stop', then `nodecode'), then run this again"
       "the web cell is not installed: run `nodecode add web', then run this again")
     1 :error]
    (nil? token) ["this home has no operator token" 1 :error]
    (let [link (string "http://127.0.0.1:" port "/web/#t=" token)]
      # --print: a program asked, which shows the page itself.
      (if (index-of "--print" words)
        [link 0 :output]
        [(string link "\n" (if (open-target link) "opened in your browser" "no display here: open the link in a browser on this machine")
                 "; it carries the operator token, so keep it to yourself")
         0 :output]))))

(defn cmd-profile
  "nodecode profile VERB ...: the named homes (profiles/profile-command)."
  [o]
  (def words (or (o :words) (o :rest)))
  # A switch from the command line replaces this process with the launch
  # that runs the profile, as upstream's launch performs it.
  (set profiles/switch-performer
       (fn [name _] (util/run-in-place (profiles/switch-plan name (client/self)))
         (string "switched to " name)))
  (try (do (print (string/trimr (profiles/profile-command words) "\n")) 0)
    ([e] (cond (profiles/needs-yes? e) (refuse 1 (e :needs-yes))
               (profiles/usage-refusal e) (answer-and-quit [(profiles/usage-refusal e) 2 :error])
               (do (eprint "nodecode: " e) 1)))))

(defn cmd-import
  "nodecode import: the preview, landed on --yes or when the operator says
  so. With an organism serving this home it runs the import; with none the
  store's lock is held here for the length of it."
  [o]
  (when (o :help) (print (import-route/entry 'help)) (os/exit 0))
  # The repositories an import holds, listed or one taken back: files and
  # config alone, no store.
  (when (or (o :sources) (o :remove))
    (def settings ((import-route/entry 'settings)))
    (print (try (if (o :sources) ((import-route/entry 'sources) settings) ((import-route/entry 'remove-source) (o :remove) settings))
             ([e] (refuse 1 "import: " e))))
    (os/exit 0))
  (def request (try ((import-route/entry 'request-of) (o :rest) o) ([e] (refuse 2 e))))
  (def store-path (paths/store-path))
  (def ask (when (and (os/isatty stdin) (os/isatty stdout))
             (fn [] (prin "Bring it over? [y/N] ") (flush)
               (string/has-prefix? "y" (string/ascii-lower (string/trim (string (or (file/read stdin :line) ""))))))))
  (defn local [args]
    (def lock (store/try-own store-path))
    (unless lock (break [false "import: the organism serving this home started meanwhile; run the import again"]))
    (def st (store/open store-path))
    (def r (try [true ((import-route/entry 'admin-op) args st)] ([e] [false (string "import: " e)])))
    (store/close st)
    (store/release store-path)
    r)
  (def [code text]
    (with-organism store-path
      (fn [conn]
        ((import-route/entry 'command) request :ask ask
                            :call (when conn
                                    (fn [args]
                                      (def r (client/command conn {"type" "admin" "op" "import" "args" args}))
                                      (if (= "accepted" (r "status"))
                                        [true (get-in r ["response" "value"] (r "message"))]
                                        [false (string "import: " (r "message"))])))
                            :local local))))
  (if (zero? code) (print (string/trimr text "\n")) (eprint "nodecode: " (string/trimr text "\n")))
  code)

(defn- verb-words
  "WORDS with the verb's --help answered: the words, else exit."
  [verb words]
  (when (some |(index-of $ ["--help" "-h"]) words) (print (verb-help verb)) (os/exit 0))
  (when-let [flag (find |(string/has-prefix? "-" $) words)] (refuse 2 "no option " flag))
  words)

(defn- account-run
  "Run the sign-in F, its failure as a refusal: => 0."
  [f]
  (try (do (f) 0)
    ([e] (eprint "nodecode: " (account/sign-in-text e)) 1)))

(defn cmd-login
  "nodecode login [--api]: the browser sign-in, with no store or shell."
  [words]
  (when (= "--subscription" (first words))
    (unless (account/mode-offered? "subscription")
      (refuse 2 "login signs in for API credit: no plan is sold now, so there is no --subscription")))
  (def mode (when (index-of (first words) ["--api" "--subscription"]) (string/slice (first words) 2)))
  (def rest (verb-words "login" (if mode (slice words 1) words)))
  (unless (empty? rest)
    (refuse 2 "login signs in with a browser and takes no CODE; a code from the Machines page is nodecode machine link " (first rest)))
  (account-run |(account/login nil :mode (or mode (first account/offered-modes)))))

(defn cmd-machine
  "nodecode machine link [CODE]: the Machines-page link."
  [words]
  (def words (verb-words "machine" words))
  (unless (= "link" (first words)) (refuse 2 "machine takes one verb: nodecode machine link [CODE]"))
  (when (> (length words) 2) (refuse 2 "machine link takes at most one CODE"))
  (account-run |(account/login (get words 1))))

(defn cmd-logout
  "nodecode logout: through the organism serving this home, so every shell
  on it is told; with none, or one that does not answer, here."
  [words store-path]
  (unless (empty? (verb-words "logout" words)) (refuse 2 "logout takes no argument"))
  (def text
    (with-organism store-path
      (fn [conn]
        (if (nil? conn)
          ((account/logout-json) "logout")
          (let [[ok r] (try [true (client/command conn {"type" "admin" "op" "account-logout" "args" []})]
                         ([e] [false e]))]
            (if (and ok (= "accepted" (r "status")))
              (get-in r ["response" "value"])
              ((account/logout-json (string "the organism serving this home did not answer ("
                                            (if ok (r "message") r)
                                            "), so its open shells keep the account until it restarts"))
                "logout")))))))
  (print text)
  0)

(defn cmd-update
  "nodecode update [VERSION] [--check]: through the organism serving this
  home when one does, else here."
  [words store-path]
  (answer-and-quit
    (with-organism store-path
      (fn [conn]
        (update/update-text
          words
          :call (when conn
                  (fn [args]
                    (def r (client/command conn {"type" "admin" "op" "update" "args" args}))
                    (if (= "accepted" (r "status"))
                      (get-in r ["response" "value"])
                      (error (r "message"))))))))))

(defn cmd-doctor []
  (print "nodecode " organism/version " (Janet " janet/version ")")
  (print "openssl: " (sys/openssl-version))
  (print "home: " (paths/home))
  (print "git: " (or (util/which "git") "missing (the layer and generations need it)"))
  (def [ok v] (try [true (http-probe)] ([e] [false e])))
  (print "https: " (if ok (string "ok (" v ")") (string "failed: " v)))
  0)

(defn- shell-launch
  "Open the shell O's line asks for -- full-screen on a terminal, else the
  line-mode shell -- with its first prompt and the target its fresh session
  runs on.  The full-screen shell reads the text piped into stdin first: it
  leads the first prompt (launch-args/piped); the line shell reads its lines
  from stdin instead."
  [o &named session continue setup pick]
  (def terminal (terminal/terminal-present?))
  # Upstream's terminal-refusal: a shell draws on a terminal, and a process
  # with none is told so -- unless NODECODE_LINE_SHELL=1 asks for the line
  # shell, which then reads its lines from stdin (or Windows, where the
  # console is the line shell's).
  (unless (or terminal (line-shell-asked?) util/windows?)
    (eprint "nodecode " (if (o :command) (string (o :command) " ") "")
            "needs a terminal (no controlling tty); run it in one.")
    (os/exit 2))
  (defn first-prompt []
    (try (launch-args/piped (o :prompt))
      ([e] (refuse 2 (or (launch-args/usage-refusal e) e)))))
  (cond
    (full-screen?)
    (tui-run (store-of o) :session session :continue continue :setup setup :pick pick
             :first-prompt (first-prompt) :images (o :images) :target (o :target))
    # The line shell asked for on a terminal, stdin a pipe or a file: as the
    # full-screen shell does, the piped text leads the first prompt and the
    # shell reads its lines from the terminal.
    (and terminal (not (os/isatty stdin)))
    (shell/main (store-of o) :session session :continue continue :pick pick
                :first-prompt (first-prompt) :images (o :images) :target (o :target)
                :input terminal/terminal-device)
    (shell/main (store-of o) :session session :continue continue :pick pick
                :first-prompt (o :prompt) :images (o :images) :target (o :target))))

(defn main [& argv]
  (def args (slice argv 1))
  # How to start this program again: for workers and a client's organism.
  (set client/self-argv
       (let [exe (dyn :executable)
             file (dyn :current-file)]
         (if (and file (string/has-suffix? "main.janet" (string file)) exe (not (string/find "nodecode" (util/basename exe))))
           [exe (util/resolve-path file)]
           [(or (when (= :linux (os/which)) (try (os/readlink "/proc/self/exe") ([_] nil)))
                (when util/windows? (try (sys/self-path) ([_] nil)))
                # Elsewhere (macOS) the path it was started by, its links
                # followed as /proc/self/exe's are: a build started through
                # the release's `current' link names its own release.
                (when-let [a (first argv)]
                  (def p (if (string/find "/" a) (util/resolve-path a) (util/which a)))
                  (or (when p (util/real-path p)) p))
                "nodecode")])))
  # Windows' jail runner (jail.janet's run-main, srt's place there): the
  # serve argv it carries has options of its own, so it is taken before the
  # launch's options are parsed.
  (when (= "jail-run" (first args))
    ((slot/resolve jail 'run-main) ;(slice args 1)))
  (set util/self-argv client/self-argv)
  (def o (parse-args args))
  # Help and the version read no home, so a profile that does not exist yet
  # never stands between an operator and the help.
  (when (o :version) (print "nodecode " organism/version) (os/exit 0))
  (when-let [[topic more] (o :help)]
    (answer-and-quit (try [(launch-help-text topic more) 0 :output]
                       ([e] [(string e) 2 :error]))))
  (when-let [p (o :profile)]
    (unless (or (= p "default") (util/dir? (paths/profile-home p)))
      (refuse 2 "no profile \"" p "\". \"nodecode profile create " p "\" makes one."))
    (set paths/*profile-flag* p))
  (paths/set-home!)
  (when (o :pristine) (os/setenv "NODECODE_PRISTINE" "1"))
  (def cmd (o :command))
  # A script's lock or append (file-lock.janet): no home, no organism.
  (when (index-of cmd ["lock" "append"])
    (def [file arg] [(get (o :rest) 0) (get (o :rest) 1)])
    (unless (and file arg (= 2 (length (o :rest))))
      (refuse 2 (if (= cmd "lock") "lock takes a file and one command: nodecode lock FILE COMMAND"
                  "append takes a file and one line: nodecode append FILE LINE")))
    (flush)
    (os/exit (if (= cmd "lock") (file-lock/lock-main file arg) (file-lock/append-main file arg))))
  (when (and (index-of cmd ["add" "remove" "profile" "profiles" "generations" "rollback" "update" "secrets" "sandbox" "snapshot" "snapshots" "trial" "warm" "warm-dump" "import"]) (or (o :store) (o :ephemeral)))
    (refuse 2 cmd " is a command of its own: nodecode [-p NAME] " cmd " ..."))
  # The jail fronts the organism a shell starts: a serve, rpc or one-shot
  # command under --sandbox would run unjailed while the line said otherwise.
  (when (and (o :sandbox) (not (index-of cmd [nil "resume" "setup"])))
    (refuse 2 "--sandbox is a shell's flag: nodecode [-p NAME] --sandbox [resume SESSION-ID]"))
  # A sandboxed shell: the jail's settings written and its port chosen
  # before anything paints, or the reason it cannot run (jail.janet).
  (when (o :sandbox)
    (when-let [refusal ((slot/resolve jail 'preflight) (store-of o))]
      (answer-and-quit [refusal 1 :error])))
  # A home that has run sandboxed loads its folder in the jail only: what the
  # jail wrote into its layer or cells would otherwise run here, outside it.
  (when-let [refusal (home-sandbox/jailed-refusal
                       (paths/home)
                       :asked (o :sandbox)
                       :sandboxed (home-sandbox/sandboxed-process?)
                       :loads (or (index-of cmd [nil "resume" "setup" "serve" "rpc" "mcp"])
                                  (and (= cmd "gateway") (index-of (get (o :rest) 0) ["run" "setup"]))))]
    (answer-and-quit [refusal 1 :error]))
  # Only a shell opens the TUI: every process that never will -- the
  # organism above all, which lives as long as its home is served -- lets
  # go of its pack instead of carrying it for its whole life.
  (when (index-of cmd ["serve" "rpc" "mcp" "acp" "worker"]) (lazy/release! tui))
  (def code
    (case cmd
      nil (shell-launch o :continue (o :continue))
      # The shell with the setup walk on its first frame: the full-screen
      # shell only, as upstream's verb that says TERMINAL.
      "setup" (do (unless (empty? (o :rest)) (refuse 2 "setup takes no arguments: nodecode setup"))
                (unless (full-screen?)
                  (eprint "nodecode setup needs a terminal (no controlling tty); run it in one.")
                  (os/exit 2))
                (shell-launch o :setup true))
      "resume" (do (when (o :ephemeral) (refuse 2 "--ephemeral cannot resume: a fresh store has no session; resume one with --store PATH"))
                 (when (and (o :continue) (not (empty? (o :rest)))) (refuse 2 "a launch opens one session: nodecode resume [SESSION-ID], or nodecode -c"))
                 (when (and (o :prompt) (empty? (o :rest)))
                   (refuse 2 "a bare resume opens the picker, and a first prompt needs its session: nodecode resume SESSION-ID -- PROMPT, or nodecode -c -- PROMPT"))
                 # Bare, the shell opens on the session picker (upstream's :pick).
                 (shell-launch o :session (get (o :rest) 0) :continue (o :continue)
                               :pick (and (empty? (o :rest)) (not (o :continue)))))
      "serve" (do (when (o :ephemeral) (refuse 2 "--ephemeral is a shell's flag: a headless owner names its store with --store PATH"))
                (let [sp (store-of o)] (crash/guarding sp |(serve sp))))
      "rpc" (do (when (and (o :cursor) (empty? (o :rest)))
                  (refuse 2 "--cursor resumes a session past a log position: nodecode rpc SESSION-ID --cursor N"))
              (rpc/main (store-of o) (get (o :rest) 0) (o :cursor)))
      "mcp" (mcp/main (store-of o))
      "acp" (do (unless (empty? (o :rest))
                  (refuse 2 "acp is a command of its own: nodecode [-p NAME] acp [--store PATH | --ephemeral]"))
              ((slot/resolve acp 'main) (store-of o)))
      "worker" (do (sandbox/worker-main (or (o :policy) "readonly")) 0)
      "add" (cmd-add o)
      "remove" (cmd-remove o)
      "cells" (cmd-cells o)
      "sessions" (cmd-sessions (store-of o))
      "generations" (cmd-generations o)
      "rollback" (cmd-rollback o)
      "snapshot" (cmd-snapshot o)
      "snapshots" (cmd-snapshots o)
      "trial" (launch/trial-main)
      "warm" (launch/warm-main)
      "warm-dump" (do (when (empty? (o :rest)) (refuse 2 "warm-dump writes one image: nodecode warm-dump PATH"))
                    (launch/warm-dump-main (get (o :rest) 0)))
      "gateway" (cmd-gateway o (store-of o))
      "profile" (cmd-profile o)
      "profiles" (cmd-profile o)
      "import" (cmd-import o)
      "doctor" (cmd-doctor)
      "web" (answer-and-quit (web-text (or (o :words) []) (store-of o)))
      "login" (cmd-login (o :words))
      "logout" (cmd-logout (o :words) (store-of o))
      "machine" (cmd-machine (o :words))
      "update" (cmd-update (o :words) (store-of o))
      "secrets" (answer-and-quit (if (index-of (o :words) [["--help"] ["-h"]]) [(verb-help "secrets") 0 :output]
                                   (secrets/answer (o :words))))
      "sandbox" (answer-and-quit (if (index-of (o :words) [["--help"] ["-h"]]) [(verb-help "sandbox") 0 :output]
                                   (home-sandbox/answer (o :words))))
      "help" (do (prin (launch-help-text (get (o :rest) 0))) 0)
      "version" (do (print "nodecode " organism/version) 0)
      (refuse 2 "no command " cmd)))
  # Exit at once: a reader thread blocked on a terminal must not hold up
  # (or deadlock) the C library's exit-time flush of stdio.
  (flush) (eflush)
  (os/exit (or code 0) true))
