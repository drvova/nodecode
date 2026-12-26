# Porting notes: the cells that come with nodecode

What stands behind each cell of [CELLS.md](CELLS.md), and where it is unlike the Lisp cell
of the same name. The rest of the port is in [PORTING.md](PORTING.md).

## board

`cells/board` lets sessions read each other's posts. A session joins a board by its
name, with the tool `board` or the operator's `/board NAME`, and is on one at a time.
What others post there comes with its next model request, through `on_news`: in the
middle of a turn that runs, or as the next one begins. A post is signed with the id of
the session that called the tool, or with `operator` for `/board post`, and never by a
word the model wrote.

**One text file per board is what is kept**, `boards/NAME.txt` in the cell's data
folder: a line for each post, join and leave, only ever added to, and read again as the
cell starts. A member's cursor is how far into the file it was shown. The cursors are in
`cursors.json` beside it, and without that file a member goes on from where it joined.
Who joins starts at the end, so nothing old is played to it. One request is told at most
4000 characters of posts, the newest first; the rest are counted.

**A wake.** A post with `@ID` starts the turn of that member when nothing runs or waits
in it. The prompt of a wake says how many in a row led there, and a post made in that
turn reads the number back from `nc.turn_about`, so the count outlasts a restart. Past
`hops` nobody is woken. A turn that anything else began counts from nothing again.

### Differences

- **In a chat `/board` does not work**, so there only the model can join one. A chat
  room's session is never woken, as in Lisp.
- **The files are the authority**, and not a rendering of the event log. Posts, joins
  and leaves are not in the log, and a file that is removed is not written anew.
- **Joins and leaves are lines in the file** beside the posts.
- **`/board` has no dialog.** It tells the board, who is on it, the last ten posts and
  the other boards.
- **A session that joined before its first prompt** and was then closed is listed as
  gone. Lisp makes it a session as it joins.
- Times are told with their date, and Lisp's stores each have boards of their own.

## check

`cells/check` runs a person's commands after the rounds of calls that wrote files they
are for. The Lisp has no such cell.

**The files** are those that `nc.write_file` and `nc.edit` wrote in the running turn.
`nc.session_about` lists them as `written`, each path once with the count of its last
write, and `cell.Session` has the field. What a shell command wrote is not among them, nor
what a cell wrote. A file outside the session's folder fits no rule. A pattern without a
`/` is held against the file's name, another against its path in the folder.

**What is new.** A problem is a line that a failing check printed. It is compared without
the numbers that say where or how long: behind a colon, a bracket or `line`, at the line's
beginning, and those with a unit of time. A line said more often than before is new. What
was wrong before the turn's first write is known only when the check is for the whole
folder and took under 5 s the last time: it then runs as the turn starts. Otherwise the
first run is told as `after your edit, check (...) says:`. A check with `{files}` knows
the files it was given in this turn.

**Time.** nodecode gives up on an `on_news` after 30 s, so all commands of one round have
26 s between them, and `seconds` is 25 at most. One that is stopped is left alone for the
rest of the turn and runs once as it has ended, for at most 10 minutes, on the files it
missed. What it says then is a notice, since the model's turn is over. After a cancelled
turn nothing runs. A command that the shell cannot start (exit 126 or 127) gives one
notice and is off in that folder until `/check on`.

**The rules** are in the config, or in `folders.json` of the cell's own folder, bound to a
folder by `/check on`. A session made for one task runs none.

## chrome

The cell in `cells/chrome` lets the model drive the operator's own, signed-in Chrome.
The work is done by pi-chrome's MV3 extension, which is vendored unchanged from the Lisp
cell in `browser-extension/`. The cell copies it, as it starts, to `~/.nodecode/chrome-extension/` when
the version there is another, and puts the secret beside it, readable by this account
only. Both builds share that folder, so an extension that was loaded for the Lisp build
goes on working.

`bridge.odin` is a small HTTP server on 127.0.0.1:17318, one thread to a connection. The
extension's poll is held for up to 25 s and answered with the next command; its result
comes back as a POST. The threat model is that of the Lisp README: loopback only;
browser origins other than the extension refused; `/next`, `/result` and `/command` only
with the secret, compared in constant time; one extension id, which on Linux is worked
out from the folder as Chrome does; no commands while two Chrome profiles poll; heads up
to 16 KiB, bodies up to 16 MiB, 64 connections. `/status` is open, and holds nothing of
any page.

One process has the port. Another of the same home sends its commands through that one
(`relay.odin`), and tries for the port every 5 s and before each command. The wire is
the Lisp cell's, so either build may be the one that serves.

The model has one tool, `chrome`, with an action and its arguments, and the skill
`chrome` with all of them. Answers are text of at most 6000 bytes unless `limit` says
more, made by `format.odin`. A screenshot is saved and its path answered.

### Differences

- One tool with actions in place of the functions of the `chrome:` package. Arguments
  have the extension's own names (`urlIncludes`, not `:url-includes`).
- `/chrome` takes its verb as an argument (`status`, `doctor`, `install`, `background
  on|off`) and has no panel to pick from.
- There is no `enabled` setting: `nodecode cells chrome off` is that.
- A `port` setting, for tests. The extension's manifest only allows 17318.
- A request must name 127.0.0.1 or localhost with the port as its host. The Lisp bridge
  does not look, which leaves `/status` readable to a site that points its own name at
  this machine.
- On Windows the extension's id is not worked out ahead: the first extension with the
  secret is the one, until the process ends.
- `/chrome install` opens chrome://extensions on Linux only, and does not show the
  folder in a file manager. On Windows the operator opens the page.
- Screenshots are readable by this account only and named by UTC time. The tiles of a
  full page are listed in the answer with their place, not in a JSON file beside them.
- There is no `timeout` argument. A command has 30 s, a full page's screenshot 120 s,
  and longer when `timeoutMs` asks for it, up to 300 s.
- JSON is answered compact, with its members sorted.
- A call that the operator stops does not take its command back: the extension may still
  be given it until its time is up.
- The doctor needs the port for its last remark only (another extension polling); from a
  process that relays, that remark is missing.

## commit

`cells/commit` answers `/commit` with a turn to begin and what git has as its facts; it
runs no command that changes anything, the model does. It is on from the start.
[PORTING.md](PORTING.md) tells how it knows whose a change is. The session's own part
comes from nodecode, `cell.traces`: what each file was before and after every turn that
wrote it. Lisp has no such command.

## context

One procedure that puts one rule behind the system prompt: when to edit the context
during long work, and when not to. `src/engine/prompt.odin` has the calls (`nc.window`,
`nc.window_drop`, `nc.recall_entry`) and the engine says so when the window is nearly
full, but neither says that settled work should go before that. The rule does, and is
there only while the cell is on. Its words are always the same, so the provider's cache
holds, and forks and resumed sessions have it too.

### Differences

- **The rule names this build's calls.** A message is found by `nc.window()`, since
  results do not end with their seq here. So an edit takes a look first, where the Lisp
  needs none.
- **It is off until it is turned on.** In Lisp it is compiled in.
- **It cannot say "keep only these"** (`:drop t :keep`): a range is always named.

## cron

Prompts on a schedule. `cells/cron` keeps its jobs in `jobs.json` in its data folder,
which is written whole to a file beside it and renamed before anything is done on the
strength of it. One job, `tick`, sleeps until the next job is due, 20 seconds at most,
and is woken by a change, a check that ended or a turn that did. `schedule.odin` and
`zone.odin` are pure: the moment and the zone are passed in, and the tests go by that.

A fire is written down, and the schedule moved past it, before the prompt is given, so a
crash between the two loses that fire (it is recorded as not fired) and never sends it
twice. Its turn runs in a session of the job's own, which `session_begin` makes at the
first fire. The answer goes by `session_prompt` to the session that made the job and
stays in `jobs.json` until it is taken; a crash just then sends it twice rather than
never. A turn cut off by the end of the process is taken up again at the next start. A
failed one is left out of what the next fire is told: that goes on in a fork from before
it. A fire found late goes out within half the time to the next one (two minutes at
least, two hours at most) and is recorded as missed after that.

Checks run on threads of their own, through `nodecode:programs`, and are killed whole at
their limit or when the cell is turned off. Who may change jobs is judged in `gate.odin`,
before the tool runs: what a job's own session asks of it is refused there.

The wake is one more job with its own clock between two bounds. It is passed over at no
cost when nothing is new, and `on_call` lets its turns only look: `eval` code is read
token by token against a list of what only reads, and so is each program of an `nc.sh`
line. That holds a wake that drifts, not one that sets out to get around it, since it
runs in the process.

`core:time/timezone` reads the system's zones, but compares the changes of a rule with
UTC though they are in local time, so its own conversions are hours off around a change.
`offset_at` reads the same data itself. Against Python's `zoneinfo` it gave the same
offsets at 12019 moments of 17 zones over 14 years.

### Differences

- **One tool and two commands** in place of the Lisp functions: `cron` with an action,
  `/cron` and `/wake`. There is no panel, no page on the web, no `(cron ...)` form.
- **The wake is turned on by the operator alone**, with `/wake on`, and its budget for a
  day is tokens, `tokens=`, not dollars, which nothing here can tell. There is no digest
  of costs.
- **What counts as news for a wake**: jobs that went wrong, turns that ended in other
  sessions, a promise in the last answer of those, and changed files of the folders in
  `wake_folders`. CI runs, goals and waits are not looked at, and older answers are not
  read for promises. The first wake comes after `min`, with no chance added.
- **A schedule that never comes is refused**, as `0 0 30 2 *`. A time that the clock
  skips comes as it lands, and one that it shows twice comes the first time; only a `*`
  for the hour goes by the minutes that pass.
- **What cannot be given to a session counts as a failure** towards the pause, and so
  does a failed check. A one-off that fails tells its session too, as it has no other
  try.
- **A job keeps the model it was made with.** `edit` changes the rest.
- **Each failed fire leaves its session in the list**, since the next goes on in a fork.
- **A check is not told the session** in its environment.
- **`minutes` refuses the turn's calls when it is up**, and the turn is stopped a minute
  later. In between it can still answer.
- **The Lisp build's jobs are not read.**
- **A job does not keep the process alive.** `gateway on` does on Linux with systemd;
  elsewhere `serve` has to be kept running.

## cyber-security

`cells/cyber-security` reads a feed of recent advisories and says which of them this
machine, or a site's folder on it, still needs the patch for. The model has one tool,
`security` (`report`, `show`, `list`), and the skill `check-and-patch-a-site`. The
operator has `/security`, with `show ID`, `check [DIR] [HOST]` and `refresh`.

**The feed is data.** It is fetched from `feed_url` at the start and every
`refresh_hours`. It decides which advisories there are and what a version means, never
which program runs. A command runs only when the `advisories.json` built into the cell
carries it word for word, or when it is the one that asks Python for a package's
version. Then the package's name is an argument to a script of the cell's own. A folder
or host name that could end its quotes is not filled in, and the name of a package
cannot lead out of the site's folder. What is not run is `SKIP`, with why.

**A feed out of form is refused whole**, by the rules the Lisp build publishes it under.
The last good copy goes on, or before there was one the copy that came with the cell.
The first line of every answer says which it is and how old.

**What is not known is never shown as patched.** `ERROR` is a check that did not come to
an answer, `SKIP` one that was not made, and either keeps an advisory from being `ok`.
On Windows that is every check that needs `sh`, `cat` or a path like `/tmp`.

**Programs are found along the PATH only** and run in the cell's own empty folder, since
Python looks for modules where it stands and that may be a stranger's project. Each has
20 seconds, on a thread of the cell's own, so that it is ended even when the call that
asked for it was stopped. On Linux it is ended with all it started.

### Differences

- **There is no scan.** `scan`, `scan-report` and `feed-problems` with `:since` are how
  nodecode's own team writes and publishes the feed: they collect news, sort it with a
  decider model and gate the push. `UPDATING.md` stays with the Lisp cell too.
- **`check`, `advisories`, `field` and `refresh` cannot be called from evaluated code**,
  and the model cannot have the feed read again. `commands` is part of `show`, which
  gives the words of each check for a machine reached over ssh.
- **`/security` is text**: no panel with a row for each advisory, no search in it.
- **An advisory with one check that passed and one that was not made is `SKIP`.** In
  Lisp it is `ok`.
- **More is told as unknown.** Lisp has a program that fails, a lock file that does not
  parse and a version like `dev-main` as not installed, and a command that fails without
  output as fine. A `package.json` without a lock file or `node_modules`, or a
  `composer.json` without `composer.lock`, is unknown here too.
- **A site's folder has to be there**, by its whole path; else nothing is checked. A
  word that is neither a folder nor a host is refused. Lisp goes on without either.
- **More of a project is read**: every copy of a package in `package-lock.json` and not
  only the top one, pnpm's store, and `packages-dev` of `composer.lock`. The worst
  counts. A plugin's version is read from the file that has its `Plugin Name`.
- **The whole form of a feed is checked when it is read**, and a control character in it
  refuses it. Lisp checks only that entries have an id. A kind of check it does not know
  is `ERROR` in both.
- **Advisories that are not found here, and those that only want a folder or a host, are
  listed by their ids**, not with a line each.
- **A path in a `files` check** may have `*`, `?` and `[]` in its parts, but not `**`.
- **A `match` is a pattern of `core:text/regex`.** Of inline options it knows `(?i)` at
  the start.
- On Windows only `.exe` programs are run. One that is a `.cmd` or `.bat` there is
  `ERROR`.

## experience

After a turn of the operator's that ran a tool, or that failed or was stopped, a fork of
the session at that turn looks back on it. It keeps verified facts, preferences, lessons
and procedures with `nc.remember` and `nc.skill`, and answers a recap. The session is
told that recap once, as its next turn begins: `on_news` says `[experience]`, whose
note it is, and that it is not the operator's words. A recap that begins with
`ATTENTION:` is shown to the operator as well.

**Which turns count** is `is_origin` and `passed_over`. Turns that a cell asked for,
forks and reflections never do, so nothing reflects on itself. Neither does a turn the
provider refused for its limit. `/experience on`, `off` and `auto` go before the setting
for one session, and `/experience reflect` looks back on the last turn now.

**One at a time for a session.** Only the newest turn waits behind one. A recap is
dropped when the operator had a turn meanwhile or undid the one it is about, and
`/experience` counts what was dropped and why. A turn a cell asked for in between is
nobody moving on: the recap then says which turn it is of.

**What a reflection may do** is held by `on_call`, not asked of it. Its eval may hold
only calls of `nc.remember`, `nc.skill` and what reads. `offender_of` goes through the
tokens and refuses the rest unrun: another procedure, a definition, a loop, another
cell's tool. Past `budget_seconds` nodecode refuses its calls, and a minute later it is
stopped. Turning the cell off stops those under way, and one that nodecode ended under
is stopped at the next start.

### Differences

- **There are no sightings, and the index is not ranked by them.** Every use counts
  alike in `usage.jsonl`, whatever its kind, and `nc` cannot write a line there. So what
  helped and what did harm is not told apart, and `experience:sight` and `sightings`
  have no counterpart.
- **The recap is not in the transcript.** In Lisp it is recorded as an exchange. Here
  the model reads it ahead of the next prompt, and `/experience` shows the last one.
- **A reflection repairs nothing.** It judges by the evidence in the turn, and what is
  unproven goes into the recap. There is no `verification_repair_attempts`.
- **It neither defines nor forgets**, since it is a fork. It replaces a memory or a
  skill under its name, and keeps code as a skill's steps.
- **A reflection has five minutes** unless `budget_seconds` says otherwise. In Lisp it
  has what other turns have, as a rule no end.
- **There is no `sources` setting.** nodecode tells a cell only whether another cell
  asked. The model cannot start a reflection.
- **What is urgent goes to the shells**, not to a chat room.
- **After a restart `/experience reflect` knows the last turn that the cell heard end.**
- **It is off until it is turned on.** In Lisp it is on from the start.

## goal

`cells/goal` keeps a session taking turns until a check passes. The operator sets a goal
with `/goal`, the model with its tool `goal`:

    /goal make the tests pass                      a judge decides
    /goal check "just test" make the tests pass    a command decides: done when it exits 0
    /goal turns 5 ways 3 check "just test" ...     at most 5 turns; tried 3 ways at once
    /goal measure "./bench.sh" lower be faster     a number decides, a try a turn
    /goal                                          how it stands
    /goal stop

The options stand ahead of the words, in any order, and the command in quotes. A word
that is not followed by what an option takes begins the goal, as in `/goal check the
docs`. In double quotes `\"` is a quote and every other backslash is the shell's; in
single ones nothing is special.

**A step at a time.** A goal is a file, `ID.json`, in the cell's folder, written whole
at each step. `take_steps` alone checks, forks and prompts. `on_turn` notes that a turn was
cancelled and wakes it. It then compares what the file says with the session and the
log, and takes the one step that is due. So the end of a turn that nobody heard is found
as well, and a restart loses nothing. A turn is given only to a session that is idle:
when the operator spoke meanwhile, their turn is checked instead.

**The check.** A command runs through `sh -c` in the session's folder. Past
`check_seconds` all it started is killed. A judge is an apart fork at the turn that just
ended, told to change nothing. It is met when its first line says MET. Past
`judge_seconds` its calls are refused, and a minute later it is stopped, which ends the
goal. `on_call` refuses the calls over `judge_calls`.

**The ways.** Once the session is idle, its folder is committed as it stands through an
index of the cell's own: the person's index, files and branches stay as they are. Each
attempt is an apart fork in a git worktree of that commit, with a goal of its own. When
more than one meets the check, a picker reads their answers and changes, by letter and
in a shuffled order. The kept one's changes reach the folder as one `git apply`, whole
or not at all. When they do not fit any more, the goal fails, and they stay in the copy
and as a patch.

**The number** (`measure.odin`), which the Lisp's cell has not. The command runs three
times and the middle value counts: the last number of the last line it prints. Where it
begins, the values' spread is the noise, and a gain has to be more. Before each try the
folder is committed as for the ways, and once more as its turn ends, on the session's
thread, so that nothing done after it is taken for the try's. A try without a gain is put
back from the first commit, file by file: one that is no longer as the turn left it is
somebody else's by now, stays, and is named to the model and in `/goal`. What changed
while the turn itself ran counts as the turn's, since a shell command may have written it.
Where nodecode came too late to see how a turn left the folder, nothing is put back, and
the goal ends and says so. What git ignored ahead of a try is let be, whatever the try did
to `.gitignore`. The files are taken as they are, without git's line endings or filters;
where git insists on them, before 2.41 or by `.git/info/attributes`, it undoes them again.
They are written into the file that is there, so its rights stay; a folder that a try made
may stay empty. A try that changed a file among the command's words is put back
unmeasured. It takes a turn but is none of the 5 tries in a row that end it. The
repository, the command and its number are looked at first; the last two take as long as
the command does, so they are refused in a notice and not in the answer to `/goal`. The
verdict is in the goal's file ahead of the putting back, so a restart goes on from there;
the model's turn that was cut off ends the goal, as with any other. The model's tool sets
no such goal.

**The end** is a notice to the operator, and the session's model is told of it once, as
its next turn begins.

### Differences

- **Options have no dashes and stand in front.** `--check CMD`, `--turns N` and `--k N`
  are `check "CMD"`, `turns N` and `ways N`. There are no panels: `/goal` prints the
  state and the grammar.
- **`(goal:start)`, `(goal:status)` and `(goal:stop)` are one tool** with an `action`;
  `:k` is `ways`. The prompts are the Lisp ones but for that name.
- **The end is no turn of the session's.** Lisp writes a settled exchange, which a chat
  room gets as a message. Here nothing but a prompt can write to a session, and it would
  cost a turn. So a room gets the answers of the turns, but not the verdict; `/goal`
  there tells it.
- **A turn of the goal's never waits behind another**, so none has to be taken back when
  the goal ends. If a prompt comes in the very moment one is given, that one may still
  run after a `/goal stop`.
- **A goal is not set in a fork made for one task**: a judge, a picker, an attempt, a
  fork of `nc.fork`. Lisp allows it.
- **An attempt's definitions are its own** and go with it. In Lisp all share one image.
- **An attempt's session cannot be opened once its copy is cleared away**, since
  nodecode opens no session whose folder is gone. Its log stays, and its answer is in
  the goal's end.
- **What the worker counts as cancelled** includes a turn that the operator took back
  before it said anything, which an undo then hides.
- **Limits are in bytes**, not characters: 4000 for the words, 1500 of what a check
  said.
- **After a restart a judge has its time and its calls anew.**
- **The last 50 goals are kept.** In Lisp they stay in the log.
- **A repository's own `.nodecode` at its top is left out of the copies too**, not only
  that of the session's folder: a home may be in a repository.

## guard

`cells/guard` refuses a short list of risky shell commands before they run. It is a
speed bump, not a security boundary: evaluated code has the whole authority of the
account, and can be written in a way that no pattern sees. It is one procedure `@(on = "call")` over a
table of patterns, the Lisp cell's.

**A call is read, not searched.** `call.odin` parses the code of an eval with
`core:odin/parser` and finds the calls that start a program: `nc.sh`, `nc.sh_status`,
`programs.run`, `os.process_exec`, `os.process_start`, `system` and `popen`, by the package that a name
was imported from. What each is told to run is taken from its strings, quoted or raw,
from `nc.text("name")`, from constants joined with `+`, and from a name that is given
one such value in the call. A comment, a file's text or a message that names a danger is
none of these, and passes.

**A command made as the code runs cannot be worked out**: one from `fmt.tprintf`,
`strings.concatenate`, a parameter, or a name with two values. As in Lisp, every string
in the code is then read as a command by itself. So `fmt.tprintf("cd %s && sudo ls", d)`
is refused. `fmt.tprintf("rm -rf %s", "/")` is not, nor is `{"git", "reset", "--hard",
ref}`, since no single string holds the danger. A text that `nc.text` only puts into
such a command is not read either. The same goes for code that this parser cannot read,
and for `execve`, `posix_spawn` and `CreateProcessW`, whose arguments are not worked
out.

**A shell line is cut into its commands**, and a pattern reads one at a time from its
first word. `rg -n sudo src` passes and `cd x && sudo ls` does not. What stands in
`$(...)`, in a subshell, after `then`, or in a string given to `sh -c` or `ssh` inside a
line is not looked into, as in Lisp.

**The settings are read at each call**, and the rules made again when they changed.

**The stricter modes** are `strict.odin`, and Lisp has none. `commands` asks before every
command, `changes` before every `nc.write_file` and `nc.edit` too. All that one call does
is one question. A line passes unasked when it is one plain command that only reads
(`only_reads`), or was allowed for the session: by its first word and subcommand, by the
whole line where a shell would part it or fill something in, and for a file by the real
path of its folder. A command that starts another, `env` or `timeout`, or that has an
option before its subcommand is remembered whole. The rules go first and ask each time.

Code asks as a whole when it does not show what it runs: a command made as the code
runs, `core:os` but for a program whose words are there, any package that reaches the
system, a foreign procedure, and a procedure kept from an earlier call, whose body is
not at hand. A kept one that is handed on and not called is not seen. A fork counts to
its session, for the mode and for what is allowed. Both are in memory alone.

### Differences

- **Patterns are those of `core:text/regex`**: no lookahead, no lookbehind, no back
  references, and `\w`, `\d` and `\s` know ASCII only. `^` is where a command begins,
  for which Lisp patterns write `(?<![^\n])`. One that cannot be read is skipped with a
  standing warning.
- **A pattern never reaches over a line or into the next command.** An allow pattern for
  `curl ... | sh` has to cover the whole of the download command.
- **A changed setting holds from the next call on.** In Lisp the cell is restarted.
- **A question left unanswered and one that nobody could answer** are told apart by the
  time that passed, since `nc.ask` gives the same empty answer for both. A question goes
  to the terminal and the full screen too, not only to the web page. `ask_seconds` holds
  from 5 to 3600.
- **`/guard`** lists the rules, what was skipped and whether it asks. Lisp has no
  command.
- **An ungated rule reads the arguments of every tool**, not of eval alone: what was a
  call inside eval in Lisp may be a tool here. The built-in command rules read eval
  only.
- **`os.process_exec` has no shell**, so `;` in its words parts nothing. Where its words
  are `sh -c SCRIPT` or `cmd /c WORDS`, the script is read as a shell line. In Lisp a
  program given as one string went through a shell by itself.
- **A command that shows is read as one even beside another that does not.** In Lisp the
  list `("rm" "-rf" "/")` then fell apart into three harmless strings.
- **Refused here and not in Lisp**: a top-level folder with a slash at its end, `rm -rf
  /usr/`.
- **Passes here and not in Lisp**: a later line of a quoted text, such as a commit
  message with a line that begins with `reboot`; `systemctl reboot` as an argument; a
  download and an `sh` that are two calls.
- **There are no rules for the commands of Windows** (`del`, `format`), as in Lisp.
  `nc.sh` runs a POSIX shell there too.

## inspect

`cells/inspect` is not in the Lisp. `/inspect` begins a session apart, which reads one
change and reports what is wrong with it. Its model has one tool, `inspect`, whose
`action` is `diff`, `read`, `search` or `report`.

**A reader only reads.** `on_call` refuses it, and any fork of it, every call but its own
tool's, since the change may be a stranger's and nobody looks on. The tool answers in no
other session. `read` and `search` go by the real path: nothing outside the repository,
nothing in `.git` and nothing that git ignores. For a branch or a commit they read the
files as they are there, and not those on the disk.

**git writes nothing and runs nothing of the config's** (`git.odin`): no external
difference, text conversion, pager, hook or file monitor, and the index is left as it is.
New files that git was not told of are part of what is not committed.

**The task** has the difference behind a fence, with a number drawn after it was written.
Past 60 KB the rest of the files are named, and the reader asks for each. Over 200 files
or 400 KB nothing is begun, and the person is told to name a part.

**A run is one per repository.** The cell's thread looks at it each second for the row,
the time and the end. Past `seconds` the tool answers nothing but a report, and once that
long again went by, at most a minute, the turn is stopped. What was found is kept until
the next is told, in memory: a restart forgets it.

**`after_turns`** keeps a digest of the repository from the start of a turn, and compares
it at the end. What an earlier turn did and nobody read, because another came at once, is
read with the next. The result is a notice and never a prompt. A cell's notice goes to
every screen, so it names the repository.

There is no setting for the effort: a cell cannot say one for a session that it begins.

## mcp

`cells/mcp` uses the tools of MCP servers: programs, spoken to over their input and
output, and addresses, over streamable HTTP. A cell's tools are fixed by its
`cell.json`, so one tool, `mcp`, calls any of theirs. The system prompt names the
servers and their tools in at most 2400 bytes and says nothing of how they stand, so it
stays the same from turn to turn. The action `list` gives schemas and a server's own
instructions. `/mcp` tells how all stand.

**A server is started when it is needed.** The tools it listed last are kept in the
cell's data folder. While its entry reaches the same place, the next start shows those
and starts nothing. `"lazy": false` starts it at once. The config is read again at every
call and every `/mcp`; a server whose entry did not change goes on.

**Every wait has an end, and none costs the connection.** Calls run side by side over
one connection and find their answers by id. A late one is cancelled and its answer let
go. When a program ends, the error has the last it said on the side and names the log.
The next call starts it once more. A call that was lost under way is never repeated, as
it may have run; only an expired HTTP session, where nothing ran, is. A program is asked
to go by the end of its input, then by a signal, then ended with all it started: a
process group on Linux, a job on Windows.

**Nothing of a person's call holds the cell.** The host may park a calling thread for
good, so a thread of the cell's own does the work and takes the lock. Each HTTP request
has a thread too, since `nc.http` ends only with an answer or a silence.

**Signing in is OAuth 2.1 as MCP has it**, ported from pi by way of the Lisp. A 401 is
followed to who signs in, `/mcp login NAME` opens a browser or takes the address one
landed on, and tokens are renewed ahead of their end and after a 401. They are in
`odin/data/mcp/oauth.json`, for the account alone, and in no message. A code or a secret
goes only to https or this machine. A program that signs in by itself, such as
`mcp-remote`, prints an address and answers nothing: a call says so after two seconds
rather than wait, and `/mcp login` works there as well.

**An entry comes from the config, from `/mcp add` or from a project** (`sources.odin`),
and one of an earlier place hides those of its name. What is added is in
`odin/data/mcp/servers.json`, with the names of variables and never a value. The
`.mcp.json` of a project is read as the session's folder asks, 20 servers and 256 KB at
most. What a person says to one is kept by a digest of the folder and the entry, so
another text or another folder is asked about anew; one that was changed since it was
shown is shown first. Until then nothing in it is filled in. Its programs run in the
folder, go on while the cell does, and are named to the sessions there alone. In such an
entry `${VAR}` works in the command and the address too, and `${file:...}` in none.

A server that asks the person something, an elicitation, is told that they declined.

It was run against stand-ins only. On Windows it compiles and was not run here.

### Differences

- **One tool instead of a function each.** Lisp made `NAME-TOOL` functions with keywords
  for a server's tools. Here arguments are the object the schema asks for.
- **The settings are at `cells.mcp`**, not at `mcp`. `import` does not bring them.
- **`/mcp on` and `off` are kept in the data folder**, since a cell cannot write the
  config. They go before `"enabled"` there.
- **No log view and no catalog** of known servers.
- **A project's `.mcp.json`** is not read by the Lisp. The old SSE transport is refused.
- **An event stream must end with its answer.** The host hands over whole answers only,
  so a server that keeps the stream open after it runs into the timeout. Neither is a
  stream for a server's own messages opened, so a change of tools is heard of over HTTP
  only along with an answer. `/mcp restart` asks anew.
- **A line may have 16 MB**, not 1. A server may have 256 tools, on 16 pages.
- **On Windows a program gets more variables by default**, those most need there. A
  `.cmd` such as `npx` goes through `cmd.exe`, and an argument with `"` or `%`, or one
  that ends in `\`, is refused for it. There is no signal that asks a program to go, so
  after the end of its input it is ended.
- **Restarting during a sign-in of a program** starts the sign-in anew.

## prs

`cells/prs` watches GitHub repositories. Each new head of somebody else's pull request
that is not a draft gets one turn in a session of its own, which posts one review with a
rank, p0 to p3, and sets the label `review:pN`. The model has one tool, `prs`, whose
`action` is `queue`, `show`, `rank` or `prep`. The operator has `/prs`, `/prs poll` and
`/prs prep N`, and `/prs N`, `take`, `answer` and `green` for one at a time.

**It speaks to GitHub's REST API itself**, as the Lisp cell does, with a token that the
config names by a file or a variable. `gh` is not run. `git` is, by `prep` and `green`. With
no repository in `repos`, the default, and no token, nothing is asked and nothing is
posted. Naming a repository there is what allows reviews: there is no second question.

**A head has at most one turn.** `admissions.json` in the cell's data says which head
each pull request was last given a turn for, and in which session. It is on disk before
the prompt is sent, so a crash in between costs the turn and never doubles it. While the
file cannot be read, nothing is watched. A head that is ranked already is known by the
line that ends each review, `<!-- nodecode-prs sha=... rank=... -->`, the Lisp cell's
own. A list that did not move is answered with 304.

**The budget** is `session_prompt`'s: past `turn_minutes` calls are refused. A minute
later the turn is stopped. `concurrent` turns run at once, and `on_turn` hears that a
place is free, which the next poll fills.

**A pull request's session only judges.** What it reads was written by strangers, so
`on_call` refuses it every call but `prs` with `show`, `queue` and `rank`, and those
go to its own pull request alone. The text stands between two lines with a number drawn
after it was written, and the prompt says that nothing there is an instruction. `rank`
checks everything before it writes: the head, the state, the reason to close and what is
cited for it. Then the review is posted, with the event COMMENT, and the label is set.

**`prep`** fetches into a clone under the cell's data, `clones/OWNER/NAME`, whose push
address goes nowhere, rebases onto the base and runs `checks`. It runs on a thread of
its own, one at a time, since checks may outlast a command and a tool. The programs run
in a process group, on Windows a job object, that ends whole with its time or the cell.
They do not find the token in their environment.

**One at a time** (`here.odin`, `read.odin`) is for the session's own folder. Its
remote `origin` names the repository, if it is on the host that `api` speaks for, and it
goes before one that is watched wherever none is given. Only `rank` and `prep`, which
write or run a stranger's code, want a name where another than the folder's is watched.
Looking at the checkout does not write its index. `/prs N` and `show` read an issue or a
pull request there without a token, and at most 100 comments, the newest first. What the
model gets is without control characters, behind the same fence, and says what was left
out. `show` with `file` has one file's diff. `/prs answer` asks the GraphQL API, as REST
does not say which threads are resolved, and leaves out a thread that ends with one's own
word. All requests of a command are to be done within its 30 seconds.

**`/prs green`** (`green.odin`) waits on the cell's own thread: it asks GitHub every 30
seconds, after ten minutes every minute, and no model works meanwhile. Checks may take 2
minutes to begin and an hour to end; once one failed, the rest is waited for 5 minutes.
Then the session gets one prompt with the last 60 lines of at most three jobs' logs,
behind the fence. GitHub redirects to another host for them, to which `nc.http` does not
take the token. When the turn is over the cell pushes what it committed, `HEAD` to the
same branch and never by force, with the person's own sign-in. Before that, and at each
look, the branch on `origin` must be where it was left. Checks that were cancelled or
never had a runner are named, not worked on. `green.json` keeps which sessions had one:
after a restart it does not go on by itself, and a row says so.

### Differences

- **`/prs N`, `take`, `answer`, `green` and `show` with `file`** are not in the Lisp.
- **Nothing merges.** Lisp has `(prs:merge N)` for the operator, and `merge_method`.
- **A pull request's session reads and ranks its own pull request only**, at the head it
  was shown, and once. In Lisp it may name any that the token reaches.
- **A rank counts when its review is by the token's login, or by an owner, member or
  collaborator.** In Lisp anybody's does, so a stranger can keep a head from being read.
- **The prompt marks the text as others' words.** Lisp relies on the refusals alone.
- **A pull request that cannot be read holds up no other.** In Lisp the poll of that
  repository ends there.
- **A place in use is freed only by the turn's end**; the head waits while somebody
  talks in its session. In Lisp the prompt is queued behind.
- **The budget holds for the watch's turns.** In Lisp it holds for the operator's in
  such a session too.
- **Turning the cell off, or on again, stops the turns that rank**, and their heads are
  not given another. While it is off nothing holds those sessions back, as in Lisp.
- **`prep` past nine minutes** is answered with "still being checked", and asked again
  for its end. `/prs prep N` tells by a notice, and `/prs prep` shows the report.
- **A label that cannot be set does not fail the rank**: the answer says that the review
  stands.
- **`show` has 20,000 bytes of the diff**, since a tool's answer is cut at 32,000. The
  watch's prompt has 40,000, as in Lisp.
- **The session's folder is the cell's data**, not the clone, so that no file of a pull
  request is read as instructions for it. It is named `s-...`, not `prs-REPO-N`.
- **`api` and `clones_from`** are settings, for a GitHub of one's own.
- **The settings are read at each poll.** In Lisp the cell is restarted.
- **The watch lives as long as nodecode does.** Run it as the background service; in
  Lisp the cell keeps the process up.
- **There is no panel** with a button to poll.

## qa

One page of anonymous counts a week, sent only when the operator sets `cells.qa.share`
to `weekly`. It comes as `never`. The whole of a page is `cells/qa/report.schema.json`,
and `/qa show` prints the next one.

**Nothing is counted before the choice.** `share` is read within five seconds of a
change. From then on each turn that `on_turn` tells of adds a line of numbers and
names to `turns.jsonl`; a turn that began earlier is left out. Set back to `never`, the
counts are deleted. `NODECODE_QA=0` goes before the setting: nothing is counted or sent,
by hand neither.

**What is shown is what goes.** A page is written from the counts alone and ends when
the last thing in it did, so the same counts give the same bytes. On a 2xx the lines in
it are dropped and a new nonce is made. A page that was refused stays, with its nonce,
and is tried again after an hour. A week with nothing in it sends nothing.

**Names are looked at.** A model writes a tool's name as it likes, and a local model may
be named by its file, so what is no plain name goes as `other`.

`report_issue` is the agent's tool. Its notes stay in `notes.json`, the 200 newest; the
page has their tool and symptom as a count. `/qa push` alone sends their text.

### Differences

- **`retries`, `fallbacks`, `ttft_ms` and `crashes` are not in the page**, since a cell
  here is not told of them. The Lisp schema requires all but `ttft_ms`; the one here
  does not. A collector that insists on them refuses the page, and `/qa` says so.
- **Every failed turn is of the class `unknown`.** Here a failure has a sentence and no
  class, and the sentence must not leave.
- **`version` is all that `--version` prints**, `nodecode-odin LABEL`, so that the two
  builds are told apart.
- **A call's duration is what the log has between its request or the call before it and
  its result**, hooks included.
- **Turns that nobody heard end are not in it**: one that ended with the process, and
  those of a time when the cell was off.
- **The collector is `https://nodecode.ai`** unless `cells.qa.url` says otherwise. It
  does not follow `NODECODE_BASE_URL`.
- **Nothing asks for the choice**, and a change needs no restart.
- **The cell is off until it is turned on**, and with it `report_issue`.
- It was run against a stand-in only, never the real collector.

## team

`cells/team` has several identical sessions work on one task at the same time from one
folder, whose files are the whole protocol (team@N, arXiv 2609.21032). They send each
other nothing, and nobody has a role. The operator gives a session's standing team a
task with `/team TASK`. The agent opens teams with the tool `team`, and with a scorer if
it has one. How that is done is in the skill `team-work`, which is the cell's.

**A node is a session of its own**, begun with `nc.session_begin(apart = true)` in the
team's folder, with the provider and model of the session that asked. It begins empty
and what it defines stays its own. It is known by the mark in front of each of its
prompts, `[team-SESSION-node-K]`, where K counts on over all the teams of one session.

**The folder** is laid out as in Lisp: `TASK.md`, `LOG`, `DISCONFIRMED`, `ADOPTED`,
`best/`, `best.lock` and `./log`, and in a team with a scorer also `score`, `verify`,
`SCORES`, `slots/` and `SOLVED`. `./log` and `./verify` are shell scripts that write
under `flock`. `team.json` says which sessions there are, what each has spent and which
turns it was given. The cell writes it whole after each change and reads it when it
starts; `teams.json` in its data folder names the folders. Turns that ended meanwhile
are then counted from `nc.turn_about`, and those that were cut off go on.

**The budget.** Before each call of a node, `on_call` adds what its ended turns have
spent to the rounds of the one that runs: input that no cache held, and output. Once the
tokens or the team's seconds are gone the call is refused, so that the node answers and
ends. A turn that has five calls refused is stopped, and so is one that still runs a
minute after the time is over. The node reads what is left as a turn begins, and in each
round once a fifth or less is left.

**The end.** A thread looks at the teams every two seconds and whenever a node's turn
ends. In a team with a scorer, a node that rests with over a twentieth of its budget
left is prompted again, three times at most. When all rest, when there is a `SOLVED`, or
when the time is over, the highest score in `SCORES` is run through `./verify` once
more, and whoever opened the team is told the result as a prompt.

**The standing team** has no scorer. Each `/team TASK` goes to the same nodes, cuts into
what they do, and starts the seconds anew; the tokens are for good. A node whose tokens
are spent is not prompted again, and a new one takes its place.

### Differences

- **Teams do not work on Windows**, and the cell says so when one is asked for, before
  anything is made. The scripts need `flock`, which the shell of Git for Windows does
  not have. On Linux it looks for `flock` and `timeout` first.
- **`open` watches by itself.** The agent ends its turn and is told the best in the next
  one, where Lisp asks for a call of `team:watch`. `watch` is there for a team that
  nobody watches any more, such as the standing one or one that was stopped. `stop` ends
  the watch too, so that no node is prompted again after it.
- **Nodes have ids like any session**, and are not drawn under the session they belong
  to. `/team` says which session is which node.
- **A node is pinned to the model** that its opener had at that moment. How hard the
  opener thinks is not passed on.
- **While the cell is off, nothing holds a node to its budget.** Its turns go on.
- **`best` has ten minutes** for up to five runs of the scorer. The result that is told
  by itself has an hour for each run, as in Lisp, and one team is confirmed after
  another.
- **A team is opened only in a folder that is empty or not there**, so that no file is
  written over. Lisp takes any that holds no team.
- **A node cannot watch or stop a team** either.
- **`stop` also ends what waits in a node.** In Lisp a task that was cut in then still
  runs.
- **`/team` has no dialog.** It also lists the last teams that the agent opened.
- `team.sexp` is `team.json`, and the folders are under `~/.nodecode/odin/data/team`.
- `./log` makes one line of a text with several.

## websearch

`cells/websearch` gives the model `web_search` and `web_fetch`; `/websearch` tells the
operator who is asked. In Lisp both were functions called through eval.

**A search asks who has a key, else three without one.** Brave, Exa, Tavily or DeepSeek
answers alone, the configured one first, and the next one when it fails or finds
nothing. After them DuckDuckGo, Firecrawl and Exa's keyless server are asked one after
the other and merged: a page goes first that more of them name, then the one with the
best place. arXiv answers only when it is named. Who failed is a `[note]` over the
results. Only when nobody answered is it an error.

**A page is read here first**, and what cannot be read goes to Firecrawl, then Exa. A
note names who read it, since that service then knows the address. A 404 goes no
further. `html.odin` turns HTML into text in linear passes: silent parts go, `<main>`,
`<article>` or `<body>` stays, absolute links stay as `text (url)`. A PDF goes through
`pdftotext`, or `python3` with pypdf, and the note says when there is neither.

**Text is kept an hour**, 64 pages of it, in memory. A cut answer ends with the exact
call that reads on, and that asks the network for nothing.

**What it refuses.** Only http and https are read, and nodecode follows no redirect to
another scheme, nor from https to http. As in Lisp, addresses of this machine and of the
local network are read here. The tools tell the model that what a page says is no
instruction; Lisp does not say so. Every key is cut out of whatever a call answers.

Settings are under `cells.websearch`. The addresses of the services are settings too,
which is how the tests stand in for them.

### Differences

- **Settings are flat.** `providers.brave.api_key` is `brave_key_file` or
  `brave_key_env`, `fetch.reader` is `reader`, and so on. No key stands in the config.
  `BRAVE_API_KEY`, `EXA_API_KEY`, `TAVILY_API_KEY` and `FIRECRAWL_API_KEY` are read by
  themselves; a key for DeepSeek must be named, since the usual variable is the models'.
- **A configured provider without its key** is a note on each search and a line in
  `/websearch`. In Lisp the cell does not start.
- **No other cell can read a search key**, so there is no `provider-key`.
- **A page is downloaded whole, then cut** at `max_bytes`. Over 64 MB it is not read
  here. There is no limit on the whole time, only 30 seconds of silence; stopping the
  turn ends it.
- **A PDF is converted whole**, up to those 64 MB, where Lisp cuts at 32.
- **Text from Jina is not cut** at `max_bytes`.
- **A page in a character set other than UTF-8, Latin-1 or Windows-1252** goes to the
  services, with a note.
- **All of HTML's named characters are read**; Lisp knows twenty.
- **Transcripts name the tool**; there is no receipt with the address or query.
- **An address of this machine or its network stays here**: `web_fetch` reads it, but
  does not pass it on to Firecrawl, Exa or Jina when it cannot, as Lisp does.
  `share_local` allows it. It goes by the name alone; a public name that leads to a
  private address is not noticed.
