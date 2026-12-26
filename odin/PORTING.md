# Porting notes: Common Lisp to Odin

The Lisp under `../src` (0.1.23) is the behavioral reference.

## Status

| Stage | What | State |
| --- | --- | --- |
| 1 | Config, JSON, HTTP and TLS, the `anthropic` and `openai-completions` dialects, retries, the turn loop, eval with a kept layer, the line shell | Done |
| 2 | Sessions that outlive the process: the event log, resume, undo with files, the turn tree, forks; context eviction and recall | Done |
| 3 | The gateway and its clients: serve, attach, RPC, MCP, ACP; background work and wakes | Done |
| 4 | The other two dialects (`openai-responses`, `google`), the models.dev catalog, failover, the loop guard, images, account login; the agent's edits of its own context | Done |
| 5 | The full-screen TUI; `/export`, titles by the auxiliary model | Done |
| 6 | Cells and their hub, questions to the person, generations and rollback, memory and skills, subagents | Done |
| 7 | Profiles, `gateway on` with its systemd service, import from other agents, the web page and remote access, updates and the installer for Linux, typed cells and the start of a port of the Lisp ones, chat channels, Windows. There will be no macOS | Done |

## Map

| Lisp | Odin |
| --- | --- |
| `lib/json.lisp` | `src/wire` |
| `lib/paths.lisp`, `lib/config.lisp`, the credential chain of `engine/provider.lisp`, the instruction files of `engine/context.lisp` | `src/home`; the last are `rules.odin` |
| `lib/dial.lisp`, `lib/openssl.lisp`, dexador | `src/http`, over `core:crypto/tls`: no OpenSSL |
| the command half of `engine/shell.lisp` | `src/programs` |
| `engine/provider.lisp`, `engine/providers/*.lisp`, `engine/loop-guard.lisp`, `engine/turn.lisp` | `src/engine` |
| the models.dev catalog, effort ladders and failover settings of `engine/provider.lisp` | `src/home/catalog.odin`, `src/home/provider.odin` |
| the model picker's half of the gateway | `src/gateway/models.odin` |
| the sign-in half of `tui/account-login.lisp` | `src/app/login.odin`, `src/home/save.odin` |
| `engine/exec.lisp`, `organism/scribe.lisp`, `organism/provisional.lisp` | `src/organism`, `sdk/nc` |
| `store/store.lisp`, `store/events.lisp` | `src/store` |
| `session/checkpoint.lisp`, `session/lifecycle.lisp`, `session/recall.lisp`, `store/state.lisp`, `store/sessions.lisp` | `src/history` |
| `session/snapshot.lisp` | `src/snapshot` |
| the eviction half of `engine/context.lisp` | `src/engine/window.odin` |
| `gateway/gateway.lisp`, `gateway/protocol.lisp` and what admits turns | `src/gateway` |
| `cli/rpc.lisp`, `cli/mcp.lisp`, `cli/acp.lisp` | `src/client` |
| `cli/entry.lisp` | `src/app` |
| the shell's half of `src/tui`, themes included | `src/tui`; `/execs` over `src/organism/execs.odin` |
| `organism/cells.lisp`, `organism/made-cells.lisp`, `organism/generation.lisp` | `src/organism/cells.odin`, `cell_files.odin`, `generations.odin` |
| `lib/contract.lisp` and `define-section`, for cells | `src/organism/declared.odin`; read from Lisp in `src/port` |
| the hub | `src/hub`, `src/organism/install.odin` |
| `organism/knowledge.lisp` | `src/knowledge`, `src/organism/kept.odin` |
| `gateway/questions.lisp`, notices and rows | `src/gateway/board.odin` |
| `gateway/notify.lisp` | `src/gateway/notify.odin` |
| `organism/fork.lisp` | `src/gateway/fork.odin` |
| `organism/profile.lisp` | `src/profiles`, `src/home/profile.odin` |
| `gateway/background.lisp` | `src/service`: systemd only |
| `src/organism/update.lisp` | `src/release` |
| `tools/install`, `tools/release` | `release/install.sh`, `release/install.ps1`, `release/pack.sh`, `release/publish.sh` |
| `src/import` | `src/adopt`; `src/history/adopt.odin` stores a conversation |
| the web page | `src/web`: a page of its own, not the Lisp build's |
| `rooms/nodecode-link` of the cells' repository | `src/link` |
| the Telegram, Discord and Slack cells of the cells' repository | `cells/`, over `src/channel` and `src/gateway/channels.odin` |
| git, for the folders nodecode commits in | `src/git` |
| `/export` and the titles | `src/gateway/export.odin`, `src/gateway/naming.odin` |

## Eval

SBCL evaluates forms in its own image. Odin has no eval, so one evaluation is:

1. The call's `define` is split into declarations. They are laid over the kept
   ones, and all of it is compiled with the call's `run` as one shared library.
2. A child process loads the library first. A package variable's initializer runs
   while loading, and a crash there would leave the dynamic loader locked.
3. The library is loaded into this process and `run` is called on a thread of
   its own.
4. If it returns, the definitions are written to `~/.nodecode/odin/layer/`,
   committed, and the library becomes the live layer.

Compiling everything together is what makes a redefinition reach its callers. A
small evaluation takes about 0.3 s, nearly all of it the compiler.

**What a failure does.** A panic, a failed bounds check, a nil pointer, runaway
recursion and a stopped evaluation all end that evaluation only. Its thread is
parked, not unwound, and nothing is kept. On Linux each thread has a 64 MB guard
region under its stack, because a frame larger than the usual one-page guard steps
over it into the next thread's stack. Windows touches a large frame page by page.

**What it does not wait for.** `yield_time_ms` counts from the call on, the compiler
and the wait for another evaluation's included; code that was given a second or more
has at least one. A stop ends the compiler too. A command has no input, and with
`seconds` it is killed after so many, which is exit 124. `nc.read_file`, `nc.write_file`,
`nc.edit` and `nc.look` refuse a pipe, a socket and a device: a thread that reads one may
never come back, and a file written would take its place. `/dev/null`, and `nul` on
Windows, has nothing and takes everything. Code that opens such a thing by itself is
not kept from it.

**An edit that nearly fits** (`src/organism/near.odin`). `nc.edit` wants its old text
exactly once. Where it is there but for the file's line endings, for one indentation that
the whole block has more or less, or for blanks at line ends, and in one place only, the
edit is made with the new text shifted likewise, and the output says so in a line. Another
word, sign or inner blank never passes, and a file with mixed line endings, or one that is
no UTF-8, is only matched exactly. An edit that misses is answered with the lines where the
old text stands several times, or with the nearest place, twelve lines at most.

**A file that changed meanwhile** (`src/organism/seen.odin`). The seat remembers, in
memory, what the last 500 files held as `nc.read_file` read them or `nc.write_file` and
`nc.edit` left them. `nc.write_file` does not replace one that holds something else by
then: it fails with the difference, 40 lines at most, and a second try goes through. A file
the session never saw is written as ever, and undo, redo and a move in the tree empty the
memory. Over 256 KB the difference is not told, over 16 MB nothing is remembered. What a
shell command read does not count as seen.

**What is too long** (`src/organism/kept_output.odin`). The model reads 32,000 bytes of
an output, three quarters from its head. The whole of a longer one is written to
`~/.nodecode/odin/outputs/SESSION/EVAL-N.txt`, which only the account can read, and the
mark at the cut names the file. A command that prints over 1 MB goes on: `nc.sh` gives
back 256 KB from either end and the command's own exit, and the rest is in such a file.
At 16 MB it is stopped. What `nc.print` is given past 1 MB unread is dropped, with a line
that says so. The files go after seven days, the oldest sooner while they are more than
200 MB. `--ephemeral` writes none.

**What only a terminal understands** is left out of what the model reads, ahead of the
measuring: escape sequences and control bytes, the earlier states of a line that was
written over (`\r`), and the repeats of a line that comes four times or more in a row, which
are counted. The string that `nc.sh` returns and the kept file have every byte, but for
[secrets](#turns-that-hold) in what is over 1 MB.

**What it cannot undo.** Evaluated code shares the process's memory. A write
through a bad pointer that lands somewhere valid is not noticed. A crash is
reported with advice to restart for that reason. SBCL had no such hazard in
ordinary code.

**The boundary.** `sdk/nc` is the only thing a module shares with the host. It
is C ABI with a version number, so a module built by another compiler release
still fits. `src/files` and `src/wire` are plain code that each side compiles for
itself.

## Sessions

The store, `~/.nodecode/odin/history.db`, is one SQLite table of events that
only grows. It is not the Lisp build's `history.db`, which is never opened.

Each turn names the one before it, and a session has one head. Everything a
session shows is read off the head's line of ancestors: its messages, what was
evicted, what `nc.state_set` kept. So undo, redo and `/tree` only move the head,
a fork is a session whose line starts in another one, and a crash needs no
repair: a call without a result reads as interrupted.

A message is written before anything acts on it, so nothing runs that the log
does not have. When the log cannot be written, the turn stops.

**Files.** The session's folder is copied into a git repository of nodecode's
own before and after each turn. Undo reverses the difference between the two,
file by file. A file that is not as the turn left it was changed by something
else, and stays as it is. What `.gitignore` leaves out is not copied, and is
never overwritten. A home folder, `/tmp` and the like are not copied at all.
`/tree N talk` moves the conversation and leaves the files. The log then knows which
turn the files are as of, and each turn which files it began on: undo leaves files
alone that are not as its turn left them, redo returns to those there were, and
`/tree N` goes from where the files are.

**The window.** Past 85% of the model's window the oldest finished turns leave
the requests, down to 50%, then the oldest rounds of the running turn. The
history itself is not edited: a floor moves, and a stub says how to read back
what is below it. The window's size is `context_window` in the config,
`NODECODE_CONTEXT_TOKENS`, or what a provider's refusal taught.

## The gateway

One process owns a home's log and runs its sessions. The shell, a piped prompt,
`rpc`, `mcp` and `acp` are clients of it. They speak the Lisp gateway's sync
protocol, a JSON object a line each way, over `~/.nodecode/odin/gateway.sock`.
Only the owner of the socket can open it, so it needs no token. No port is open
until somebody asks for the web page.

A client that finds nobody serving starts `serve --while-used`, a process of its
own that ends with its last client. The first client does not host it, since its
leaving would cut the others' turns off. It hands over its connection as the
standard input, so that nobody who comes and leaves before it ends the process.

**`run WORDS`** (`src/app/run.odin`) is a prompt from the command line, for
scripts too. The answer alone goes to stdout as it comes, and everything else to
stderr. What is piped in, 10 MB at most, follows the words after an empty line,
or is the prompt when there are none. `-m` and `-e` choose for its session and
touch no settings; `--session ID` goes on with one. It exits with 0 when the turn
completed, 1 when it failed, 2 on wrong use, 3 when a limit of `limits` or of the
provider was reached, 124 when `--seconds` were over and 130 on Ctrl-C; the last
two cancel the turn and wait 3 s at most for its end. A provider says only in its
own words that a quota is used up, so 3 goes by those (`is_limit`). `--json`
prints one object at the end, also when it failed: `session`, `turn`, `state`,
`answer`, `reason`, `usage` and `seconds`. A question gets no answer, unless a
shell open elsewhere gives one, and stderr says that it was asked.

**Messages** (`src/messages`): the names of what the gateway and its clients say to
each other are enums with their names on the wire: a client's commands (`Ask`), what
the gateway tells (`Told`), the pieces of an answer (`Piece`) and the facts of a
session (`Fact`). The gateway has a row for each command (`OBEYS`), and the client's
switches over the rest are exhaustive, so one that is forgotten on either side does
not compile. A test holds the names, and another those that the web page's script has.

**Commands** (`src/commands`): one table over an enum has every slash command and
every word of the command line: what it does, what it takes, its flags, its other
name and where its words can come from. The usage, the lists, completion and the
refusals are made from it. Who carries one out has a table of procedures over the
same names: `SLASHES` in the gateway, which also says what an owner may type in a
chat, `SCREEN` in the full screen, `SHELL` in the line shell and `WORDS` in the
launcher. So a new command is a name, a row, and a procedure where it is done; a name
that one of them misspells does not compile. What cells and files add comes at run time.

**Dialogs and settings are rows too.** What a dialog is and does stands in its row of
`DIALOGS` (`src/tui/dialogs.odin`), and what it leaves out is done as in every other. A kind
of setting has a row for what the arrows and Enter do to it (`SETTING_KINDS` in the shell)
and one for how the config has it (`SETTING_TYPES` in the gateway).

**Completion** (`src/app/complete.odin`): `completions bash|zsh|fish|powershell`
prints a script that asks `nodecode-odin __complete WORDS...` on Tab, the last
word being the one typed. It answers with a candidate a line, a tab and a few
words about it: commands and flags out of `src/commands`, profiles, models, efforts,
the 20 newest sessions and cells. It starts no process and uses no network, reads the
log without a file made or a lock waited for (`store.peek`), ends within 200 ms,
and has nothing to say on any trouble. The installers print the line to add and
touch nobody's shell files.

**A session** has a thread that runs its turns one after the other. Prompts that
come meanwhile wait in the log, so a restart keeps them. A steering prompt goes
ahead of them, and the turn that runs ends for it at its next round. When a
background evaluation ends and nothing else runs, a turn starts to tell the
model. A session nobody follows, with nothing to do, leaves memory after 30 s.

**Stopping.** On SIGTERM the running turns are cut and marked as released, and
the next organism takes them up. One that is killed leaves the same without the
mark, and a turn cut off that way is taken up three times at most. `serve` takes
up every unfinished session as it starts; one started by a client, only those
its clients open.

**The protocol's own additions** are `create_session`, `list_sessions`,
`preview_session`, `search_sessions`, `list_commands`, `list_kept`, `list_models`, `select_model`,
`previous_model`, `select_effort`, `list_cells`, `add_cell`, `organism`, `web`, `link`, `slash` and
`stop_beside`. `organism` takes a `line` such as
`cells clock off`. A `start_turn` may name a `provider`, `model` and `effort`
for that turn alone, and its `content` may hold images. A client that puts
questions to a person says so with `"answers": true` in
`set_session_subscriptions`. Only such a client is told of them, and while there
is none `nc.ask` returns at once with no answer.

## Cells

A cell is a folder under `~/.nodecode/odin/cells/` with an Odin package. It is compiled
to a library of its own, apart from the layer. `src/organism/cells.md` is the manual,
which the agent reads with `nc.help("cells")`.

Turning a cell on again builds its files as they are now. While they do not
build, the one that ran goes on. The cells and definitions built on it are built
again after it, since a library holds what it imports.

**A cell is its procedures** (`src/organism/typed.odin`). An attribute above one says what
it is for: `command`, `tool`, `on`, `every`; its parameters are what a person types and
what the model fills in; its comment is what both read, with a line for each parameter
that needs one and for each example. `Settings` is a struct with tags. From that alone
come the words of a command, its usage and what a client completes, the schema of a tool,
the check of a call and the sentence that refuses it. The compiler reads it: `odin doc
-doc-format -custom-attribute:...` writes all it knows of the package, type-checked, and
`core:odin/doc-format` is read into the same description that a `cell.json` gives. What it
wrote is kept by the digest of the cell's files, so a start runs no compiler. Everything
that was read is checked: an unknown attribute, event, tag or parameter in a comment, a
type that has no words, a private procedure and two with one name stop the build with the
place in the file.

A call's values are read by type, in one procedure for a command, a tool and the
settings (`wire.read`). The declarations are a part of JSON Schema, checked before the
cell's code runs. A secret is named in the config by a file or a variable, and no other
cell or definition can read it.

**The glue is written anew at each build** and is no part of the cell. `sdk/cell`
(`nodecode:cell`) holds what the parts are given and answer with, and runs the jobs: they
take turns on one thread, and end with the cell. A tool with actions is one tool to the
model, with all their fields and, at each, which actions it is for; what a call says is
checked against the fields of its action alone. A cell is not turned on while
`unimplemented()` stands in one of its procedures.

**A command may lead on.** It answers with a text, or with a turn to begin and the facts
the model is told ahead of it, which nodecode hides secrets in and frames, or with a
session to go to. `/retry` of such a turn asks the cell again.

**Cells and the program share packages**: `nodecode:git`, `programs`, `files`, `sys` and
`wire` are those of `src`. Each knows nothing of who calls it. `nodecode:chat` is for
cells alone: what a chat's cell does whatever the chat, which is to try again, to wait
and to send what is due.

**`/worktree` and `/errand` are the program's**, not cells. A cell's command is given up
on after 30 s, where git may take minutes to make a worktree, and a half-made one has to
go again. An errand is told of its end, and goes on after a restart, with nobody asking.

**A cell with a `cell.json` is of the older form and works as ever.** There the file lists
the parts, each has one procedure whose name follows from the list, and its types are in
a generated package, `declared:NAME`. A part without its procedure, a procedure of such a
name that is not listed, and one of another form stop the build. In a cell made here
nodecode writes the missing ones itself.

**`examples` say what a cell is to answer**, and are tried each time it is turned on by hand or
installed, before it takes the place of the one that runs; not when nodecode starts. They
run against a second copy of the library, with an empty data folder and no session, and the
parts that have none are named. The settings are at their defaults then, but for one that is
required and for a cell with a `cell.json`, which has the operator's. A cell's code is still trusted: what an example does over
the network or to a file elsewhere is done. Cells are also built with the compiler's checks
for unused and hidden variables, and the procedures of `nc` that may say that something
failed have `@(require_results)`.

**`/cell WHAT` has a cell made that its operator agreed to.** It is a prompt to the model, and
marks the session: from then on `nc.cell_on` refuses a cell made here that nobody agreed
to. `nc.cell_agree` puts what the cell declares to the operator as a question. The words are
made from that alone, never by the model, so what is read is what is tried; what no
example shows is listed too. The words agreed to are kept in `odin/cells.agreed`, and a
cell that would now read otherwise is refused with the lines that differ, in every
session. It guards against a model that bends an example until its code passes, not against
code that means harm: that can write the file. What a person turns on by hand is not asked
about, and without anybody to answer nothing is agreed.

**A cell may work in sessions of its own.** `nc.session_begin` makes one, new or a fork of
another at some turn, and `nc.session_prompt` gives it a prompt with a limit on its time.
Such a prompt is recorded with the cell that gave it and is shown as that cell's.
`on_turn` hears how every turn ended, and `on_news` adds to what the model reads next.
Definitions of the layer cannot begin or prompt sessions, only cells.

**Some come with nodecode**: the channels, and the sixteen of [CELLS.md](CELLS.md). They
are in the program and are written to the home when they are turned on. One that
`starts_on` is on without that, for its one command, and is written and built when that is
first given: a start compiles nothing for who never does. An update renews
a copy that nobody edited. [PORTING-CELLS.md](PORTING-CELLS.md) says how each is unlike the
Lisp one.

**The start of a port.** `cells port FOLDER` reads a Lisp cell without running
it. Sections, contracts, tools, commands, help and constants become `cell.json`,
Odin and `SKILL.md`. Functions are not translated: `PORT.md` holds the source of
each, callees first, with what stands here for the Lisp helpers it calls and what
has no counterpart. The cell is off, and does not build until they are there. Of
the 752 published cells, as of cf1308b of `nodecode-ai/cells`, 743 can be begun
so. What is written holds 4172 settings, 2047 of the 2412 tools whole and 5405
constants, and about 70% of the lines are left. For the other 365 tools the parameters are worked
out as the Lisp runs, so `PORT.md` asks for them.

**The hub.** `add` reads the two indexes the Lisp build reads, shows what is
listed, and installs only the commit that was shown. An index with one entry out
of form is refused whole. What the cell says of itself must match the index. A folder
edited since it was installed is not replaced or removed.

**Generations.** After each change to the layer or a cell, the commit of each is
written to `generations/N.json`. `rollback N` puts those files back in new
commits, so the way forward stays too. A cell made since is turned off, not
deleted. Memories are left alone.

**A start that dies** within five seconds is counted. After two in a row the
next loads no definition and no cell, says so, and leaves the way to roll back.

## What is kept as text

A memory is a Markdown file under `~/.nodecode/odin/memory/`, a skill a folder
with a `SKILL.md` there or in a cell that is on. The system prompt holds an index
of both and of the definitions, the most used first, within
`index.hot_budget` characters. A session's index is set when it begins, so that
the provider's cache holds; what was forgotten since is taken out.

## Rules

A session runs under the home's `AGENTS.md`, then under the first of `AGENTS.md`,
`CLAUDE.md` and `.cursorrules` of each folder down to its own (`src/home/rules.odin`).
They are read when it begins, and stay as they were then.

- **`@path` as a word of its own takes that file in, in its place**, but not in code. It
  is relative to the file that names it. A file is taken once, 32 at most and five
  deep. A project's file takes in only what is in the repository, its links followed;
  what it may not take in stays the word it is, and a warning names it. Only the
  home's own may name `~/` and any other place. A path that is not there is no path.
- **`AGENTS.local.md` and `CLAUDE.local.md` follow the file they are named for**, and
  `.github/copilot-instructions.md` counts where the repository's top has none of the others.
- **`.cursor/rules/*.mdc` and `.claude/rules/*.md` are read whole if they always apply.** One
  for certain files, or with only a description, is a line that says when to read it.
- **64 KB is the most.** What comes after is left out, a file at a time, and named.

`/context` lists each file with about how many tokens it costs.

## Written commands

`src/gateway/written.odin`. A file `check-api.md` is `/check-api`, and one in a folder is
`/git:sync`. They come from the project's `.nodecode/commands`, its `.claude/commands` and
the home's `commands`, the first that has the name. They are read when the list is asked
for and when one is run, so nothing is watched and nothing goes stale. Every other command
goes before a file: the gateway marks such a file `hidden` in `list_commands`, and the
full screen, which has commands the gateway does not know, does so for those. `/help` tells
of them.

The log has the filled text as the turn's prompt, for that is what the model was sent, and
beside it `typed`, which every list, `/undo` and Up show. A `slash` that begins a turn
answers its `turn_id`, and the turn carries the command's id as one of `start_turn` does.
Nothing in a file is run, and `allowed-tools` and `model` are not read. A backslash among the
words is a letter, for it parts the folders of a path on Windows.

## Forks

`nc.fork` runs one to four copies of the session at once, a task each, and
returns their answers. Each is a session in the log, with an id that begins with
`s-fork-`, so it can be read and gone on with. A fork's definitions are its own
and go when it ends. It cannot change what is kept, nor fork. Past its
seconds its calls are refused so that it answers with what it has, and a minute
later it is stopped. If the process dies meanwhile, the forks end with the call
that waited for them.

While they work, each has a quiet row over the prompt with what its last step does and
for how long; a click opens it. The gateway sends a row again only when the step is
another one (`organism.rows`, where such a row has the session it `opens` and the
`seconds` it goes on for); the screen counts on by its own clock. The rows go with the
call. A fork that is open has its session's title in the first line, which leads back.

`fresh = true` begins them without the conversation, for a search that has no need
of it. `role = "NAME"` puts the text of that skill ahead of the task. The skill's
frontmatter may say `model: PROVIDER/MODEL` and `effort: LEVEL`; on another model than
the session's a fork begins fresh, since nothing of the conversation is in that one's
cache. A role that is not there, or a model that cannot be used, fails the call before
any fork begins. `scout` comes with nodecode, and a skill of your own by that name
stands in its place. The choices go behind the tasks as one JSON object with a mark no
task begins with, so a cell built before there were any forks as it did.

`apart = true` gives each a git worktree of its own, on no branch, with the files as they
are at the call, uncommitted ones too. Once all have ended, what each changed is applied
to the folder in the order of the tasks, whole or not at all (`git apply --check` first),
and the answer says under each text which it was. A patch that did not fit, and what a
fork that failed or ran out of time had changed, stays as a file under
`odin/worktrees/forks/` for a week. The index is not touched, and the changes are the
turn's, so `/undo` takes them back. The worktrees go when the call ends, a crash's at a
start when they are a week old. Such a fork is recorded with the session's own folder,
which it works in when a person goes on with it.

## Errands

`/errand TASK` has a task done in a session of its own while the one it was sent from
goes on, also in the middle of a turn: it is branched off at the last finished turn, on
the same model and in the same folder. It is a session like any other, called
`Errand: TASK`. It outlives a stop, and a person may open it, answer it and go on with
it. A row over the prompt leads to it. `/errand` lists those of the session,
`/errand stop N` ends one, three run at once, and one cannot send another.

What the sender knows of its errands is two events of its own, `session.errand_begun`
and `session.errand_ended`. The second has the outcome, the first 20 lines of the last
answer and the files whose changes the host saw; a client shows it as one line. The
model is told in one line of its next prompt, and nothing else of it is ever sent; no
turn begins for it. What an errand spends counts to the sender and its limit, by a
`payer` in the event that created it, and so does what its forks spend. An end that a stop
swallowed is told when the sender is opened again, and what was cut off goes on then.

Both work on the same files. `/undo` puts back what a turn's files were at its
beginning, so what an errand changed while a turn of the sender ran goes with that
turn, and the other way round. The first answer to `/errand` says so.

## Worktrees

`/worktree [BRANCH]` forks the session into a git worktree and goes on there, at rest
only. The folder is `~/.nodecode/odin/worktrees/REPO-BRANCH`; without a name the branch is
`nodecode/` and the session's title. It branches off HEAD. What is not committed comes
along by way of a tree, written through a copy of the index: the index, the stash and
the files that are left are only read, and staged or not is all one afterwards. Ignored
files stay behind and are named. What fails half way takes the folder and the branch away
again. The session stands in the same subfolder as before, and the model is told of the
move with the next prompt. The turns from before the fork worked in the other folder, so
undoing them moves no file in either.

`/worktree list` shows those made here for the repository, with what is not committed
and how many commits are on no other branch. `/worktree remove NAME` refuses one with
something uncommitted, commits on no branch or an open session, and deletes the branch only when no commit
goes with it. There is no force, and nothing goes by itself. Git runs in a person's
repository with no hooks and otherwise with that person's settings (`src/git`).

## Models

**Settings.** What the config says of a provider comes first, then the
models.dev catalog: the protocol, address, window, output limit, effort ladder
and whether a model sees images. The catalog is one download that both builds
share, in `~/.cache/nodecode/models.dev/`. It is fetched again behind the scenes
when it is an hour old, and is waited for only when a provider cannot be used
without it. Of its several hundred sellers the models of one are read when they are first
asked for.

**The choice.** A turn runs on what its prompt named, else on the session's
model, else on the default the session started with. A session's model is an
event that belongs to no turn, so undo leaves it alone and a fork inherits it.
`/models PROVIDER/MODEL` makes it the default as well; an editor's pick does not, nor
does the word `here` behind the name, which is Ctrl+T in the list. The choice names the
model it follows, so Alt+M (`previous_model`) goes back to that one with its effort, in
this session alone and after a restart too. From 20,000 tokens on it says how much the
next request reads anew, as a provider's cache is of no use to another model.

**Failover.** When a model fails for good in a way `failover.on` lists, the
turn goes on with the next of `failover.chain`. The next turn starts from the
session's model again, unless that model's limit is known to be reached still.

**Images** are kept once each under `~/.nodecode/odin/images/`, and the log
names them. The model sees what a person attached, and what `nc.look` showed it
until that turn ends.

**The agent's edits of its window.** `nc.window` lists the messages with what
each costs, and `nc.window_drop` takes some out, with a note in their place. A
call and its result leave together. The edit is an event of its turn: a restart
replays it, undo takes it back, and `nc.recall` still finds what left.

## Turns that hold

**A provider's limit is remembered** (`src/engine/held_limits.odin`), for each login and
model, in the process alone. When it ends is read from `retry-after`, from Anthropic's
`anthropic-ratelimit-…-reset`, or from `resets_at` or `resets_in_seconds` in the error. While
the chosen model is out a turn starts at the first of `failover.chain` that is not, and says so
once; picking a model with `/models` clears its mark. With `limits.wait_for_reset`, which is
off by default, a turn for which no model is left waits, by the clock on the wall: a day at
most, and three times at most. Forks, cells' turns, turns with a time of their own, and one
that a restart took up again do not wait. A prompt that is to steer goes with the first
request after the wait.

**The machine stays awake while a turn works** (`src/programs/awake.odin`). Five seconds after
the first turn began the gateway asks the system not to fall asleep by idleness, and five
seconds after the last ended it lets go. A turn that waits for the person's answer or for a
limit to end does not count. On Linux a child does it, `systemd-inhibit` around a `cat` that
reads a pipe of the gateway's, so that it is gone however the gateway ends; where that is not
there or fails, it is not tried again and nothing is said. On Windows it is a thread's
execution state. `general.stay_awake` turns it off.

**An answer that reaches the output limit goes on**, at most twice in a row. The harness
asks for the rest, or for less thinking where nothing else was written. What it asks is kept
with the answer it follows (`onward` in its event) and goes behind it in each request, so it
is no prompt: `/undo`, `/retry` and the title know only the person's. A call that was cut is
not run, and counts as one of the two. `turn.assistant_message_completed` then has
`goes-on`, by which `run`, `mcp`, a copy and `/annotate` take the parts for one answer.

**Secrets do not reach the model** (`src/organism/secrets.odin`). In every result a mark
such as `[secret OPENAI_API_KEY]` or `[secret: a private key]` takes the place of: the value
of a variable whose name has KEY, TOKEN, SECRET, PASSWORD, PASSWD or CREDENTIAL for a word;
the keys and tokens nodecode holds; and what has the form of one, such as `ghp_…`, a PEM
block or the password in an address. It is done before the text is cut to length, logged or
shown, and nothing puts the value back. The files that keep a long output go through it too,
as do the differences and places told with a write or an edit that did not happen, and what a
cell tells a session by itself. `nc.write_file` and `nc.edit` refuse a text with a
mark that was made, so that no mark replaces a real key. The person is told once in a
session. A value that is a path, a number, shorter than 8 bytes or a word such as `postgres`,
which stands in every other text, is left alone.
`general.hide_secrets` turns it off. It is no wall: pictures, encoded text, a value split
over lines, and the coding agents that do turns themselves get past it.

**The same call again and again.** A round is compared with the one before: its calls and
their results, without the number of an evaluation in the background. The third in a row
that is the same has a line behind its result that says so, and the sixth ends the turn as
failed, so `/retry` goes on. A round that took over five seconds, slept, asked the person or
heard something new counts as another. The coding agents that do the turns themselves have
loops of their own.

**`/evict results`** takes the text of old results out of what the model is sent, and
leaves every prompt, answer and call. It takes those over 4,000 bytes in turns that are
over, but for the last one unless there is no other. It is the edit that `nc.window_drop`
makes, with a note of its own: so the log has it, `/undo` takes it back, and
`nc.recall_entry` reads a result back.

## The full screen

`src/tui` is a client like the others, and asks the gateway for all it shows. One
thread owns the screen and the keyboard. The link's thread leaves what it hears
in a queue and wakes it.

It has a look of its own, drawn from what the program is: an organism of cells, in
generations. Other terminals were studied for ideas, none for its looks.

- The conversation flows from the top, under the masthead with the mark, the cells
  and the lineage (`shell.odin`). The prompt keeps its place at the bottom, so that
  nothing that comes and goes moves it.
- Over the prompt are what completes it, and the dock: the plan, the prompts that
  wait, what was told, and at last what goes on now.
  While there is work a cell divides there.
- Under the prompt one line says who answers, where, and how full the context is, as
  a row of cells: full (`■`), with room (`□`), and dots for those that never fill,
  as from 85% on the oldest part is put away. `/context` draws the same row larger,
  with a sign for each part, and is what a click on that row opens. Its three parts,
  the standing prompt, the tools and the history, are chosen there with the arrows or a
  click: each lists what it holds with about how many tokens, which can be searched, and
  each entry can be read whole, as the next request would carry it. Escape goes up a
  step. Nothing is taken out there; `/evict` does that. `/usage` sets amounts side by
  side so too. What has no room under the prompt goes, the least needed first. Each part
  does on a click what it is about.
- `/` and the menu begin with the few commands of every day (`everyday` in `GUIDE`), so that they
  do not overwhelm. The others come with the first letters typed, or with a word of what
  they do; found that way, Enter puts one in the prompt and does not run it. Models and
  themes come into the menu with the words too. `/help` has everything.
- `▌` stands before what the person says, typed or sent, and `›` before the row of a
  list that is stood on. The one other upright bar is the thumb of what scrolls. Code stands along a rail
  that names its language.
- One accent, for what is alive or can be acted on; the rest is shades of one ink.
- What the model does stands along a thin rail (`│`), whose colour says how it goes: a
  call, a file's change, a step of the plan. The first row says it with a sign too
  (`●` running, `✓` done, `✕` failed, `■` stopped).
- What opens over the conversation takes the prompt's place, raised, along its bar; a
  page has the whole screen. The title is first, the keys that act are last.
- In a list the chosen item is said whole, over as many rows as it takes up to four,
  and so is what went wrong. A search underlines what it found.
- No meaning is in a colour alone: a sign or a word goes with it.

The themes are the Lisp shell's, Tungstene first, and Limestone for a light terminal
(`themes.json`): the terminal's own ground chooses until `/themes` or the config does.
The tones that a theme does not name are solved from those it does.

What a call did is told by the host, not guessed from its code: each file read,
written or edited, with its diff, and each command, with its exit and time. The
steps are kept beside the call's result in the log, where a diff has 80 lines at
most. The model is not sent them. A search is a command like any other here, so it
has no row of its own. The Standard viewport folds a turn's steps to one line and
leaves the calls standing that changed files, and what goes on now, in the order it
came; it cuts what is long. Developer, which
Ctrl+O switches to, shows every step whole, the code of each call and the time of each
answer. A click turns one step the other way. On a card the output keeps the line that
says why the call failed, whatever else is cut, and a folded line of steps has it in
short: `▸ 6 steps · 1 failed: 5 is out of range`; a narrow one leaves it out. A copy leaves the edges out.

**What commands changed.** A formatter, a generator or `sed -i` makes no step. Once a
turn's end is told, the copies from before and after it are compared, and the files that
are not as a step left them stand in one line under the end: `3 more files changed during
this turn`. A click opens them, each with its difference as a step has it, under the words
"changed during this turn, not by an edit": the person or another session may have done
it. A step keeps for that what its file held before and after, as git names contents
(`was`, `left`). The log has them as `turn.files_changed`, and a client gets that behind
`turn.completed`, `turn.failed` or `turn.cancelled`, with `steps` like a call's; the model
is not sent it. 32 files are listed with 80 lines each, the rest counted; one that is no
text or over 1 MB has only its name. It may take 5 seconds, then there is no line. Without
copies there is none either.

A diff keeps the code's own colours, in the conversation and in `/review`. A line that
came or went has a faint ground from edge to edge, green or red, and the words that
changed in it a stronger one. The sign tells it too, so nothing hangs on colour. A new file has
no such ground, as every line of it would. Where unchanged lines are left out, their
number stands.

It is stacked, or has two sides: what went at the left, what came for it at the right,
each with its own numbers. `general.diff_layout` is `auto` (two sides where each has 55
columns), `stacked` or `side_by_side` (from 30 columns each; under that it is stacked
all the same). `s` in `/review` switches and keeps the choice. The keys go from line to
line there as they are read, left before right, so either can be commented on. A
new file has one side only.

What a turn took is under its answer: the time, and the tokens in and out but for those
a cache had, which `turn.assistant_message_completed` tells of each answer as `tokens`.
A request that failed and is to be made again is counted down to over the prompt: its
`organism.note` has a `retry` with `why`, `wait_ms`, `count` and `of`. No row is left
of it; the turn's end says how often it was.

**The prompt.** A long paste, an image and a file picked behind `@` are chips: the
cursor passes one in one step, and Backspace or Ctrl+W takes it whole. A paste says how
long it is. A paste that is the path of an image, as a terminal writes a file dropped on
it, attaches the image; behind a command it stays a path. Ctrl+Z takes back the last
change, and Ctrl+Y puts back what was cut last, chips and all. A click puts the cursor
where it was, beside a chip and never in it. The list behind `/` says how what a command picks stands now, as the model.

**Sessions.** `list_sessions` gives each session a `state`: `working`, `asking`
while a question of its waits, else how its last turn ended: `done`, `stopped` or
`failed`. A turn that was cut off is `stopped`, and a session nothing was asked in
has none. `preview_session` tells of one: its last prompt, the reply or what went
wrong, and the files its turns changed. It reads the log and wakes no session. The
preview stands beside the list from 100 columns on. The list is read again every
two seconds while something in it is at work. What is typed there finds a session by
its name, its folder or what was said in it: once the typing rests, `search_sessions`
answers in which sessions a prompt or an answer has all the words, how many do, and the
newest of them around the first word. What code printed is not searched.
A session that was branched off has a `parent` in the list, one that a cell began a
`cell`, and forks and what a cell began for one task are `apart`. Those are folded
behind their session as `+3 forks`: Right shows them, up to 50, and Left folds them
again. A search finds them all the same. One whose session is not in the list, or is in
another folder, stands on its own.

**Pins and second tries.** `/pin`, or Alt+K in the list, has a session stand first
there; the log keeps it (`session.pinned`) and it does not count as use of the
session. `/retry`, or F5, asks again what the last turn failed at or was stopped in,
images and all, of the model chosen now; what that turn did stays. Shift+Tab goes
through the levels of thinking. A draft that Ctrl+C cleared is there again with Up,
but for its images. A draft stays with its session for as long as the shell runs, and
the list says `draft` of those that have one; only into a session that `/clear` or
`/fork` makes does it go along. What is submitted before that session is there is held
for it, and is the draft again if none is made.

**Beside the turn.** `/btw QUESTION` asks something without a turn for it, also while
one runs. The model gets what its next request would carry, so the provider reads it
from its cache, but for a round whose results are not all there; it is told to call
nothing, and a call is not carried out. The answer comes up in a dialog over the
transcript with the question at its head; Esc stops it or closes it, and nothing of it
is in the conversation. Its cost is a `side_call.usage` in the log, which `/usage` and
`limits` count. A session answers one at a time. On the wire it is a `slash` whose
result comes once the model has answered, or a `stop_beside`; a prompt on standard
input that begins with `/btw ` is answered so too, and a chat has no such command.

**Review.** `/review`, Alt+R or a click on what a turn says it changed opens a
sheet of the changes the host recorded, by file and in the order they were made:
those of the last turn that made any, or of the whole session, and what else changed
during those turns. It is not the files as they are now. A
comment on a line or a file goes to the composer when the sheet closes, with the
line's number and text. `/annotate` opens the last answer in the same sheet, a line
for each that was written but for fences and blank ones; a comment there quotes the
beginning of its line. Left and Right go to the answers before and after, one for each
prompt, and what was said of any of them is sent together, by the prompt it answered.
`/annotate PATH` opens a text file of the machine the terminal is on, by its path in the
session's folder: up to 1 MB and 20,000 lines of UTF-8. A character that would steer
the terminal shows as a mark (`␛`). The file is read once, and the prompt says so if it
changed by the time the comments are sent.

**What git has.** `/review` has a third scope behind the session's two: *Uncommitted*, the
files against the last commit, with those git does not know yet as new. `/review .`
opens there, `/review BRANCH` compares the files with where the two part (a branch goes
before a commit of that name, and no name is ever an option), and `/review COMMIT` a
commit with its first parent. The title says which. git runs beside the screen and is
stopped when the sheet closes; `r` reads again, and the comments stay on their lines, or
are kept for the message where the line is gone. The first 200 files are listed, with
20,000 lines or 2 MB of them, and of the rest their counts. A lock file and one that
`.gitattributes` calls `linguist-generated` wait closed for Enter; a binary file and a
repository in it are named. `src/git/changes.odin` has it: no hook, diff program,
textconv or fsmonitor of the repository runs (its clean filters do, as `git status` runs
them), and git compares by a copy of the index, for it would write that even when asked
for no locks.

**/commit.** `/commit [words]` is a prompt with what the model would have to look up:
the branch, what is staged, the last five subjects, the nearest `CHANGELOG.md` if the last
20 commits touched it, and up to 60 changed paths, each marked *yours*, *not yours* or
*both*. It is the session's if its turns took the file, one from where the other left it
and by the steps and `turn.files_changed`, from the last commit's content to today's; any
break in that is *both*. The rules it goes by are with it, in the cell `cells/commit`, which is on without a word and built when it is first asked for:
what is staged and nothing else, or what is its own, by name; no push, amend or skipped
hook. They stand ahead of the prompt as the notices do, are quoted as JSON where the
repository names things, and show as one line under it that a click opens; a client has
them as `facts` in `turn.input_committed`. Without a repository, without a change, and
in the middle of a merge, rebase, cherry-pick, revert or bisect there is a sentence and
no request. `/retry` of it looks again.

**How an answer looks.** One row stands between two blocks, lists close together with
their numbers counted on, ranks of headings are told by colour and by bold, italics
and an underline, and the address follows a link's words. A table is open, with a
faint rule under its heads, and one between its rows where a cell wraps; with no room
for its words it is told as records. Code stands along a rail with its language at the
top; the rail is not copied with it, but the terminal's own selection takes it. The colours are solved from the theme's accent, to
stand as far off its background as in any other.

**Reading an answer.** While one is scrolled its prompt stays at the top, and on the
row under it the headings of what is read; a click on them goes to their beginning.
A code block has the word `copy` at the end of its first row, which copies all of it as it was
written, tabs too; `/copy` copies the last answer as Markdown and `/copy code` the last code.
Control characters are left out of what is copied. The terminal does the copying
(OSC 52), so one that refuses it copies nothing, and does not tell.

Further up than the end, the last row says at its right that there is more below, or how
much is new, and the key that goes there while the prompt is empty: `↓ 3 new · End`. A
click there goes too. New are the rows that came since the end was last on the screen: an
answer is one however long it grows, and what a turn took is none.

`/find` looks through what the viewport shows. Words that Standard has nowhere are
counted in what it leaves out, with the key that shows it: `not there · 3 in outputs ·
Ctrl+O shows them`.

**Mouse.** What a click acts on is lit up under it. A scroll bar comes to where it is
clicked and can be dragged, and one column beside it is its too; the wheel turns the
list it is over, not the one the keys are in. A click on a link does what its tag does (see
below), and one on a notice takes it away (`src/tui/scroll.odin`). It needs a terminal
that tells where the mouse is with no button down (mode 1003); with others all but the
lighting up is the same.

**Ticks.** From 60 columns on the column beside the conversation's scroll bar has one
tick for each prompt, `─`, from the second prompt on: one alone leads nowhere. It is `━`,
in the colour of what was added, where the turn changed files, and `✕` where it did not
finish. Pointed at, it says the prompt, that in words, and when; a click goes there. Where
they would fill more than half of the column, those that are only `─` are left out.

**Tags.** Alt+O puts a letter, or two, at each thing in view that a click acts on:
rows that open, the `copy` of code, changed files, the plan, links. Typing it does
what the click would, any other key takes the letters away. An `http` link opens in
the browser. From afar (SSH), without a screen, or of a file, its address is copied
instead: a model wrote it, and a desktop may run the file it is given.

**Colours.** `/themes` paints the screen in the theme stood on, and from 100 columns
on a sample of a conversation stands beside the list. `general.diff_colors` in the
config, on the General page of `/settings`, is `standard` or `blue_orange`: the latter
has what was added in blue and what was removed in orange in every theme, for eyes
that do not tell green from red. Nothing else changes colour with it.

**First run.** The full screen opens without a model too, and in the welcome
stand the ways to one: `/login`, `/models`, and `/import`. Their numbers choose them while the composer is
empty. A home that has a model and no prompt yet has what is worth knowing there
instead; both go by themselves, as the settings and the log say. Whatever else is
wrong with the settings is said before the screen opens, as without the screen.

**Signing in.** `/login` lists nodecode.ai, whose sign-in gets the terminal until it is
over, and every provider that can be reached with a key (see below). Before
anything is typed there are only those with a key and those most know. A key is asked
for with what the provider's address needs beside it, shown as stars, and saved unless
the provider answers 401 to it: other refusals say nothing certain. A provider can have
several accounts, each by a name, and the list has those with a key under a heading of their
own. `auth.json` has the one in use under `api_keys.ID`,
where the Lisp build reads it, and the others under `other_keys.ID.NAME`; a switch
counts from each session's next turn, and Ctrl+X, twice, forgets one. Profiles share
that file, and so the accounts. No key comes out of the gateway again, only names
(`list_logins`, `save_login`, `use_login`, `drop_login`). A key is also read from the
variables the catalog names, `HF_TOKEN` for `huggingface`, unless the config gives the
provider an address of its own. `openrouter` and `kilo` also make a key for whoever
signs in on their page: Enter on the empty line, or `nodecode-odin login NAME`
(`src/app/browser.odin`). Neither needs a program to be registered.

**A vendor's own program.** Copilot, Codex, Cursor, Gemini CLI, Grok and others
(`AGENTS`, `src/home/agents.odin`) keep their plans to their own program. A sign-in made
here would have to call itself that program, and some vendors close accounts for it. So the
program itself is started, in the session's folder and on the sign-in it has, and does the
turn over the [Agent Client Protocol](https://agentclientprotocol.com)
(`src/engine/agent.odin`). It has to be installed; `/login` says how, and has it sign in on
the terminal. `"providers": {"NAME": {"sdk": "acp", "command": ["…"]}}` adds any other
that speaks the protocol. What is different then:

- The loop, the tools and the context are the program's. Its text and thoughts are told
  as they come, and its calls as steps, but it has no `eval` and no cells. While a cell
  decides over calls (`hook_tool`), such a turn is refused, for the program would not ask it.
- What it asks permission for is allowed once, as code of the agent's own is run here.
- It gets what is new since its last turn, or the whole conversation as text
  when that changed or the program was started anew. Three are kept waiting at most.
- Titles and `/btw` are not asked of it.
- Its models are those it lists after its sign-in, and `default` is what it is set to.
- Anthropic does not permit a Claude plan's sign-in through another program; `/login` says so.

Each of the nineteen was started and answered the protocol's greeting. None was asked
anything with an account.

**Ways to a provider.** A model's own protocol and address in the catalog come before
its provider's: many sellers have Claude behind one path and the rest behind another.
What the catalog leaves out is in `KNOWN` (`src/home/known.odin`): addresses,
the blanks in them, and how a call is allowed (`Way`, done in `src/home/pass.odin`).

| Way | A call carries |
|---|---|
| `Bearer`, `Plain` | the key, as the protocol has it or always as a bearer |
| `Azure`, `Cloudflare` | the key in the header those ask for |
| `Aws` | a Bedrock key, or a signature (SigV4) made with a key pair from the environment or a profile of `~/.aws/credentials` |
| `Vertex` | a Google token, traded for a service account's file or what `gcloud auth application-default login` left; or a key |
| `Watsonx`, `Gitlab` | a token traded for the key, kept until it runs out |
| `Sap` | a token traded for a service key's file, which also says the address |

Bedrock's models are asked over Converse, whose events come in binary frames
(`src/engine/converse.odin`). SAP AI Core's are asked through its orchestration service
(`src/engine/sap.odin`), whose deployment is looked up in the resource group
`AICORE_RESOURCE_GROUP` names, or `default`. Providers the catalog does not have tell their models
themselves (`src/home/listing.odin`), once a day. Not read: the credentials of an
AWS machine itself. No call to Bedrock, Vertex,
Azure, watsonx, GitLab or SAP AI Core was made with a real account; signatures are checked against
the vendors' own tools, and the rest against their documents.

What this does not know how to sign in with, the vendor's tool does: a profile of the AWS
CLI that signs in on a page, takes a role or runs a program is asked for with `aws configure
export-credentials` (`profile:NAME` as the key names one), and a Google file of any other kind
with `gcloud auth application-default print-access-token`. The tool has to be there.

**What carries a call.** Most go over HTTP/1.1 with server-sent events. Two others are
asked for in `config.jsonc`, each by a provider's entry:

- `"websocket": true` has a provider's `openai-responses` models asked over a WebSocket
  (`src/engine/lines.odin`), as OpenAI offers. The line stays open between requests, and a
  request that goes on from the line's last answer carries only what came after it.
  Whatever changed before that, such as an edit of the context, has all of it sent on
  a new line, as has a line that ended or an answer the other side forgot.
- `"sdk": "xai-grpc"` speaks xAI's gRPC service in Protocol Buffers (`src/engine/xai.odin`,
  `src/protobuf`), over an HTTP/2 client made for one call to a connection
  (`src/http/http2.odin`). Other services over gRPC have messages of their own, and
  would each need a dialect.

Both were tried with a made-up key at OpenAI and xAI, which refused it, and the second
at a server made with Google's gRPC from xAI's own `.proto` files; neither with an account.

**Plan.** `nc.plan("one step", "another", done = 1)` tells what is to be done and
how many of its steps are; `nc.plan(done = 2)` only moves that. A client is told at
once (`organism.plan`), and the call's record in the log keeps the last word, so a
session that is opened again has it. In the transcript a change of it is a card. In the
dock it is a list, from 24 rows on and on a third of them at most: the last step
done, then what is to come, and how many more there are. `/plan` or a click on it opens
the steps, and comments on them go to the composer as those of `/review` do. A finished plan goes with the
next prompt, an unfinished one after two that said nothing of it; `/plan` still has it.

**Diagrams.** A finished `mermaid` block is drawn with box characters if it is a
flowchart or a sequence diagram. It is all or nothing: a statement that is not understood
(a subgraph, a link, a circle at an edge's end), an edge from a node to itself, or a
drawing wider than the answer leaves the block as the code it is, and so does one with more
than 60 nodes or 100 edges. Only styles and comments are passed over. A chart that runs
across is drawn downwards where it has no room. An edge that closes a circle runs back up
with its head at the upper end, and lines that meet only cross.

**Leaving.** The last prompt and its answer stay in the terminal, in its own
colours, above the line that says how to resume. A long answer is cut to its end.

**Time.** What a turn took leaves out the time its questions waited for an answer,
which is told beside it. The log records how long each question waited; turns logged
before that count it as work.

The terminal's title is the session's, after `●` while a turn runs and `?` while a
question waits.

Ctrl+P opens one menu of commands, sessions, models and themes. A name that
begins with what is typed comes first.

**Drafts.** What is in the composer is written to `odin/drafts/SESSION.md` two seconds after
it last changed, on leaving the session, on quitting and when the organism goes; it is read
and removed as the session is entered (`src/tui/drafts.odin`). A shell takes away only the
file it wrote or read itself, told by its time, and leaves one alone that was there when its
composer already had words. Images are not kept, nor more than 256 KB, nor anything with
`--ephemeral`; after 30 days a file is removed. A new session that nothing was sent in has
an id that no list shows, so its draft can only be found as a file.

**What a command takes.** Its row of `COMMANDS` says where its words come from: what the
shell has, a file, or a list of the gateway's, which is asked for once as the first word
begins; an answer that comes after is dropped by the number of its opening. The words
that begin as was typed stand first, then those that have the letters in their order.
Enter sends the line as it is typed unless an arrow went to a row, for a list that comes
late must not change what is sent. A command of a cell's or a file's has its hint behind
it instead.

**Help.** `/help` or `?` lists what there is to type and to press by what it is for,
a command and its keys in one row. `GUIDE` in `src/tui/commands.odin` is its one table;
it also orders the commands after a slash, so a new command or key goes there. A
cell's commands come after them, and those of files last.

Each frame is painted whole into cells, and only the cells that changed are
written. What is slow is kept: a row of the transcript is laid out again when
its text, the width, the theme or the viewport changes. Nothing is drawn while
nothing happens.

A prompt is not lost to a failure. One the gateway refused, one the organism
died with, and one whose turn was stopped before it produced anything come back
to the composer, unless something else was typed there meanwhile. One that was
to steer a turn that has just ended begins a turn of its own.

**Titles.** The first prompt names a session. When it has more than five words,
`general.auxiliary_model` is asked for a title behind the turn, and without one
the session's own model at its lowest effort. A name given with `/rename` stays.

## Profiles

A profile is a home, and which one a process runs is settled once, as it starts:
`-p NAME`, else `NODECODE_HOME`, else `~/.nodecode/active-profile`, else
`~/.nodecode`. Everything after that goes by the folder, so choosing another
active profile moves nothing that runs.

`src/profiles` has one table of what a home holds and what happens to each part
when a profile is made or exported. A new one gets a copy of the settings and of
the hub's cells, and links to the memories and keys of the one it is made from.
`profile` runs in the launcher, with no organism. `/profile` in the full screen lists
each with its model, when it was used and which one starts by default (Tab), makes one
with the settings of this one, an empty one or a full copy, and deletes one at the second
Ctrl+X, unless something runs in it. Both builds use the same homes,
so `delete` looks for a process or a service of either.

## The background service

`gateway on` writes a systemd user unit that runs `serve`, and enables it. The
units are named `nodecode-odin-gateway…`, so the two builds' services never meet.
`off` and `restart` touch only a unit whose first line says nodecode wrote it.

The service waits its turn: while another process is the organism it tells
systemd that it is ready and waiting, and takes over when that one ends. Then it
gives a sign of life every five seconds, which stops if the lock that all its
clients need is never let go. systemd starts it again after 60 s without one.

A shell that loses its organism waits up to 30 s for the service to bring it
back, as long as the unit's file is there, and only then starts its own. `off`
removes the file before it stops the service, so shells then start one at once.

## Updates

An update replaces the program: a compiled one cannot take in changed
definitions as the Lisp image does. So one script does the whole of it.
`release/install.sh` fetches a release, checks its sum, runs it, has its compiler
build a small library, and only then moves the link `current`. `nodecode-odin
update` and the organism's own look at the channel both run the one that lies
beside the program. On Windows the shell of Git for Windows runs the same
script, and `install.ps1` is what fetches that script there, sees to Git, and sets
the PATH. `current` is a file with the label there, and `bin/nodecode-odin.exe`, a
copy of the program that no update touches, starts the release it names.

No running process is changed. A background gateway compares `current` with its
own release every five seconds, whoever moved it, and ends once no turn and no
background command runs in it. Its unit names the program by way of `current`,
so systemd starts the new one. An organism with open shells runs on until they
are gone.

The installer's built-in host is one GitHub release, `odin`, whose files change
while its address stays. GitHub sends each request on to another host, and the
look at the channel follows.

A pointer and a release both carry one line, the label and the time of its
commit. That is how the older of two is known, with no list of changes on the
host. An install is one for all homes of an account, so the hold of `update LABEL`
lies in the install, not in a home.

A release has Odin's own download of the compiler in it, 56 of its 58 MB:
few systems package Odin, and what was kept has to compile again with the
version it was written for. `clang`, the C library's development files, git and
SQLite come from the system. On Windows that is Git for Windows alone, and SQLite is
the system's `winsqlite3.dll`.

To link there, Odin looks for the C++ build tools of Visual Studio and a Windows SDK,
some GB of which it uses the import libraries and the C runtime. It looks in its own
`bin/msvc` first, and a release comes with that filled by
`release/windows/libraries.odin`: with import libraries made anew from the names in
the SDK's, and a `libcmt.lib` of what `start` beside it has and the system's
`ucrtbase.dll`. The program of a release is linked with these too, and what it
evaluates links alike with Visual Studio and without. Odin's `-no-crt` would need no C runtime
at all, but takes thread-local variables away, and with them each thread's own
temporary allocator. What the folder lacks is C's `printf` and `scanf`, C++, and SDK
libraries that are more than names, such as `uuid.lib`.

## Windows

What each system does its own way is in `src/sys`, `src/programs`,
`src/organism/guard_*.odin` and `src/service`, in files named for it. Paths have
`/` everywhere inside, and `\` only where Windows is handed one.

- **`sh` is Git for Windows'**, for the agent's commands too.
- **A command and all it starts are one job**, which ends as a whole.
- **A folder that profiles share is a junction.** The sign-in file is a symbolic
  link where the account may make one, with developer mode on, and else a copy: a
  key saved in one profile is then not in the other.
- **Private files have the rights of the folder they are in**, which under a
  person's own folder are theirs alone. Windows has no file modes.
- **Nothing runs in the background by itself.** `gateway on` says so, and `serve`
  in a terminal does the same. An update reaches it at its next start.

## The web page

`web` opens a port on `127.0.0.1` and answers a link to the page. The page is a
few files inside the program, with no build step and nothing fetched from
elsewhere. All it does goes over one websocket, `/gateway`, which carries the
gateway's own protocol. There are no routes under `/api`.

- **The port opens at the first `web`**, not with the organism. The port and the
  token are kept in `odin/web.json`, so the next organism serves the same links.
  `web off` closes the port and voids them.
- **The token is behind the link's `#`**, so no request carries it. The page
  takes it out of the address and keeps it in the browser. It is the socket's
  first message, and nothing is answered before it.
- **Another site's page gets nothing.** A request must name `127.0.0.1` or
  `localhost` with the port as its host, and a socket must come from the page's
  own origin.
- **What a model writes is never read as HTML.** The page builds elements from
  Markdown, and its policy lets it load and reach its own origin only.
- `web` hands the link to `xdg-open`, so for a moment the machine's other users
  can read it in the list of processes. `web --print` starts nothing.

## Remote access

`link on` keeps one connection out to a relay, which gives the machine an
address. The relay's protocol, the rules and the page that asks are those of the
Lisp build's `nodecode-link` cell. Here it is a part of the program.

- **Requests are judged here, not at the relay.** One without the cookie of an
  allowed browser gets the page that asks, and nothing else. One that is allowed
  gets the same page as `web`, answered in the process: no port opens for it.
- **A browser is let in by a person.** It shows a code, the shells and the page
  here show the same one, and `link allow CODE` takes it. The model does not see
  the code. A code lasts two minutes, and an address may ask three times in ten.
- **Whoever is let in can do what you can**, letting others in included.
  `link remove ID` cuts what that browser has open. `link off` ends it all.
- **The relay sees what passes**, for the browser's encryption ends there. This
  holds for the Lisp build too.
- `odin/link.json` keeps the machine's name at the relay and its secret, and of
  each browser's cookie only a digest. The two builds have an address each, as a
  relay holds one line a machine. `link.relay` in the config names another relay.
- `link on` turns the background service on, so that the address answers with no
  shell open. After a `login` it also tells nodecode.ai the address, as Lisp does.

## Channels

`cells/telegram`, `cells/discord` and `cells/slack` are cells that come inside the
program. `gateway setup NAME` writes one among the person's, where it is a cell
like any other. A newer program brings a newer one, unless its files were edited.

**The cell carries, nodecode decides.** A cell hands over each message with the
ids the chat vouches for, and sends what it is given. Who may talk is `decide` in
`src/channel/access.odin`, one procedure with every rule in it. A setting it cannot
read as meant stops the channel rather than count as unset. A refused message goes
no further: no session has it and no model reads it.

**A code lets a stranger in.** It is said to them in the chat and never to the
operator, who has to get it from them. That is what ties the account to a person.
It holds an hour, there are at most 20, and a group gets none.

**Nothing is said twice or lost, as far as the chat allows.** `NAME.json` in
`odin/channels/` holds the ids already heard, the turns whose end somebody waits
for, and the answers still to go. A message is confirmed to the chat once it is
stored. An answer stays until the cell says it is delivered. What ended while the
process was down is looked up in the log. Discord drops a second copy by its nonce.
Telegram and Slack have no such thing, so a send whose reply was lost may show twice.

**The model's text is made harmless to the chat.** Telegram's rich messages would
fetch an image from any address in it, which could carry off what the model was
told, so images, tags and formulas are escaped. On Discord an answer can call
people but not everyone in the server.

A room is a session. Its prompts begin with a line of nodecode's own that says who
writes and where. All three were run against stand-ins only, never the services.

## Import

`src/adopt` reads by shape, as the Lisp does: a key beside an endpoint, a
`SKILL.md`, a table of messages. An agent is a row of `WORLDS` and has no code of
its own. A plan says what would become of each piece, `--yes` carries it out, and
what is here already wins unless `--overwrite` is given. The report is kept in
`odin/import/`. Neither it nor the screen shows a key.

- A key stays with the endpoint it was used at. An endpoint filed under another
  provider's name gets an id of its own.
- A sign-in is named and left: only the agent that made it may use it. A model
  that ran on one is not made the default either, since here a key would pay.
- Skills are linked, in `odin/memory/linked-skills`, and never written to. To take
  them back, delete the link.
- A conversation keeps its times and has only its prompts and answers. The home's
  rules go ahead of the first prompt that is given to it here.
- Other agents' databases are opened to be read only.

Its YAML and TOML readers know what settings files use, and refuse the rest with
a note rather than guess. No home but the tests' own has been imported yet.

## Differences

- **A profile takes none of the Lisp build's own parts along**: its cells, its
  layer and its sessions. They stay in the home they are in, and an archive says
  nothing of them. A profile made here has the settings, memories, keys and cells
  of this build.
- **Import brings no servers, bots or schedules.** The report names them. The cells `mcp`
  and `cron` run the first and the last once they are set up by hand, and a bot
  answers for one program at a time, so it is set up anew. It copies no Lisp memories from before knowledge cells
  either, and takes over no other agent's gateway.
- **Import runs once.** In Lisp a watch goes on taking in what is new.
- **The first start does not turn the gateway on.** In Lisp it does. Here only
  `gateway on` writes a unit, since the Lisp build's may be on already.
- **The service needs systemd.** On Windows and other Linux systems
  `gateway` says so, and `serve` in a terminal does the same.
- **In a shell `/profile delete` needs `--yes`.** It does not ask.
- **The language of self-edits is Odin.** Lisp cells and the Lisp layer do not
  run here. `cells port` writes what a cell declares, and no more. The hub's indexes list Lisp cells today,
  and one of those is refused before it is installed.
- **What is shipped cannot be redefined.** In Lisp any function can be, live.
  Here the agent adds definitions and cells. `command_NAME` becomes a slash
  command. A cell may have tools too; it may rewrite the system prompt and refuse a
  call, and so may the layer, with `hook_prompt` and `hook_tool`. There are no hooks on
  the frame, on credentials or on routes.
- **A cell runs in the organism's process**, as in Lisp, and with the same reach.
  A write through a bad pointer in one can harm the rest.
- **A cell is not tried out first.** There is no trial with a held definition, no
  search for the cell that broke a start, and no `"enabled"` in the config:
  `cells NAME off` is kept in a file of its own.
- **Forks do not race.** All their answers come back; none is picked for the
  parent to go on as.
- **Editors get no questions.** `acp` clients answer none, and neither does a pipe.
- **A cell's rows are text only.** Nothing on them can be clicked or offered to Tab.
- **Values are not printed.** An evaluation shows what it passes to `nc.print`.
- **Package variables start over at each evaluation**, since each is a new
  library. `nc.state_set` keeps text with the session.
- **The gateway is a private Unix socket**, not a websocket on a port. The web
  page has a port of its own, once asked for. A home whose path is over about 80
  bytes has no room for the socket's name, and is refused.
- **No shell is the organism.** In Lisp the first shell of a launch is, and takes
  it along when it leaves. Here each is a client of a process of its own.
- **An organism keeps the environment it started with.** A client with other
  `NODECODE_*` settings says so and goes on with the running one's.
- **`navigate_checkpoint` leaves the files** at `restore_files: false` only where a
  turn is named, not for undo and redo, and refuses the `user_message` boundary.
- **Undo takes an eviction back** when it was made in the turn undone, and redo
  brings back the state that turn set. In Lisp the floor and the state only go
  one way.
- **`/tree N` takes the files with it**, and `/tree N talk` leaves them. The session tree
  asks which, and says how many turns the move leaves; where files are not copied it
  offers the conversation alone.
- **Files are copied at a turn's start and end**, not at each tool call. A turn
  that a crash cut off has its second copy only once it is taken up and ends.
- **`--ephemeral` keeps the session in memory**, not in a file in the temporary
  folder.
- **The agent drops messages and leaves a note.** It cannot rewrite one or bring
  one back, as `(context)` does in Lisp.
- **An image is 5 MB at most** and is sent as it is. Lisp shrinks larger ones.
- **`/models` reads the catalog and the config only.** It does not ask providers
  for their own lists, and finds no local server such as Ollama by itself.
- **An address with a blank in it, `${NAME}`, is filled from the environment.**
  Nothing asks for it, and no key can be typed in: only sign-in saves one.
- **Channels are the Lisp ones' core.** They have text both ways, threads, pairing,
  commands and restarts. They have no files or voice, no buttons, no answer that
  grows as it is written, no reactions as input, no talk of others as context, and
  no agent of its own per chat. A question of the agent's is asked in the shells,
  not in the chat. Their settings are under `cells.NAME`; `channels` in the config is the Lisp
  build's, and is not read.
- **Discord sends nothing of what was written while the bot was away** for longer
  than its session lasts, some minutes. Telegram keeps a day.
- **`login` shows no account meter**, and there is no `machine link` or sign-out.
- **Reasoning written into the answer as `<think>` tags is not taken apart.**
- **The layer loads whole or not at all.** One file that does not compile, by
  hand edit or a compiler upgrade, stops every evaluation until it is redefined
  or taken out with `nodecode-odin forget NAME`. Lisp skips the one file.
- **Loaded libraries stay mapped** until the process ends.
- **On `anthropic`, effort without a known ladder is sent as adaptive thinking.**
  One that takes only a thinking budget refuses that once, and is given a budget
  from then on. How a model wants thinking turned off is learned from its first refusal.
- **Left opens the list of sessions** over the session. In Lisp a fresh session
  stands behind it.
- **The full screen has a look of its own**: see [there](#the-full-screen).
- **The full screen shows no images.** There is no `$` lane, no `sigils.json`, no
  hover, no folding in the list of turns, nothing fades in, and
  Ctrl+V pastes images only.
- **The header has no cost, and the footer no account and no link to the web
  page.** The model and its effort stand in the composer. `/web` gives the link.
- **`/tree` lists the start too**, and `/models` is one list with a heading for each
  provider: it has no tabs for the other roles, whose model `/settings` picks, and adds no
  provider or key.
- **`/evict` offers no turn to pick and `/gateway` sets up no channel** from their
  dialogs. `/settings` does the last.
- **The web page is the conversation and what goes with it**: sessions, the
  composer with pictures and commands, the model, questions, cells and remote
  access. It has no pages for settings, channels, schedules, MCP servers or
  backups, no themes, and cells cannot add to it.
- **An update never goes live in a running organism**, and `ask` fetches nothing
  until `update` is run. There is no release feed: the channel is read every 30
  minutes, or as `update.check_minutes` says.
- **The installer takes flags, not `NODECODE_*` variables**, and on Linux leaves your
  shell's startup files alone. It says so when `~/.local/bin` is not on the PATH.
- **`/settings` has a page for what this build has settings for.** It has no
  *Latest changes*, picks no ids from a list that a platform tells, and runs no
  section's own check: ids are typed, and a channel says in `/channels` whether
  it is on the line. An object, or a list of other things than words, is changed
  in `config.jsonc`.
- **`/generations` lists the changes to this home's own cells and layer.** Nodecode
  itself is not in them, for its releases are an install's and not a commit of
  the folder. Going back is always a change of its own, so there is no way
  forward to show and no edit it would lose.
- **What a session costs is in sight.** Under the prompt stands about how much it came
  to (`~$0.42`), with the forks and errands that worked for it; a click opens `/usage` on *This
  session*, where that begins. A `+` says that some calls have no price, and where none
  has one the tokens stand there instead. The row that ends a turn has that
  turn's own, where every answer of it has a price. It is what the API would ask: a
  subscription's bill is another.
- **`/usage` prices a call at what models.dev says for its model**, without the
  dearer rate some have past a length. For 7 and 30 days it ends with a row for
  each day, from midnight to midnight by the local clock. `/status` stands as it was
  read: Enter on *Refresh snapshots* reads it again.
- **`limits` holds spending back.** `session_dollars` counts a session with its
  forks, `day_dollars` every session since midnight, at the prices `/usage` goes by;
  a model without a known price counts for nothing. They are looked at ahead of
  each request, so the one that goes past a limit is still answered. Then the turn
  fails and says so, and `/retry` goes on with it once the limit is raised.
- **`/models` says of each what the catalog does**: how many tokens it reads at once
  and its price, where the window is wide enough. Over the rest are up to five that
  answered last in any session, the newest first, with how long ago; a search or one
  provider's list leaves the order as it is.
- **`/execs` knows an evaluation by nodecode's number for it**, and keeps the last
  eight that ended for as long as the organism has the session. What `nc.sh` runs is
  shown as it prints; the code still gets it whole, at the command's end.
- **`notify` has an `enabled` of its own**, which is true where the section is
  there, and tells of a question that waits as well as of a turn's end. It does so
  only where a shell could answer one.
- **Not in the Lisp shell:** Ctrl+G or `/editor` opens the draft in
  `$VISUAL` or `$EDITOR`, Alt+/ or `/find` finds text in the conversation as the
  viewport shows it, and Alt+PgUp and Alt+PgDn go from prompt to prompt.
- **Without a command yet:** `/setup`.
- **TLS is 1.3 only**, which is what Odin's client speaks.
- **Each request opens a connection of its own.**
- **Stopping a loop that never leaves its own code** needs the thread's program
  counter, which is read on Linux, and on Windows on x86_64.
