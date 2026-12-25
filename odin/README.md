# Nodecode in Odin

A port of Nodecode from Common Lisp to [Odin](https://odin-lang.org), in
progress. The Lisp under `../src` stays the reference until this matches it.
[PORTING.md](PORTING.md) says what is ported, what differs and what comes next.

The agent's one tool, `eval`, compiles Odin and runs it inside the live
process. What it defines is kept, one file per definition, and is there at the
next start.

## Install

On Windows, in PowerShell:

```powershell
irm https://raw.githubusercontent.com/drvova/nodecode/main/odin/release/install.ps1 | iex
```

It needs Git for Windows, and offers to install it with winget where it is missing. It
puts `nodecode-odin` on your PATH.

On Linux:

```sh
curl -fsSL https://raw.githubusercontent.com/drvova/nodecode/main/odin/release/install.sh | sh
```

It needs glibc 2.34 or later (Debian 12, Ubuntu 22.04), `clang`, git, SQLite's
library and the C library's development files, and says what to install where one
is missing. The program is `~/.local/bin/nodecode-odin`. Both are for x86-64.

```sh
nodecode-odin update                # the newest of the channel
nodecode-odin update LABEL          # that one, and stay there until a plain update
nodecode-odin update --check        # only say what there is
```

An install looks for a newer release every half hour while the organism runs and
moves to it. What starts afterwards runs it, and the background gateway starts
again on it once nothing runs in it. `"update": {"mode": "ask"}` in
`config.jsonc` has it only tell you, and `"off"` stops it looking.

## Build and test

Needs Odin (built and tested with `dev-2026-12a`), a linker,
SQLite's library and its development link (`libsqlite3-dev`), git, and Python 3
and `openssl` for the end-to-end test. It opens the web page in Chromium where Node
finds Playwright, and says so where it does not. It runs on Linux and Windows,
both x86-64.

On Windows run all of this in the Git Bash of
[Git for Windows](https://gitforwindows.org). To build it there Odin needs the C++
[build tools of Visual Studio](https://visualstudio.microsoft.com/visual-cpp-build-tools/)
with a Windows SDK there, SQLite comes with the system, and the end-to-end test
also needs `pip install pywinpty`.

```sh
just odin-build     # odin/build/nodecode-odin
just odin-test      # every package's tests, then the built binary against a scripted provider
```

Odin is a run-time need too: evaluating code runs the compiler. Set
`NODECODE_ODIN` when `odin` is not on the PATH.

## Release

`main` is published by itself: once a commit that touches the port passes all its
tests on both systems, `.github/workflows/odin.yml` packs it and puts it on the
GitHub release `odin`, which keeps the ten newest. `release/pack.sh` packs the
commit you are on into `odin/build/releases/`, with the compiler beside the
program. That has to be one of
[Odin's own downloads](https://odin-lang.org/docs/install/), not a build of yours.

```sh
NODECODE_ODIN=/path/to/odin odin/release/pack.sh
sh odin/release/install.sh --from "file://$PWD/odin/build/releases"
```

`--from` takes any HTTPS address that has the files of that folder, and on Windows
a folder as `file:///C:/…`. Releases are not signed: the sum beside one tells a
broken download, not a host that means harm. Install only from one you trust.

## Run

It reads the same `~/.nodecode/config.jsonc` and `auth.json` as the Lisp build.
Type `/login` to add an API key for any of some 350 providers, or several for
one, and switch between them; OpenRouter and Kilo also sign in with a browser.
Or sign in to nodecode.ai with
`odin/build/nodecode-odin login`, or name a model
and give its provider's key as before:

```jsonc
{ "general": { "default_model": { "provider": "anthropic", "model": "MODEL", "effort": "high" } } }
```

```sh
odin/build/nodecode-odin doctor          # checks the home, the compiler and the model's settings
odin/build/nodecode-odin                 # the full-screen shell; --line for the one line by line
echo "a prompt" | odin/build/nodecode-odin
odin/build/nodecode-odin run WORDS       # one prompt, its answer on stdout; `help` tells of its flags and exit codes
odin/build/nodecode-odin completions bash   # Tab for all this; also zsh, fish and powershell
odin/build/nodecode-odin -c              # go on with the session last used in this folder
odin/build/nodecode-odin resume ID       # or with any other; `sessions` lists them
odin/build/nodecode-odin serve           # keep the organism running with nobody attached
odin/build/nodecode-odin gateway on      # or have systemd keep it running, from each login on
odin/build/nodecode-odin web             # the page of this machine, in a browser here
odin/build/nodecode-odin link on         # that page from any browser you allow
odin/build/nodecode-odin profile create NAME   # a home of its own; -p NAME runs it
odin/build/nodecode-odin import          # what other agents keep here; it says what it would do, --yes does it
odin/build/nodecode-odin add nc://NAME   # a cell from the hub, once you have seen what it is
odin/build/nodecode-odin rpc             # for programs: ../docs/rpc.mdx, less what PORTING.md lists
odin/build/nodecode-odin mcp             # one tool for another agent
odin/build/nodecode-odin acp             # an agent for an editor
```

One process, the organism, runs every session of a home. The first command that
needs it starts it, any number of others join, and it ends with the last of
them unless `serve` or `gateway on` keeps it. Two terminals can follow the same session. If the
organism dies, its clients start another and an interrupted turn goes on.
What it has to say past its start is in `~/.nodecode/odin/gateway.log`.

Sessions are saved as they happen. `/undo` steps back a turn and puts back the
files it changed, `/redo` returns, `/tree` goes to any turn and `/fork` branches
off. `/worktree BRANCH` goes on in a folder and a branch of its own, and leaves what you
have here alone; the work comes back as any branch does, with `git merge BRANCH`.
`/review` shows what the session changed, `/review .` what is not committed yet,
and `/review BRANCH` or `/review COMMIT` what git has of those; a comment on a line goes
into your next message. `/annotate` does the same for the answers, and `/annotate PATH`
for a text file. `/commit` has what the session changed committed, and says to
the model what else to take if you add it; `/undo` does not take back a commit.
`/export` writes the session to a Markdown file. What can follow a command, such as
a model or a cell, is listed as you type: Tab takes the first, the arrows go to
another. `/help` lists the rest.

`/status` says how the organism stands and `/usage` what was spent, today or
over 7 or 30 days. `/settings limits` caps what a session or a day may spend.
`/settings` has every setting of nodecode, its cells and its
channels, and writes `config.jsonc` as you change them. `/generations` shows how
nodecode came to be as it is, and goes back to any point of it.

Rules for the agent stand in `AGENTS.md` or `CLAUDE.md`, in the project and in
`~/.nodecode/`. A line `@docs/style.md` in one takes that file in, `AGENTS.local.md` beside
it is for yourself, and rules in `.cursor/rules` and `.claude/rules` count too. `/context`
shows which were read.

A prompt you give often can be a command of your own: `.nodecode/commands/check-api.md` in
a project, or `~/.nodecode/commands/`, is `/check-api`. In its text `$1` to `$9` are the words
you type behind it and `$@` all of them; a first part between `---` lines may give a
`description` and an `argument-hint`. The files of `.claude/commands` count too.

`/execs` shows what the session's code runs and what it prints as it goes, and
Ctrl+X there stops it. Ctrl+G opens the draft in `$VISUAL` or `$EDITOR`; one with
a window of its own must wait for it, as `code --wait` does. Alt+/ finds text in the
conversation, and Alt+PgUp and Alt+PgDn go from prompt to prompt. With
`"notify": {}` in `config.jsonc`, or *Desktop notices* in `/settings notify`, a
desktop notice tells when a turn ends or a question waits.

A turn's steps fold to one line, which a click opens, and the files it changed
stay in sight with what changed in them. Ctrl+O shows all the code it ran.

The full screen has the keys of the Lisp shell, which
[docs/shell.mdx](../docs/shell.mdx) lists, and `?` shows the ones in use.
`~/.nodecode/keybinds.json` changes them for both builds. `/themes` picks
the colours, from the shipped themes and `~/.nodecode/themes.json`. `!COMMAND` runs a
command beside the session. A terminal with `TERM=dumb` gets the line shell.

`/models` lists the models there is a key for, and `/models PROVIDER/MODEL`
chooses one, for new sessions too; `/models PROVIDER/MODEL here` is for this session
alone, and Alt+M goes back to the one before. `/effort` sets how hard it is to think. What is known of a provider
beyond the config comes from the [models.dev](https://models.dev) catalog, which
is downloaded about once an hour while the organism runs.

What a command prints reaches the model without the keys and passwords that can be told for
one: the values of variables named like one, nodecode's own keys, and what has the form of a
known kind. The model reads `[secret NAME]` instead. That guards against accidents and is no
wall: a picture, encoded text, a value split over lines and the vendors' own programs get past
it. `/settings` turns it off.

A long session fills the model's window. `/evict 40` drops the oldest 40% of the turns from what
the model is sent, and `/evict results` only the large output of old commands. The transcript
keeps both, and the model can read them back. The provider's cache is lost once by either, so
the next request costs more.

When a provider's usage limit is reached, the failure says until when, and with a
`failover.chain` the next model answers until then. `limits.wait_for_reset` in `/settings` has
a turn wait instead when no model is left, up to a day; Escape ends that.

While a turn runs, a machine that is left alone does not fall asleep, though its screen may,
and closing the lid still ends it. `general.stay_awake` in `/settings` turns that off.

The plans of GitHub Copilot, Codex, Cursor, Gemini CLI and fifteen others work through the
vendor's own program: install it, pick it in `/login`, and it does the turns on the
sign-in it has. It brings its own tools, so nodecode's cells are not part of such a turn.

Two providers can be reached in a second way, which `config.jsonc` asks for: OpenAI over
a WebSocket that stays open, so that each step of a long task sends only what is new, and
xAI over gRPC.

```jsonc
{ "providers": {
  "openai": { "sdk": "openai-responses", "base_url": "https://api.openai.com/v1", "websocket": true },
  "xai": { "sdk": "xai-grpc", "base_url": "https://api.x.ai" }
} }
```

The agent keeps more than definitions. A memory or a skill is a text it finds
again in every session. A cell is a folder of Odin that adds commands, tools or
something that runs by itself. `/cell remind me to stand up every hour` has one made:
the agent first shows you, in plain words, what it is to do and what it has to answer,
and only once you say yes does it write the code. The cell is turned on when it
answers so, and is held to what you agreed to from then on. `/index` lists what is kept, `/forget NAME` takes
one out, and `/cells` turns cells on and off. `/cells port FOLDER` begins a cell
from one of the Lisp build: its settings, tools and commands are written, and a
`PORT.md` in it lists the functions left to translate, which you can ask the
agent to do. Eighteen cells come with nodecode, among them web search, MCP servers,
schedules and goals: [CELLS.md](CELLS.md) says what each does. `/generations` lists how the
definitions and cells were before, and `/rollback N` goes back. All of these but
`/index` are commands of `nodecode-odin` as well, for when no session starts.

Code that needs a yes asks you: the question comes up over the composer, with a
number for each choice. For a job in parts the agent works as up to four copies
of the session. Each has a row that says what it does and opens it, and `/sessions` keeps
them folded behind the session: Right shows them. A copy can go by a skill, and the skill can name
a cheaper model for it: `model: PROVIDER/MODEL` and `effort: LEVEL` in the head of its
file. One that finds things out, `scout`, is there already. Copies that would get in each
other's way can work apart, each in a git worktree, and their changes are brought back.

`/errand fix the typo in the README` has something done beside your work: a session of its
own that knows this conversation does it while this one goes on. Its row opens it, and at
the end one line says what came of it.

A profile is a home of its own, with its settings and sessions. `profile create`
makes one that shares your keys and memories, `profile use NAME` runs it by
default and `profile help` lists the rest. In a session `/profile` lists them, goes on in
another, and makes and deletes them. The Lisp build sees the same ones.

`web` opens a page with the same sessions in a browser on this machine. Whoever
has its link can do what you can, so keep it to yourself; `web off` voids it.
`link on` gives the page an address for your phone or another computer, through
nodecode's relay, with a QR code for it. A browser that opens the address shows
a code, and `link allow CODE` here lets it in. `link` lists the ones you allowed.
Both are commands of the shells too, as `/web` and `/link`.

`gateway setup telegram`, `discord` or `slack` joins a chat through a bot of your
own. It says what to do there, takes the tokens without showing them, and has
systemd keep the organism running where it can. **Whoever you let in can have the
agent do whatever you can on this machine.** Nobody is let in by default: a
stranger who writes to the bot privately gets a code, and
`channels pair NAME CODE` lets them in, `channels unpair NAME ID` takes it back,
and `channels NAME` tells how it stands and who was turned away. The rest is in
`config.jsonc`, by the ids that `channels NAME` shows:

```jsonc
{ "cells": { "telegram": {
    "owner": "12345",              // you: may use commands such as !models and !undo, in private
    "allowed_users": ["67890"],    // "*" is everyone who can reach the bot
    "allowed_chats": ["-100123"],  // groups; without allowed_users, all who are in them may talk
    "folder": "~/work"             // where it works; else a folder of the channel's own
} } }
```

The other settings are `allowed_roles`, `ignored_chats`, `free_response_chats`,
`require_mention` (on), `require_mention_chats`, `allow_private_chats` (on),
`allow_group_chats` (on), `pairing` (on) and `catch_up_minutes`, how old a
message may be. In a group the bot answers what mentions it or replies to it. Each
chat, topic and thread is a session. `!new` begins it afresh and `!stop` stops
what runs.

`import` brings over what Claude Code, Codex, OpenCode, Hermes and other agents
keep on this machine: keys and endpoints, the model in use, rules, memories,
skills and conversations. `import OWNER/REPO` links a repository's skills. It
changes nothing of theirs, and nothing of yours without `--overwrite`.

What it writes is under `~/.nodecode/odin/` and `~/.cache/nodecode/`. What you typed and did
not send is in `~/.nodecode/odin/drafts/`, a file for each session that only you can read,
until you send it, clear it or 30 days have gone. The verbs of `profile` also
write `~/.nodecode/profiles/`, `~/.nodecode/active-profile` and a command of the
profile's name in `~/.local/bin/`, and `gateway on` a unit in
`~/.config/systemd/user/`. An install is `~/.local/share/nodecode-odin/` and a link in
`~/.local/bin/`. The tokens
of `gateway setup` are files of their own in `~/.nodecode/odin/channels/`, and the secrets that
`/settings` takes for other cells in `~/.nodecode/odin/secrets/`. Of the
files it shares with the Lisp build it changes five: `import` adds to `AGENTS.md`,
`auth.json` and `config.jsonc`, `login` writes `auth.json`
and `config.jsonc`, `gateway setup` writes the path of each token to
`config.jsonc`, `/models PROVIDER/MODEL` the default model and `/settings` what
you change there, all leaving the rest of the file as it is, `/themes` writes
`theme-selection`, and the catalog's download is one for both builds.
