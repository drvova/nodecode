# The cells that come with nodecode

Sixteen cells are in the program. All but **commit** are off until you turn one on, with
`/cells NAME on` in a session or `nodecode-odin cells NAME on` in a shell. `/cells` lists
them, and `/cells NAME off` turns one off again, for good. Settings are in `~/.nodecode/config.jsonc` under
`cells.NAME`. A cell that is turned on is written to `~/.nodecode/odin/cells/NAME`, where
you or the agent may change it; updates renew it only while nobody has.

They run in nodecode's own process and with your account's reach.
[How each one works, and where it is unlike the Lisp cell](PORTING-CELLS.md), is told
apart. The chat channels are in the [README](README.md#run).

## board

**board** lets sessions talk to each other. Turn it on with `/cells board on`, then type
`/board dev` in two shells: each now reads what the other posts, with its next request.

- `/board` shows the board, who is on it and the last posts.
- `/board post everyone rebase first` posts as you; `/board off` leaves.
- The agent joins and posts by itself when you ask it to. A post that names a session as
  `@ID` starts its turn when it is idle, at most `cells.board.hops` (4) times in a row.

## check

**check** runs your checks after the agent wrote files, and tells it only what is newly
wrong. Turn it on with `/cells check on`, then name a check for the folder you are in:

    /check on "go vet ./..." *.go      after each round of calls that wrote a .go file
    /check on "gofmt -l {files}" *.go  {files} stands for the files written
    /check                             the rules, and what each said last
    /check now
    /check off ["COMMAND"]             all of them here, or takes one away

Rules for every folder go in `cells.check.rules`, each with `files`, `check` and, if a
formatter should run first, `format`. Only your own config is read, never a repository's.
A check may hold up a turn for `seconds` (20). One that takes longer runs once more after
the turn, and what it finds is shown to you.

## chrome

`nodecode-odin cells chrome on` lets the model work in your own, signed-in Chrome,
through an extension. `/chrome install` names the folder to load at
`chrome://extensions` (Developer mode, Load unpacked); load it in one Chrome profile
only. `/chrome doctor` then checks that it works.

Every session may drive Chrome once the extension is loaded. It works in a tab of its
own and leaves Chrome's focus alone; `/chrome background off` brings Chrome forward so
that you can watch. The bridge listens on 127.0.0.1:17318 only and needs a secret that
only your account can read.

## commit

**commit** has the model commit what the session changed. It is on from the start, and is
built when you first type `/commit`, which takes a moment then.

- `/commit [words]` sends what git has along: the branch, what is staged, the last
  subjects, and each changed file with whose it is, *yours* being the session's.
- What is staged is committed and nothing else, or else what is the session's own, by
  name. Nothing is pushed or amended, and no hook is skipped.
- Without a change, or in the middle of a merge or a rebase, it says so and asks no model.

## context

**context** has the agent take what is settled out of its own context as it goes,
instead of carrying it until the window is full. Nothing is lost: it can read back what
it took out. `nodecode-odin cells context on`. There is nothing to set.

## cron

**cron** prompts sessions on a schedule: "every weekday at 9am, sum up my inbox", "in
45m, check the build". Each job has a session of its own, and its answer comes back to
the one where you asked.

- `/cron` lists the jobs; `/cron run|pause|resume|remove ID` acts on one, and `/cron add
  every day at 9am | PROMPT` makes one.
- A job can have a `check`, a shell command that says at no cost whether a turn is worth
  it.
- Three failures in a row pause a job and tell you why.
- `/wake on min=15m max=4h calls=40 tokens=200000` lets it take turns that nobody asked
  for. They may only look, and are passed over when nothing is new.
- Jobs run only while nodecode does. For unattended ones have the service:
  `nodecode-odin gateway on` on Linux, or keep `nodecode-odin serve` running.

## cyber-security

Recent breaches, the fix for each, and whether this machine or your site still needs it.
Ask "check my site for the latest breaches", or:

    /security                                   every advisory
    /security check /var/www/site example.com   this machine and a site: what to patch first
    /security show php2shell                    the fix, the stopgap, the signs of compromise

The list is fetched every six hours. It never brings a command to run: only those that
came with the cell are run. `SKIP` and `ERROR` mean "not known", never "safe".

## experience

**experience** has the agent look back on each turn that ran a tool. A copy of the
session keeps what the next one would otherwise find out again, as memories and skills,
and leaves the agent a one-line recap for your next prompt. The copy can read and keep,
and do nothing else. `nodecode-odin cells experience on`. It costs a model call or more
for each such turn; settings are under `cells.experience`: `reflect` (`tools`, `every`,
`off`), `provider` with `model` for a cheaper one, `budget_seconds`, `budget_calls`,
`budget_tokens`. `/experience` tells how it stands, `/experience off` leaves this
session alone, `/experience reflect` looks back now.

## goal

**goal** keeps a session working until a check passes. `nodecode-odin cells goal on`
turns it on.

    /goal check "just test" make the tests pass    done when the command exits 0
    /goal the guide covers every command           a judge, a fork of the session, decides
    /goal turns 5 ways 3 check "just test" ...     at most 5 turns; 3 attempts at once, the best kept
    /goal            how it stands
    /goal stop

After each turn the check runs, and while it fails the next turn starts by itself, 10 at
most. `ways` needs a git repository: each attempt works in a copy, and only the kept
one's changes reach your folder. The agent can set and stop a goal too. Settings are
under `cells.goal`.

A goal can also be a number that a command prints last:

    /goal measure "./bench.sh" lower turns 12 make parsing faster

Each turn is one try, measured three times. A try that is better by more than the noise
stays in your folder, uncommitted, and any other is put back. It ends after its turns (10,
50 at most), after 5 tries in a row without a gain, with `/goal stop`, or when you stop a
turn. It needs a git repository, and puts back nothing that git ignores. What you change
in a file while a try is measured stays; while its turn runs, leave the folder to it.

## guard

**guard** stops the agent from running a short list of risky commands: `sudo`, removing
a critical folder, `mkfs`, `curl | sh`, `git reset --hard`, a forced push and the like.
It is a speed bump for slips, not a security boundary. Turn it on with `nodecode-odin
cells guard on`; `/guard` lists its rules. Your own go in the config:

```jsonc
{ "cells": { "guard": {
  "ask": true, // Allow once or Deny, instead of a refusal
  "deny": [{ "id": "no-deploy", "pattern": "^make\\s+deploy", "reason": "a deploy", "gated": true }],
  "allow": ["^sudo systemctl restart caddy$"] } } }
```

It can ask you more often. `/guard ask commands` asks before every command, `/guard ask
changes` before every command and every file that is written, `/guard ask risky` is the
list alone; `"mode"` in the config sets it for all sessions, and `"folders": ["~/work"]`
names folders where it stays `risky`.

- What only reads passes unasked: `ls`, `rg`, `git status`, `git diff` and the like.
- `Allow for this session` remembers a command by its first two words, `go test`, and a
  file by its folder. A command with `;`, `&&`, `|` or `>` is remembered as it stands,
  and one that a rule stops asks each time.
- `/guard` shows what you allowed, `/guard forget` takes it back, and a restart does too.
- Where nobody can answer, nothing that would be asked about runs.

It helps against mistakes and is no wall: whoever wants past it, gets past it.

## inspect

**inspect** has a fresh session, which knows nothing of yours, read a change and tell what
is wrong with it. Turn it on with `/cells inspect on`.

- `/inspect` reads what is not committed, or else what your branch has that the default
  branch does not. `/inspect NAME` reads a branch, a commit or a path. Words after that
  direct it: `/inspect src the parser alone`. The word `security` has it look at input,
  paths, commands and secrets.
- What it finds comes as a list, P0 (breaks or leaks now) to P3 (small). `/inspect last`
  tells how each shows, and how sure it is.
- `/inspect fix` gives the list to your model, which checks each before it changes
  anything; `/inspect fix 1 3` gives only those. Before that your model hears nothing.
- `/inspect stop` ends it.

The session that reads can run no command and write no file. It sees the files of the
repository, without those that git ignores. It costs one reading of the change by the
model that you use, or by `cells.inspect.provider` and `model`. With `"after_turns": true`
each turn that changed files is read as it ends, and only P0 and P1 are told.

## mcp

**mcp** gives the model the tools of MCP servers, programs or addresses. `nodecode-odin
cells mcp on` turns it on; the servers are in `config.jsonc`:

    "cells": {"mcp": {"servers": {
        "files": {"command": "npx", "args": ["-y", "@modelcontextprotocol/server-filesystem", "/home/you/work"]},
        "tracker": {"url": "https://mcp.example.com/mcp"},
        "own": {"url": "https://my.example.com/mcp", "headers": {"Authorization": "Bearer ${file:~/.keys/own}"}}
    }}}

`/mcp` tells how they stand, and `/mcp on`, `off`, `restart`, `tools`, `login` or
`logout NAME` acts on one. `login` opens a browser. **A server's program runs as you.**

`/mcp add NAME COMMAND WORDS` or `/mcp add NAME https://...` adds one without the
config, and `/mcp remove NAME` takes it out. A secret does not go in that line, which is
kept in the log: `/mcp add tracker --env TRACKER_KEY npx -y tracker-mcp` takes it from
the environment that nodecode was started in, each time.

A repository may bring its own in a `.mcp.json` at its top. Nothing of it is started
before you allow it, for it runs programs. `/mcp` shows what each would run and which of
your variables it is given; `/mcp allow NAME` holds in that folder, for the entry as it
is written now, and `/mcp deny NAME` silences it. It serves the sessions in that folder.

## prs

**prs** reviews the pull requests of GitHub repositories. Each push to somebody else's
ready pull request gets one turn, which posts one review, a comment and never an
approval, and labels it `review:p0` (merge now) to `review:p3`. It posts as you, without
asking, for the repositories that you name. It may close one as a duplicate, as done
already, or as not reproducible, with a citation that it checks first. This watch never
pushes, and nothing merges.

    "cells": {"prs": {"repos": ["owner/name"], "token_file": "~/.keys/github", "checks": ["make test"]}}

`gh auth token > ~/.keys/github` writes the token. `nodecode-odin cells prs on` turns it
on. `/prs` lists what it saw, `/prs poll` asks GitHub now, and `/prs prep N` rebases one
in a scratch clone and runs your checks there, which needs `git` and runs its code.

It also helps with one issue or pull request at a time, in the repository that the
session's folder is a clone of. Nothing has to be watched for that, and what is public
needs no token. `OWNER/REPO#N` names one elsewhere.

- `/prs N` shows it: its text, and for a pull request the checks and what reviewers said.
- `/prs take N [words]` gives that to the model to work on.
- `/prs answer [N]` gives it the open review comments on your own pull request, without
  N that of the branch that is checked out. It changes what is right and drafts an
  answer to the rest. It posts nothing.
- `/prs green [N]` works on your own pull request until its checks pass. When some fail,
  the model gets the ends of their logs, fixes the cause and commits, and the cell pushes
  to `origin`, at most 5 times. It asks before it begins, never pushes by force or to the
  default branch, and stops when somebody else pushes or the same failure comes back.
  Waiting costs no model. `/prs green off` ends it.

## qa

**qa** can send nodecode's makers one page of anonymous counts a week: requests and
tokens for each model, calls and errors for each tool, turns that ended well or not. No
prompt, answer, path, session or id of yours is in it. `nodecode-odin cells qa on` alone
sends and counts nothing: that takes `"cells": {"qa": {"share": "weekly"}}` in the
config. `/qa show` prints the next page as it would go, `/qa send` sends it now, and
`NODECODE_QA=0` in the environment stops all of it. The agent can also note a tool that
misbehaved. `/qa notes` lists the notes, which stay on your machine unless you send them
with `/qa push`; `/qa clear` deletes them.

## team

**team** puts several sessions on one task at the same time (Linux only). They share a
folder, see each other's findings there, and each has a budget. Turn it on with `/cells
team on`.

- `/team find out why the build is slow` gives the task to this session's team of three;
  `/team` shows what they found and spent, and `/team stop` stops them.
- Ask the agent to open a team with a scorer when a result can be measured: they then
  compete for the highest score, and you are told the best when it is done.
- A team costs as much as its sessions do. `cells.team.nodes` (3), `budget_tokens`
  (1500000 for each) and `budget_seconds` (7200) set the limits.

## websearch

**websearch** searches the web and reads its pages, HTML and PDF. It works without a
key: DuckDuckGo, Firecrawl and Exa answer together. `nodecode-odin cells websearch on`
turns it on, and `/websearch` tells who is asked. With a key for Brave, Exa, Tavily or
DeepSeek that one answers alone:

    "cells": {"websearch": {"provider": "brave", "brave_key_file": "~/.keys/brave"}}

A page that cannot be read here goes to Firecrawl or Exa, which then know its address.
`"reader": "exa"` always asks one of them. PDFs need `pdftotext`, or `python3` with
pypdf.

## Your own

`/cell remind me to stand up every hour` has the agent write one, after you agreed to
what it is to do. To write one yourself, put an Odin package in
`~/.nodecode/odin/cells/NAME`: a cell is its procedures, and an attribute above each says
what it is for. This is all of `NAME.odin` for `/tea add green 3m`, and the agent has the
same as a tool:

```odin
// Keeps track of tea.
package tea

import "core:fmt"
import "core:time"
import "nodecode:cell"

@(tool = "tea")
ABOUT :: "Tells when a tea is ready."

// Puts one on.
// example: green 3m -> green in 3m
// wrong: green soon -> must be a time
@(command = "tea add", tool = "tea add")
add :: proc(name: string, steeps := 4 * time.Minute) -> cell.Answer {
	return fmt.tprintf("%s in %v", name, steeps)
}
```

`/cells tea on` builds it, tries its examples and turns it on; `/tea add` alone tells what
is missing and how it goes. The whole of it, settings, clocks, events, sessions and chats,
is in the agent's manual, [cells.md](src/organism/cells.md). A cell with a `cell.json` is of
the older form, and goes on working.
