# Porting notes: Common Lisp to Odin

The Lisp under `../src` (0.1.23) is the behavioral reference.

## Status

| Stage | What | State |
| --- | --- | --- |
| 1 | Config, JSON, HTTP and TLS, the `anthropic` and `openai-completions` dialects, retries, the turn loop, eval with a kept layer, the line shell | Done |
| 2 | Sessions that outlive the process: the event log, resume, undo with files, the turn tree, forks; context eviction and recall | Done |
| 3 | The gateway and its clients: serve, attach, RPC, MCP, ACP; background work and wakes | Next |
| 4 | The other two dialects (`openai-responses`, `google`), the models.dev catalog, failover, the loop guard, images, account login; the agent's edits of its own context | |
| 5 | The full-screen TUI; `/export`, titles by the auxiliary model | |
| 6 | Cells and their hub, generations and rollback, memory and skills, subagents | |
| 7 | Import, profiles' verbs, channels, web, updates, installers, macOS and Windows | |

## Map

| Lisp | Odin |
| --- | --- |
| `lib/json.lisp` | `src/wire` |
| `lib/paths.lisp`, `lib/config.lisp`, the credential chain of `engine/provider.lisp`, the instruction files of `engine/context.lisp` | `src/home` |
| `lib/dial.lisp`, `lib/openssl.lisp`, dexador | `src/http`, over `core:crypto/tls`: no OpenSSL |
| the command half of `engine/shell.lisp` | `src/proc_run` |
| `engine/provider.lisp`, `engine/providers/anthropic.lisp`, `openai-completions.lisp`, `engine/turn.lisp` | `src/engine` |
| `engine/exec.lisp`, `organism/scribe.lisp`, `organism/provisional.lisp` | `src/organism`, `sdk/nc` |
| `store/store.lisp`, `store/events.lisp` | `src/store` |
| `session/checkpoint.lisp`, `session/lifecycle.lisp`, `session/recall.lisp`, `store/state.lisp`, `store/sessions.lisp` | `src/history` |
| `session/snapshot.lisp` | `src/snapshot` |
| the eviction half of `engine/context.lisp` | `src/engine/window.odin` |
| `cli/entry.lisp` | `src/app` |

## Eval

SBCL evaluates forms in its own image. Odin has no eval, so one evaluation is:

1. The call's `define` is split into declarations. They are laid over the kept
   ones, and all of it is compiled with the call's `run` as one shared library.
2. A forked child loads the library first. A package variable's initializer runs
   while loading, and a crash there would leave the dynamic loader locked.
3. The library is loaded into this process and `run` is called on a thread of
   its own.
4. If it returns, the definitions are written to `~/.nodecode/odin/layer/`,
   committed, and the library becomes the live layer.

Compiling everything together is what makes a redefinition reach its callers. A
small evaluation takes about 0.3 s, nearly all of it the compiler.

**What a failure does.** A panic, a failed bounds check, a nil pointer, runaway
recursion and a stopped evaluation all end that evaluation only. Its thread is
parked, not unwound, and nothing is kept. Each thread has a 64 MB guard region
under its stack, because a frame larger than the usual one-page guard steps over
it into the next thread's stack.

**What it cannot undo.** Evaluated code shares the process's memory. A write
through a bad pointer that lands somewhere valid is not noticed. A crash is
reported with advice to restart for that reason. SBCL had no such hazard in
ordinary code.

**The boundary.** `sdk/nc` is the only thing a module shares with the host. It
is C ABI with a version number, so a module built by another compiler release
still fits.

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

**The window.** Past 85% of the model's window the oldest finished turns leave
the requests, down to 50%, then the oldest rounds of the running turn. The
history itself is not edited: a floor moves, and a stub says how to read back
what is below it. The window's size is `context_window` in the config,
`NODECODE_CONTEXT_TOKENS`, or what a provider's refusal taught.

## Differences

- **The language of self-edits is Odin.** Lisp cells, the Lisp layer and hub
  cells do not run here and there is no translation.
- **Only the layer and three seams can change.** In Lisp any shipped function
  can be redefined live. Here the agent adds definitions, `command_NAME` becomes
  a slash command and `hook_prompt` rewrites the system prompt. More seams come
  with the parts they belong to.
- **Values are not printed.** An evaluation shows what it passes to `nc.print`.
- **Package variables start over at each evaluation**, since each is a new
  library. `nc.state_set` keeps text with the session.
- **A session is open in one process at a time.** With no gateway yet, a second
  one is refused. A turn cut off by a crash goes on when its session is next
  opened, not at the next start of any nodecode. A prompt from a pipe ends it
  instead, since its answer would mix with the one asked for.
- **Undo takes an eviction back** when it was made in the turn undone, and redo
  brings back the state that turn set. In Lisp the floor and the state only go
  one way.
- **`/tree N` always takes the files with it.** Lisp asks.
- **Files are copied at a turn's start and end**, not at each tool call. A turn
  that a crash cut off has its second copy only once it is taken up and ends.
- **`--ephemeral` keeps the session in memory**, not in a file in the temporary
  folder.
- **The agent cannot edit its context yet** (`(context)` in Lisp). It is not
  warned at 85%; the oldest turns just leave.
- **The layer loads whole or not at all.** One file that does not compile, by
  hand edit or a compiler upgrade, stops every evaluation until it is redefined
  or taken out with `nodecode-odin forget NAME`. Lisp skips the one file.
- **Loaded libraries stay mapped** until the process ends.
- **A provider needs `sdk`, and `base_url` unless its dialect has a default,**
  until the models.dev catalog is ported.
- **Effort without a declared ladder is sent as adaptive thinking** on
  `anthropic`. A model that takes only a thinking budget needs its
  `reasoning_options` in the config, with no rung above `high`.
- **TLS is 1.3 only**, which is what `core:crypto/tls` speaks.
- **Each request opens a connection of its own.**
- **Stopping a loop that never leaves its own code works on Linux only.** It
  needs the thread's program counter, read from the platform's signal frame.
