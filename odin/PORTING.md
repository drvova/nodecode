# Porting notes: Common Lisp to Odin

The Lisp under `../src` (0.1.23) is the behavioral reference.

## Status

| Stage | What | State |
| --- | --- | --- |
| 1 | Config, JSON, HTTP and TLS, the `anthropic` and `openai-completions` dialects, retries, the turn loop, eval with a kept layer, the line shell | Done |
| 2 | Sessions that outlive the process: the event log, resume, checkpoints, undo; context eviction and recall | Next |
| 3 | The gateway and its clients: serve, attach, RPC, MCP, ACP; background work and wakes | |
| 4 | The other two dialects (`openai-responses`, `google`), the models.dev catalog, failover, the loop guard, images, account login | |
| 5 | The full-screen TUI | |
| 6 | Cells and their hub, generations and rollback, memory and skills, forks | |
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

## Differences

- **The language of self-edits is Odin.** Lisp cells, the Lisp layer and hub
  cells do not run here and there is no translation.
- **Only the layer and three seams can change.** In Lisp any shipped function
  can be redefined live. Here the agent adds definitions, `command_NAME` becomes
  a slash command and `hook_prompt` rewrites the system prompt. More seams come
  with the parts they belong to.
- **Values are not printed.** An evaluation shows what it passes to `nc.print`.
- **Package variables start over at each evaluation**, since each is a new
  library. `nc.state_set` keeps text for the life of the process.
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
