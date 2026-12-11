# Brief for porting a subsystem of Nodecode to Janet

The Common Lisp original lives in `src/` (version 0.1.23) and is the
behavioral reference. The Janet port lives in `janet/`. Read
`janet/README.md` and `janet/PORTING.md` first: the architecture map, the
wire protocol and the differences are documented there.

## Ground rules
- Port behavior faithfully from the Lisp source you are given: same
  config keys, defaults, thresholds, event names and payload keys
  (kebab-case where upstream uses it), same user-facing messages where
  sensible. Read the Lisp carefully; do not invent behavior.
- Janet only. No new C. No placeholders, no TODO stubs, no silently
  disabled features. If something truly cannot be ported, say so in your
  final report with the reason; do not fake it.
- Keep code minimal and composable, in the style of the existing modules:
  a header comment saying what the module is, `# SPDX-License-Identifier:
  MIT`, docstrings on public functions, `registry/defl` for definitions
  the agent should be able to evolve.
- Touch shared files (`nodecode/main.janet`, `turn.janet`, `provider.janet`,
  `gateway.janet`, `config.janet`, `PORTING.md`) only as much as wiring
  needs, and list every shared-file change in your report. Other ports run
  in parallel and will be merged.
- When a refused command in `main.janet`'s `unsupported` table becomes
  supported, remove it from that table and from the "Not ported" table in
  `PORTING.md`.

## Build and test (from `janet/`)
- `rm -f build/nodecode && jpm build` builds the executable.
- `janet test/run.janet` runs every test file in its own process;
  `janet test/run.janet NAME` runs files whose name contains NAME.
- Tests use `test/harness.janet` (`deftest`, `check`, a temp home,
  `mock-config`) and `test/mock.janet` (a scripted provider speaking all
  four dialects). Read an existing test such as `test/test-turn.janet`
  before writing yours.
- Add `test/test-<subsystem>.janet` covering the behavior you ported.
  The whole suite must pass before you finish.
- Janet 1.43.1 is installed in /usr/local. Imports are rooted at `janet/`
  (`(import /nodecode/util)`), so run everything from `janet/`.

## Finish
Commit your work on your branch with a clear message ending with:

    Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>
    Claude-Session: https://claude.ai/code/session_01QjDLbschKwaoacUkGfvcUD

Do not push. Report: files added/changed (shared files called out), what
was ported, anything not ported and why, and the test result line.
