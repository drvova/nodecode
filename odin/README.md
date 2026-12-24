# Nodecode in Odin

A port of Nodecode from Common Lisp to [Odin](https://odin-lang.org), in
progress. The Lisp under `../src` stays the reference until this matches it.
[PORTING.md](PORTING.md) says what is ported, what differs and what comes next.

The agent's one tool, `eval`, compiles Odin and runs it inside the live
process. What it defines is kept, one file per definition, and is there at the
next start.

## Build and test

Needs Odin (built and tested with `dev-2026-12`, commit `dfb805bc`), a linker,
git, and Python 3 for the end-to-end test. Linux x86-64 is the only platform
it has run on.

```sh
just odin-build     # odin/build/nodecode-odin
just odin-test      # every package's tests, then the built binary against a scripted provider
```

Odin is a run-time need too: evaluating code runs the compiler. Set
`NODECODE_ODIN` when `odin` is not on the PATH.

## Run

It reads the same `~/.nodecode/config.jsonc` and `auth.json` as the Lisp build:

```jsonc
{ "general": { "default_model": { "provider": "anthropic", "model": "MODEL", "effort": "high" } } }
```

```sh
odin/build/nodecode-odin doctor          # checks the home, the compiler and the model's settings
odin/build/nodecode-odin                 # the line shell
echo "a prompt" | odin/build/nodecode-odin
```

What it writes is under `~/.nodecode/odin/` and `~/.cache/nodecode/odin/`. It
never writes a file the Lisp build owns.
