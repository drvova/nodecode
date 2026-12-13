# Nodecode in Janet

A Janet port of Nodecode: a coding agent that evaluates code in its own
running image, evolves its definitions live, keeps what it learns in a git
history, and rolls back what fails. One executable embeds the Janet runtime
and needs no SBCL, Common Lisp, ASDF or Quicklisp. The Common Lisp source in
`../src` is the behavioral reference. `PORTING.md` maps one onto the other
and lists every difference.

## Install

Linux and macOS:

```sh
curl -fsSL https://github.com/drvova/nodecode/releases/latest/download/install.sh | sh
```

Windows, in PowerShell:

```powershell
irm https://github.com/drvova/nodecode/releases/latest/download/install.ps1 | iex
```

The installers (`tools/install.sh`, `tools/install.ps1`) read the latest
[release](https://github.com/drvova/nodecode/releases/latest), check the
archive against its published sha256, and lay it out the way the build's own
update expects: `~/.local/share/nodecode/<label>/` with a `current` link and
`~/.local/bin/nodecode` on Linux and macOS, `%LOCALAPPDATA%\Programs\nodecode\<label>\`
with a `current` junction on the user PATH on Windows. An installed build
updates itself from the same releases (`nodecode update`, or `update.mode` in
the config); it polls every half hour, as GitHub serves no release feed.
Git is needed at run time (on Windows: `winget install --id Git.Git -e`).

| Variable | Does |
|---|---|
| `NODECODE_VERSION` | install this label (a commit's first nine hex digits) instead of the latest |
| `NODECODE_REPO` | install from another fork's releases (`owner/name`) |
| `NODECODE_BASE_URL` | install from another host (`https://` or `file://`) |
| `NODECODE_INSTALL_DIR` | lay releases out here |
| `NODECODE_NO_MODIFY_PATH=1` | Windows: leave the user PATH alone |

To uninstall: delete `~/.local/share/nodecode/` and `~/.local/bin/nodecode`
(Windows: `%LOCALAPPDATA%\Programs\nodecode\` and its user PATH entry);
delete `~/.nodecode/` only to remove your sessions and keys too.

### Releases

No version is written in the source: `nodecode/version.janet` works one out
from git when a build is made, and the TUI, `--version`, the web page and the
update all show it. A commit after the release `janet-vX.Y.Z` builds as
`X.Y.Z-janet.N.gLABEL` (N commits on, at LABEL), the tagged commit as
`X.Y.Z-janet`, and with no release tag yet `0.9.0-janet.N.gLABEL` (the
floor, `before-any-release`, the first bump counts from);
`NODECODE_VERSION` set at build time overrides it.

`.github/workflows/janet-release.yml` builds and lists a release. Run it
(Actions > Janet release > Run workflow) with `release` set to `patch`,
`minor` or `major` and it bumps the newest `janet-v*` tag and lists the
commit under the new one; or push a tag yourself:

```sh
git tag janet-vX.Y.Z && git push origin janet-vX.Y.Z
```

It builds Linux x86_64 and arm64, macOS arm64 and x86_64 and Windows x86_64
(cross-built with mingw-w64, smoked under wine) on GitHub's runners, and
lists each archive with its sha256 sidecar and channel pointer, and both
installers. Linux x86_64 and Windows must build; the others are listed when
they do. Run with `release: none` it is a rehearsal that lists nothing.

## Build

Requirements: Janet 1.43.1 (tested; `tools/build-runtime.sh` builds it) with `jpm`, a C compiler, and OpenSSL 3 headers
and static archives (`libssl.a`, `libcrypto.a`). Git is needed at runtime,
for the layer, cells and generations.

```sh
cd janet
tools/build-runtime.sh /usr/local   # Janet at the pinned commit, patches/ applied
jpm build                  # build/nodecode, OpenSSL linked statically
build/nodecode doctor      # TLS, git, the home
jpm install                # optional: put nodecode on PATH
```

| Platform | Recipe | Status |
|---|---|---|
| Linux x86-64 (glibc) | `jpm build` | Built and tested. Dynamic deps: libc, libm only |
| Linux ARM64 | `jpm build` | Same recipe; not built here |
| Linux, shared OpenSSL | `NODECODE_SSL=shared jpm build` | Built and tested |
| macOS (x86-64, ARM64) | `NODECODE_SSL_PREFIX=$(brew --prefix openssl@3) jpm build` | Recipe only; untested |
| Windows x86-64 (MSVC) | `set NODECODE_SSL_PREFIX=C:\Program Files\OpenSSL` then `jpm build` | Recipe only; untested |
| Windows x86-64, cross-built on Linux (mingw-w64) | `tools/build-windows.sh` (needs mingw-w64, and wine to build the image) | Built here; `janet test/run-wine.janet` runs the Windows test subset under wine (PORTING.md, "Windows") |

A fully static Linux binary (`-static`) is not the default: glibc's resolver
(`getaddrinfo`) needs NSS modules at runtime. Link against musl if you need
one.

`jpm build` rebuilds the executable whenever a file under `nodecode/` or
`cells/` changes.

The runtime is embedded in the executable, so build against the patched one:
`patches/janet-net-connect-gc-mark.patch` fixes a Janet defect that corrupts
the heap when a collection runs during a pending `net/connect` (see
PORTING.md). The port also guards against it in Janet (`util/connect`), so a
stock runtime is safe as well. Both configurations passed 30 stress runs.

## Run

```sh
build/nodecode                  # the full-screen TUI at a terminal; starts the organism if none runs
NODECODE_LINE_SHELL=1 build/nodecode   # the line-mode shell (also used when there is no terminal)
build/nodecode serve            # the organism, no shell
build/nodecode rpc              # JSON lines in and out
build/nodecode mcp              # an MCP tool server on stdio
build/nodecode acp              # an Agent Client Protocol agent (Zed, JetBrains)
build/nodecode -- "fix the failing test"
```

Configuration follows upstream's contract, in `~/.nodecode/config.jsonc`:

```jsonc
{
  "general": {"default_model": {"provider": "anthropic", "model": "claude-sonnet-5-5", "effort": "medium"}},
  "providers": {"anthropic": {"sdk": "anthropic", "base_url": "https://api.anthropic.com/v1"}},
  "failover": {"chain": [{"provider": "openai", "model": "gpt-5"}]}
}
```

Keys come from `NODECODE_API_KEY`, then the provider's `api_key` (a leading
`!` runs a command), then the provider's own file
`<home>/secrets/providers.<ID>.api_key`, then `auth.json`, then
`<ID>_API_KEY`, then the dialect's own variable (`ANTHROPIC_API_KEY`,
`OPENAI_API_KEY`, `GEMINI_API_KEY`). `nodecode secrets split` moves every
`api_keys` entry of `auth.json` into such a file (0600, in a 0700 folder);
`--dry-run` says what would move, and `nodecode secrets list` names the
files, never a value (the `secrets` command is offered, as upstream, only
in a build with `--sandbox` turned on: see PORTING.md, "The OS jail"). `NODECODE_PROVIDER`, `NODECODE_MODEL`,
`NODECODE_ENDPOINT` and `NODECODE_REASONING_EFFORT` override the configured
model.

## Self-modification

The model has one tool, `eval`, which runs Janet in the organism's own
environment.

```janet
(defn greet [who] (string "hello " who))    # live at once; held until it has run once
(hook 'greet :shout (fn [next who] (string/ascii-upper (next who))))
(revert 'greet)                             # the previous definition, live
(define-cell greeter
  :tool ["greet" "Greet someone." {"type" "object"} (fn [input ctx] (greet (input "who")))])
```

- Every evolvable definition is reached through a ref the registry owns, so
  replacing one reaches compiled closures (`nodecode/registry.janet`).
- Changes are transactional and journaled. A definition that fails on its
  first run is rolled back.
- What survives is written to the layer, a git repository under the home,
  and sealed into numbered generations: `nodecode generations`,
  `nodecode rollback N`.
- A restart replays the layer, so the organism comes back as it was.
- Code that must not run with the organism's authority runs in a separate
  worker process, its capabilities dropped by Janet's `sandbox`
  (`nodecode/sandbox.janet`). Configure it with `"eval": {"isolation": "worker"}`.

## Cells

A cell is a folder holding `cell.jdn` (its manifest: name, version,
`requires`, `depends`, config) and `cell.janet`. Cells register tools,
commands, providers and hooks, and are loaded and unloaded live:

```sh
nodecode add ./my-cell      # or a git URL, or a bundled name: guard, cron, mcp,
                            # web, link, channel-kit, channel-telegram,
                            # channel-slack, channel-discord, board, goal,
                            # qa, team,
                            # experience, prs, template, websearch,
                            # cyber-security, chrome, context
nodecode cells
nodecode remove my-cell
```

## Tests and benchmarks

```sh
janet test/run.janet              # the whole suite
janet test/run.janet turn cli     # some of it
janet bench/bench.janet --name janet --bin build/nodecode --runs 20
```

The suite runs against a local mock provider that speaks all four wire
dialects. It needs no network and no keys. For benchmark methodology and
results, see `PORTING.md`.

## License

MIT, like upstream. See `LICENSE` and `NOTICE`.
