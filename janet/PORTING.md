# Porting notes: Common Lisp → Janet

The Common Lisp implementation (`../src`, version 0.1.23) is the behavioral
reference. This file maps each upstream subsystem to the Janet code that
replaces it, says how the guarantees carry over, and lists everything that
behaves differently or is not ported.

## Architecture map

| Upstream (`src/`) | Janet (`janet/nodecode/`) | Notes |
|---|---|---|
| `cli/entry.lisp`, `lib/verbs.lisp` | `main.janet` | Same verbs and flags for what is ported (see "Not ported") |
| `cli/rpc.lisp` | `rpc.janet` | JSON lines; `--cursor N` resumes a session's frames |
| `cli/mcp.lisp` | `mcp.janet` | MCP over stdio; the organism as one tool |
| `cli/acp.lisp` | `acp.janet` | Agent Client Protocol over stdio; see "Differences" |
| `client/` | `client.janet` | Find, start and attach to the organism serving a home |
| `gateway/gateway.lisp`, `protocol.lisp`, `control.lisp`, `observe.lisp` | `gateway.janet` | One local server: JSON-lines TCP, WebSocket, HTTP GET. Token auth, read-only and guest scopes |
| `engine/turn.lisp`, `session/` | `turn.janet` | Sessions, the agent loop, steer, queue, withdraw, cancel |
| `engine/context.lisp`, `working-context.lisp`, `session/recall.lisp` | `context.janet` | System prompt, AGENTS.md, budget eviction, recall |
| `engine/provider.lisp`, `engine/providers/*` | `provider.janet` | The four dialects: anthropic, openai-completions, openai-responses, google |
| `engine/loop-guard.lisp` | `loop-guard.janet` | Same three loop shapes and thresholds, `providers.<id>.loop_guard` |
| `engine/cache-warming.lisp` | `cache-warming.janet` | Same policy and `cache_warming.mode`; prices from the models.dev disk cache (`catalog.janet`) |
| `engine/exec.lisp`, `engine/shell.lisp` | `exec.janet` | The `eval` tool, `sh`, `edit`, `write-file`, `look`, background evals |
| `engine/image/` (`image-fit.lisp`, `gif.lisp`, `webp.lisp`), the PNG and JPEG codecs upstream takes from chipz, salza2 and cl-jpeg | `image/fit.janet`, `image/zlib.janet`, `image/jpeg.janet`, `image/gif.janet`, `image/webp.janet`, `image/media.janet` | `look` fits an image to provider limits as upstream does. Inflate and deflate are Janet (deflate writes fixed Huffman, as salza2 does). JPEG is also decoded in Janet (baseline and progressive, libjpeg-exact), where upstream sends JPEGs it must shrink through a transcoder |
| `term/image.lisp`, `term/raster.lisp`, the probe and choice in `tui/view.lisp`, `tui/frame.lisp` | `image/term.janet` | Kitty graphics, sixel, half blocks, sextants and octants; the line-mode shell draws a `look`'s image at the cursor |
| `organism/evolve.lisp`, `organism/hook.lisp` | `evolve.janet`, `registry.janet` | See "Self-modification" |
| `organism/cells.lisp`, `cell-dsl.lisp`, `made-cells.lisp` | `cells.janet`, `semver.janet` | Manifests, dependencies, versions, hot load and unload |
| `organism/generation.lisp` | `generations.janet`, `layer.janet`, `git.janet` | Sealed generations in git; rollback |
| `organism/profile.lisp`, `lib/paths.lisp` | `paths.janet` | Homes and profiles |
| `lib/config.lisp` | `config.janet` | `config.jsonc`, `auth.json`, the same keys |
| `lib/json.lisp` | `json.janet` | JSON and JSONC |
| `lib/openssl.lisp`, `lib/dial.lisp` | `native/ncsys.c`, `http.janet`, `sys.janet` | TLS through memory BIOs; HTTP/1.1, CONNECT proxies, SSE |
| `engine/provider-websocket.lisp`, websocket-driver | `provider-websocket.janet`, `websocket.janet` | nodecode.ai's chat lane over one WebSocket (deltas, fallback to HTTPS + SSE); an RFC 6455 client over the same transports, framing shared with the gateway |
| `session/checkpoint.lisp`, the turn tree of `session/lifecycle.lisp`, the gateway's navigation | `checkpoint.janet` | Turn tree, movable head, undo/redo/rewind, captures, the `/checkpoints` routes |
| `session/snapshot.lisp` | `snapshot.janet` | Shadow-git workspace store: capture, anchor, hash-guarded restore, diff documents |
| `store/` | `store.janet` | Append-only event log with an ownership lock |
| `gateway/sandbox.lisp` | `home-sandbox.janet` | The sandboxed home's mark (`<home>/sandbox/jailed.json`), the unjailed launches it refuses, `sandbox review` and `sandbox release` |
| `gateway/secrets.lisp`, the secret-file tier of `engine/provider.lisp` | `secrets.janet` | One 0600 file per API key under `<home>/secrets/`; `secrets split`, `secrets list` |
| (none) | `sandbox.janet` | Isolated eval: a separate worker process with capabilities dropped |
| `gateway/background.lisp`, `lanes.lisp` | `tasks.janet` | Supervised fibers, bounded parallelism, timeouts |
| `tui/`, `term/` | `shell.janet`, `stdin.janet` | A line-mode shell, not the full-screen TUI |
| `import/` | `import/*.janet` | `nodecode import`: another agent's home read into this one; see "Import" under Differences |
| `tui/account-login.lisp`, the account rows of `tui/commands/accounts.lisp` | `account.janet` | `login`, `logout`, `machine link`: the machine-link protocol, the grant saved, the meter; see "Account" under Differences |
| `organism/update.lisp`, `tools/install/install.sh` (the layout) | `update.janet` | `update`: the channel's pointer, sha256-checked staging, `current` swapped with rollback, the hold, the poller and feed; see "Update" under Differences |
| `gateway/observe.lisp` (request timings, usage rollups, turn spans, model history) | `usage.janet` | The same projections as an append-only journal; see "Usage" under Differences |

## How the guarantees carry over

**Late binding.** SBCL redefines a function in place, and every caller sees
the new definition. Janet binds a `def` at compile time, so a closure keeps
calling the old value. Every evolvable definition is therefore a `var` whose
binding holds a ref that the registry owns. Shipped modules declare these
with `defl`, and the eval environment shares the same binding tables. A
redefinition by the agent reaches shipped callers at once.
`test/test-registry.janet` checks this through closures, hooks and reverts.

**Transactions and rollback.**
- Each registry change is journaled. A failed transaction replays its undo
  journal.
- A redefinition of a function that is on the stack of a running turn
  is held. It goes live at once but is kept only after it has returned once;
  if it raises, the previous body comes back.
- An arity change that would break a held caller is refused.
- The floor (store, loader, lock) refuses redefinition once boot completes.

**Persistence.**
- Kept definitions, hooks and cell state go to the layer: one file per name
  in a git repository under the home.
- Generations seal the layer and the cell set as git commits;
  `nodecode rollback N` restores one.
- A fresh process replays the layer, which `test-cells` and `test-cli` check
  across real restarts.
- Upstream also saves whole SBCL heap images (`heap-image.lisp`,
  `snapshot`). Janet cannot save its heap, so the layer replay is the only
  restore path.

**Trust boundary.**
- In-process eval has the organism's authority, exactly as upstream: the
  agent is the operator's agent.
- Untrusted code runs through `sandbox.janet` in a separate worker process.
  The worker starts from a fresh environment with a scrubbed process
  environment, and calls Janet's `sandbox` before it reads a form. That
  drop is enforced in C and cannot be undone.
- The worker runs under `ulimit -v` and a wall-clock deadline.
- The policies are:
  - `pure`: no fs, net, subprocess, ffi or env.
  - `readonly`: pure, but may read files.
  - `offline`: files and subprocesses, no network.
  - `none`: state isolation only.
- `"eval": {"isolation": "worker"}` sends every eval there.
- Gateway guests (see below) always run in a worker under
  `gateway.guest_policy` (default `pure`).
- The sandbox does not drop OS privileges. With `offline`, a worker can
  still write anything the user can.

**Concurrency.**
- Every session, turn, provider stream, tool call and client connection is
  a fiber on Janet's event loop.
- Tool calls of one round run in parallel, `turn.parallel_tools` at a time
  (default 4).
- Each provider stream runs under an idle watchdog
  (`stream_idle_timeout_ms`) and a total deadline.
- Cancel reaches a stream or a running eval at its next yield.
- A looping attempt (`loop-guard.janet`: an exact cycle, near-duplicate
  paragraphs, or a stall that only reshuffles recent wording) fails as a
  provider-contract failure, as upstream's: it is sealed as a
  `turn.attempt_voided` fact, retried on the stream budget
  (`stream_max_retries`, default 5) with a `turn.provider_retry` of scope
  `provider_contract`, and a spent budget goes to the failover chain.
  `turn.provider_retry` carries upstream's keys (`attempt`, `scope`,
  `stream-attempt`, `request-retries-used`, `status`, `delay-seconds`,
  `detail`, `provider`, `model`).
- Cache warming (`cache-warming.janet`) arms one warmer per session after
  each round that placed cache breakpoints; a timer fiber repeats the
  request with `max_tokens` 1 at nine tenths of the entry's lifetime when
  the expected saving is at least five cents, and records the refresh as a
  `side_call.usage` fact, purpose `cache_warming`. The price and the loop
  guard's model family come from the models.dev catalog, kept as upstream
  keeps it: a disk cache (`NODECODE_MODELS_CATALOG`, else
  `~/.cache/nodecode/models.dev/api.json`) that a read finds absent or
  older than an hour refreshes in a background fiber, at most once per five
  minutes, replaced only by an atomic rename of a body that parses as a
  JSON object. `NODECODE_MODELS_CATALOG_URL` names another source; empty
  disables the fetch. Until a copy exists a warmer stands down as
  unprofitable and the family comes from the model id.
- Blocking work runs in child processes: `sh`, git, and the sandbox worker.
  A tty's stdin is read on an OS thread.
- Backpressure: each client's outbox is bounded and drops a slow client
  rather than stall the organism. Prompts queue behind the running turn.
- Supervision: `tasks.janet` logs and contains a fiber's failure without
  taking the organism down.

## Wire protocol

Gateway frames and stored events use upstream's shapes, which were captured
from the reference build:
- `turn.input_committed` comes before `turn.started`.
- `assistant_message_completed` carries an assistant message with
  `tool_calls`.
- `turn.usage` uses kebab-case token counts.
- `tool_call_started` and `tool_result` are keyed by `call-id` and
  `tool-name`.
- `turn.completed` carries `turn-number` and `message-count`.
- `item_delta` streams `text`, `reasoning`, and `tool_call` with its
  accumulated arguments.

Eval results match upstream's format:
- One form answers with its bare value.
- Several forms print their output, then one `=> value` per form.
- A failure names the forms that stand and those not run:
  `ERROR in form 2 of 3 (form 1 evaluated and stands: 2; form 3 not evaluated): boom`.

The values themselves print as Janet, not Lisp: `nil` rather than `NIL`, and
`"ab"` with Janet's escapes.

## Differences

- **Language of self-modification.** The agent writes Janet, not Common
  Lisp. The system prompt and tool docs say so. Lisp-specific helpers
  (`describe`, `apropos`, CLOS inspection) are replaced by `index`, `help`,
  `definition-text` and `definition-location`.
- **Shell.** A line-mode shell (prompt, streamed answer, tool lines, Ctrl-C
  cancels the turn) replaces the full-screen TUI with its composer, lanes
  and dialogs. Inline images use upstream's protocols and sizing, but are
  written once at the cursor as the image a `look` attached reaches the
  turn, rather than placed in a frame that redraws them; images an answer
  names (`![alt](path)`) and images pasted into a prompt are not drawn.
- **Store.** An append-only JSONL event log (`history.jsonl`) with a
  crash-safe tail repair and an OS file lock. Upstream keeps events in SQLite
  (`history.db`) alongside request timings, usage rollups and spans. Janet
  has no SQLite binding, and adding one would be C beyond what TLS needs.
  Sessions, cursors and replay behave the same. The on-disk format differs,
  and upstream homes are not read. The timings, rollups and spans are a
  journal beside the log (see "Usage").
- **Gateway guests.**
  - A token that is neither the operator's nor read-only is a guest.
  - Guests see and touch only the sessions they own, in a folder of their
    own.
  - They get only the tools in `gateway.guest_tools`, and their evals run
    isolated.
  - They cannot use admin, shutdown, `run_command` or reports.
  - Upstream's guest scoping lives in `gateway/control.lisp`; this port
    enforces it in `may-touch?`.
- **ACP front end.** `nodecode acp` rides gateway connections where
  upstream also calls HTTP control routes: the model catalog and the cells'
  slash commands come from the gateway's `list_models` and
  `list_commands`, a session's target from `get_state`. The organism has
  no question board (upstream's guard ask), so no
  `session/request_permission` is ever sent. A model or effort the client
  picks rides every `start_turn` it sends, since sessions have no route
  that re-pins their model. A prompt whose turn the organism no longer
  holds (a queued turn cancelled, or a turn lost when the organism died)
  is answered at once, since the Janet organism does not resume turns on
  boot. `session/list` has no `updatedAt`: the store keeps no update time,
  and sessions come most recently active first.
- **Checkpoints.**
  - Same facts and keys as upstream: `turn.started` carries `parent-turn-id`
    (envelope `schema_version` 2), `session.head_moved` carries `reason`,
    `boundary-kind`, `target-turn-id`, `previous-turn-id`, and
    `session.workspace_captured` carries `checkpoint-id`, `boundary-kind`,
    `turn-id`, `tool-call-id`, `tree-sha`, `pre-tree-sha`,
    `unavailable-reason`, `anchor-position`. Both are evidence: never
    replayed or streamed to clients.
  - `navigate_checkpoint` (target, boundary, checkpoint_id, restore_files,
    direction), `GET /api/gateway/sessions/ID/checkpoints[?limit=N]` and
    `.../checkpoints/CID/files`; the shell's `/undo`, `/redo` and
    `/tree [N [continue|rewind|files]]` (a numbered list, not a picker).
  - Upstream's per-session KV store, which a rewind folds back, does not
    exist here, so there is nothing to fold.
  - Captures run in the turn's fiber: the prompt's capture is not deferred
    behind the first provider request, and git calls have no walltime bound.
  - The workspace journal (`workspace-journal.lisp`) is a Windows
    `ReadDirectoryChangesW` feed that lets an unmoved workspace skip its
    walk. Off Windows upstream has none either and every capture walks; the
    port walks everywhere (it would need Win32 overlapped I/O, i.e. C).
  - Not ported: the batched one-process diff of the files route (each tree
    is diffed by its own git call, same answer), the repack lane, and the
    closing of a detached background shell's window (Janet's background
    evals carry no `background_shell` result metadata).
- **Heap images and warm start.** No `snapshot`, `snapshots`, `warm`,
  `warm-dump` or `trial` (they depend on SBCL's `save-lisp-and-die`). Cold
  start is fast enough that warm images buy little; see the benchmarks.

- **Import.** `nodecode import [WORLD] [--source PATH] [--only KINDS]
  [--dry-run] [--overwrite] [--keep-running] [--yes]` reads the same
  sixteen worlds (`import/worlds.janet`) with the same shape readers; TOML,
  YAML and `.env` are read in pure Janet. It previews, asks at a terminal,
  and lands on `--yes`; an organism serving the home runs it (admin op
  `import`), otherwise the command holds the store's lock. Where this port
  has no runtime for a kind, the kind still lands where it would be read:
  - MCP servers land in `mcp.servers` turned off, and bots in
    `channels.<platform>` (token in `secrets/`, 0600), since this build
    runs no MCP client or channel adapter.
  - A foreign gateway polling the same bot is detected (systemd unit or
    `/proc`) but never stopped: its bot lands off. `--keep-running` is
    accepted and is what always happens; no takeover, no watch that hands
    a held bot over.
  - Cron jobs land in the `cron` cell's `cron.jobs` when they run every N
    minutes, hours or days; a cron expression, a one-time run or a paused
    job is named and left, and a job's model is not carried.
  - Memories and skills land as knowledge `.md` files (one commit per run);
    a skill library is linked into the `linked-skills` cell, read where it
    is. Keys land in `auth.json` as `api_keys.<id>`.
  - Sessions are recorded into the JSONL store on their own clock.
  - Hermes's and OpenCode's SQLite stores are read through `python3`'s
    `sqlite3`; with no `python3` the report says so in a note.
  - Not ported: the `usage` and `standing` kinds (no knowledge-use ledger,
    no pinned harness sections here), the HTTP `/api/import` route and its
    stream, key verification, the setup walk's import screen, and the
    `/import --sources` / `--remove` listing of fetched repositories.

- **Account.** `nodecode login [--api]`, `logout` and `machine link [CODE]`
  speak upstream's protocol: `POST /api/link` (code, login, keys, host, os,
  arch, release), the poll `GET /api/link/<id>` with the poll secret as
  Bearer (linked, waiting, refused, expired, gone), `DELETE /api/link/<id>`
  on sign-out, `POST /api/link/<id>` for the machine's facts. The grant
  lands as upstream lands it: `auth.json` `api_keys.nodecode` and
  `api_keys.nodecode-free` (or their secret files once split),
  `machine_link`, `providers.nodecode` and `providers.nodecode-free`
  (`openai-completions` at the grant's base) and, while none is chosen,
  `general.default_model`. The refusals, the meter (`/usage` on the gate)
  and the sentences are upstream's.
  - `NODECODE_ACCOUNT_URL` names the account host (default
    `https://nodecode.ai`), so tests and mirrors stand in for it. A grant's
    API base must be https, or http on a loopback address (a local stand-in).
  - The line-mode shell has `/login` (the page and code printed; a notice
    when it lands), `/logout` and `/account` (the meter's lines) instead of
    the TUI's dialogs and footer badge. They are admin ops (`account-login`,
    `account-logout`, `account`); upstream's `POST /api/gateway/account/*`
    routes are not HTTP here since the gateway's HTTP is GET only.
    `GET /api/gateway/account[?fresh=1]` is served as upstream serves it.
  - `nodecode logout` goes through the organism serving the home when one
    runs, so its shells are told (`model_changed` with `account`), else
    signs out here, as upstream.
- **Update.** An upstream release is an SBCL image; a Janet release is the
  `nodecode` executable. The mapping:
  - The platform is `<arch>-<os>-janet` (`x86_64-linux-janet`), so a
    channel's pointer `<url>/<channel>-<platform>` and archive
    `nodecode-<label>-<platform>.tar.gz` (holding
    `nodecode-<label>-<platform>/nodecode`) never meet an SBCL build's.
  - The layout is install.sh's: `<root>/<label>/nodecode` with a `current`
    symlink and `base-url`; a build outside it updates nothing and says
    `jpm build` rebuilds it. `update.mode` (auto for an installed build,
    else off), `update.channel`, `update.check_minutes`, `update.url`,
    `update.feed` and `NODECODE_BASE_URL` are upstream's keys.
  - Staging and linking are done in Janet where upstream runs install.sh
    `--stage` / `--link`, by install.sh's rules. Staging checks the archive
    against its `.sha256` sidecar (as upstream;
    there is no signature, so no Ed25519 is needed) and refuses a release
    with none; it unpacks with `tar`, probes `nodecode --version` where it
    lies (install.sh probes `--help` for `usage: nodecode`), keeps the answer as `<label>/version`,
    and takes away a release that does not answer. Linking renames a fresh
    symlink over `current`, probes it, and points `current` back when it
    does not answer; old releases are pruned by upstream's rules. The hold
    is `<home>/release-pin`; `nodecode update VERSION` sets it, a bare
    `update` lifts it.
  - Nothing goes live in a running organism: a Janet executable has no
    definitions to load into one, so an update always runs at the next
    launch. The release this home last said lives in `<home>/release.json`
    (upstream keeps it in the store's `gateway` session state), and `GET /api/gateway/release` reads
    it. The organism's update is the admin op `update` (upstream's
    `POST /api/gateway/update`).
  - The poller and the release feed
    (`<host>/api/release/feed?pointer=...`, server-sent events) run as
    upstream's. Not ported: restart-when-idle (there is no hot image to
    restart into), Windows junctions, and hub cells' installs.
- **Usage.** Upstream projects the log into SQLite tables
  (`request_timings`, `usage_rollup`, `turn_spans`, model history). Here
  the same rows live in `<store>.usage.jsonl`: a schema line, then one line
  per change (`rollup`, `timing`, `span`, `model`, `attempt`), replayed at
  boot, folded forward from the log, compacted when it grows, and derived
  again from the log when it is missing or another store's. The rollup key
  is upstream's (bucket, session, model, provider, voided, priced, band,
  side). Readers and routes are upstream's: `GET /api/gateway/usage?range=`
  (`today`, `7d`, `30d`, `all`), `GET /api/gateway/models/frequent`, and
  the shell's `/usage [RANGE]` prints the usage read as text.
  - Each round records `turn.provider_request` (provider, model, `ttft-ms`,
    `stream-duration-ms`) as upstream does, and `turn.usage` now carries
    `cache-write-tokens` and a `cost_usd` priced from the models.dev
    catalog (`cost_known` false without a price).
  - Not ported: the activity and timeline reads of the dashboard (no
    dashboard here), and the TUI's /usage dialog and footer meter.

## Not ported

These upstream features are absent. Each is refused with a message rather
than silently ignored.

| Feature | Upstream | Why |
|---|---|---|
| Hot upgrade (`upgrade.lisp`), restart-when-idle | `organism/upgrade.lisp`, `update.lisp` | A Janet release is a whole executable: `update` links it for the next launch |
| `web` | `gateway/files.lisp` web client | The browser UI's assets are not part of this port |
| `--sandbox`, the OS jail (srt, bubblewrap, socat) | `gateway/sandbox.lisp`, `cli/entry.lisp` | Withheld upstream too: 0.1.23 ships `*offer-sandbox*` off and refuses `--sandbox` as an unknown option. Its mark, the refusal and `sandbox review`/`release` are ported |
| `snapshot`, `snapshots`, `warm`, `trial` | `organism/heap-image.lisp`, `launch.lisp` | Janet cannot save its heap |
| Channels (Slack and similar) | `tui/channel-setup.lisp` | Not ported |

## Native code

`native/ncsys.c` (about 300 lines) is the only C. Janet's core has TCP but no
TLS, and every model provider needs HTTPS. Pure-Janet TLS would mean
writing cryptography. OpenSSL is bound through memory BIOs, so all socket
I/O stays on Janet's event loop: nonblocking, cancellable and under ev
deadlines. The same library supplies SHA-1 (the WebSocket handshake),
SHA-256 (content keys) and the CSPRNG (tokens). File locks
(`flock`/`LockFileEx`) are here too, because Janet has no lock primitive.

OpenSSL is linked statically, so the Linux binary depends only on libc and
libm (`test-cli` checks this with `ldd`).

## A Janet runtime defect, its fix and its guard

Under concurrent load (8 clients streaming turns), the organism showed the
following symptoms:
- Corrupted gateway frames.
- Occasional segfaults in the collector, in `janet_mark_fiber` called from
  `janet_ev_mark`.
- A heap-use-after-free under AddressSanitizer.

AddressSanitizer and a core dump located the cause in Janet's own
`net_callback_connect` (`src/core/net.c`, present through 1.43.1 at commit
`a2c176e`):
- The collector calls each pending fiber's event callback with
  `JANET_ASYNC_EVENT_MARK`. The connect callback does not handle that event,
  so it falls through to its "socket became writable" code.
- `getsockopt(SO_ERROR)` reports no error for a connect still in flight, so
  the callback schedules the fiber as connected.
- That happens in the middle of the collection. Scheduling can `realloc` the
  task queue under `janet_ev_mark`, so tasks and the values they carry go
  unmarked and are freed while still queued.
- The connecting fiber also resumes before its socket is connected.

The port deals with it in two ways:
- `patches/janet-net-connect-gc-mark.patch` makes the callback return on the
  mark event, like the accept callbacks already do. `tools/build-runtime.sh`
  builds the pinned runtime with it.
- `util/connect` holds collection off while any connect is pending, so a
  binary built on a stock runtime is safe too. Allocation during the wait is
  bounded by a 1 GiB collection interval.

`mailbox.janet` dates from the hunt for this bug, when the symptom looked
like values lost in `ev/give`. It stays because it is the right shape for an
outbox: the producer never blocks, and the gateway bounds it per client.

### Stress results

`bench/bench.janet` drives 8 concurrent clients, each streaming 5 turns of
40 chunks. One run = the full bench at `--runs 5`, on the release binary.

| Runtime | Runs | Outcome |
|---|---|---|
| Janet 1.43.1 as released | 20 | 2 runs hung: the organism segfaulted in `janet_mark_fiber` |
| Same, looping until a core dump | until the first crash | Segfault, same site; the core shows the task queue marked past its tail |
| Same, AddressSanitizer build | 16 (stopped at the fault) | 1 hang, then the heap-use-after-free traced above |
| Patched runtime and `util/connect` | 30 | 0 hangs, 0 failures, 0 segfaults |
| Unpatched runtime, `util/connect` only (source run by a stock interpreter) | 30 | 0 hangs, 0 failures, 0 segfaults |


## Benchmarks

Every number below was measured by `bench/bench.janet` on one machine:
- Intel Xeon @ 2.10 GHz, 4 vCPU, 16 GB, Linux 6.18, otherwise idle.
- The Janet port as built here, against upstream 0.1.23 built with SBCL 2.6.8
  (`../src`, built from this checkout).

Both builds are driven the same way:
- Through `nodecode rpc`, the JSON-lines protocol both speak.
- Against a local mock provider (`test/mock.janet`, Anthropic dialect) that
  answers at once, so model time is zero and the numbers are the agent's
  own overhead.
- Answers never repeat a passage, because upstream's loop guard voids and
  retries a stream that does.

Upstream re-executes its organism from a warm heap image cached under
`~/.cache/nodecode/warm` once it has built one, so it is measured twice:
with that image present (its normal state) and cold (the cache removed
before the run).

The three configurations alternate, three rounds each, `--runs 20`. Each
cell is the median of the three rounds, with the range in brackets.

| Metric | Janet port | SBCL upstream, warm image | SBCL upstream, cold |
|---|---|---|---|
| Executable size (bytes) | 8,963,000 (8,963,000–8,963,000) | 96,613,672 (96,613,672–96,613,672) | 96,613,672 (96,613,672–96,613,672) |
| `--version` cold start, median of 10 (ms) | 7.9 (7.3–9.0) | 24.0 (20.6–24.7) | 23.2 (21.5–23.7) |
| Cold start to first rpc frame, organism boot included (ms) | 313 (310–314) | 405 (343–434) | 404 (337–421) |
| Idle organism RSS (KiB) | 9,860 (9,728–9,948) | 60,252 (59,264–61,060) | 60,904 (59,460–61,144) |
| Text turn, median of 20 (ms) | 15.8 (15.3–17.6) | 37.6 (32.8–40.0) | 36.3 (35.0–37.8) |
| Text turn, p95 (ms) | 30.1 (26.9–31.9) | 56.5 (54.2–78.9) | 61.0 (45.8–61.7) |
| Prompt to first streamed delta, median (ms) | 5.3 (5.0–5.7) | 23.7 (20.4–27.2) | 22.5 (20.1–22.6) |
| Turn with one eval round trip, median (ms) | 29.9 (29.3–30.4) | 81.3 (71.9–97.0) | 74.9 (73.8–90.0) |
| Concurrent throughput, 8 clients x 5 turns (turns/s) | 27.2 (27.1–27.5) | 18.5 (17.9–19.4) | 17.9 (16.4–18.7) |
| Concurrent wall time (ms) | 1,470 (1,456–1,475) | 2,165 (2,064–2,240) | 2,229 (2,140–2,439) |
| Peak organism RSS (KiB) | 18,256 (18,232–18,556) | 137,464 (137,148–142,552) | 137,364 (135,240–137,924) |
| Full GC inside the organism (µs) | 9,243 (6,302–13,631) | 24,000 (20,000–24,000) | 24,000 (20,000–36,001) |
| RSS after full GC (KiB) | 18,272 (18,248–18,400) | 83,492 (81,156–86,116) | 84,188 (83,800–84,316) |

Notes on these results:
- The upstream rounds were re-run after the Janet rounds, because the
  first pass measured upstream's `setsid` wrapper instead of its organism.
  Same machine and session; the three upstream configurations alternate.
- Upstream with and without a cached warm image measured the same within
  noise here: its organism did not start measurably faster from the
  image on this machine.
- SBCL's `get-internal-real-time` advances in 4 ms steps here, so its GC
  times are quantized.
- The mock answers in no time, so these are the agents' own overheads. A
  real provider adds hundreds of milliseconds to every turn, for both.
- The Janet port's turn latency depends on flushing each small frame
  (`net/flush`). Without it, frames waited on delayed ACKs: the text turn
  took 66 ms and the first delta 61 ms.


How each number is taken:
- **Cold start**: `--version` ten times. The first rpc frame times a fresh
  home: rpc starts the organism, which boots and answers.
- **Idle RSS**: `/proc/PID/status` of the organism, three seconds after its
  first frame. Peak RSS is `VmHWM` after the concurrent phase.
- **Turns**:
  - A text turn runs from sending `start_turn` to `turn.completed`, two
    warm-up turns discarded.
  - First delta is the first `item_delta`.
  - An eval turn is two model requests around one `(+ 1 2)` evaluation.
- **Concurrent**: 8 clients run 5 turns each at once. Each answer streams
  40 chunks 5 ms apart, so a turn streams for at least 200 ms and 40 turns
  serialized would take 8 s.
- **GC**: a full collection timed inside the organism by its own eval
  (`(gccollect)` in Janet, `(sb-ext:gc :full t)` in SBCL), then RSS.

Reproduce with:

    janet bench/bench.janet --name janet --bin build/nodecode --runs 20
    janet bench/bench.janet --name lisp --bin PATH/TO/nodecode --lang lisp --runs 20

