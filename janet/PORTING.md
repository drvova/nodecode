# Porting notes: Common Lisp → Janet

The Common Lisp implementation (`../src`, version 0.1.23) is the behavioral
reference. This file maps each upstream subsystem to the Janet code that
replaces it, says how the guarantees carry over, and lists everything that
behaves differently or is not ported.

## Architecture map

| Upstream (`src/`) | Janet (`janet/nodecode/`) | Notes |
|---|---|---|
| `cli/entry.lisp`, `lib/verbs.lisp` | `main.janet`, `verbs.janet`, `launch-args.janet` | Upstream's verb and option tables, per-verb help, "did you mean" and refusals; the launch options (`--provider`, `--model`, `--effort`, `@FILE`, `--prompt-file`, piped stdin). The verb table adds this port's own verbs (see "Differences", Launch) |
| `cli/rpc.lisp` | `rpc.janet` | JSON lines; `--cursor N` resumes a session's frames |
| `cli/mcp.lisp` | `mcp.janet` | MCP over stdio; the organism as one tool |
| `cli/acp.lisp` | `acp.janet` | Agent Client Protocol over stdio; see "Differences" |
| `client/` | `client.janet` | Find, start and attach to the organism serving a home |
| `gateway/gateway.lisp`, `protocol.lisp`, `control.lisp`, `observe.lisp` | `gateway.janet` | One local server: JSON-lines TCP, WebSocket, HTTP routes (see "Web and link"). Token auth, read-only and guest scopes |
| `engine/turn.lisp`, `session/` | `turn.janet` | Sessions, the agent loop, steer, queue, withdraw, cancel |
| `engine/context.lisp`, `working-context.lisp`, `session/recall.lisp` | `context.janet` | System prompt, AGENTS.md, budget eviction, recall; the working-context edit named by seq (`(context :drop :keep :note)`, the `[seq N]` line, `context.edited`) |
| `engine/provider.lisp`, `engine/providers/*` | `provider.janet`, `catalog.janet`, `http.janet` | The four dialects: anthropic, openai-completions, openai-responses, google; the output cap, request controls, per-model capability (window, output limit, effort ladder), provider listings, local runtimes, catalog providers, per-provider proxies. See "Provider wire" under Differences |
| `engine/loop-guard.lisp` | `loop-guard.janet` | Same three loop shapes and thresholds, `providers.<id>.loop_guard` |
| `engine/cache-warming.lisp` | `cache-warming.janet` | Same policy and `cache_warming.mode`; prices from the models.dev disk cache (`catalog.janet`) |
| `engine/exec.lisp`, `engine/shell.lisp` | `exec.janet` | The `eval` tool, `sh`, `edit`, `write-file`, `look`, background evals |
| `gateway/gateway.lisp` (the background-exec seam), `session/lifecycle.lisp` `record-background-shell-exit` | `execs.janet` | An eval's live `session_background_process_updated` frames, the subscribe snapshot, the backgrounding handoff and the durable exit fact |
| `engine/provider.lisp` (the auxiliary target, the deciders, effort routing) | `side.janet` | The auxiliary model (`general.auxiliary_model`), side calls (`side_call.usage`), the decider seat (`general.decider_model`), its `/v1/systemone` ask, and effort auto (the decider picks each turn's rung over the one ladder this port has, while effort picks are checked against the target's own ladder; a failure falls back to the default and stands as the `effort-auto` notice) |
| `engine/image/` (`image-fit.lisp`, `gif.lisp`, `webp.lisp`), the PNG and JPEG codecs upstream takes from chipz, salza2 and cl-jpeg | `image/fit.janet`, `image/zlib.janet`, `image/jpeg.janet`, `image/gif.janet`, `image/webp.janet`, `image/media.janet` | `look` fits an image to provider limits as upstream does. Inflate and deflate are Janet (deflate writes fixed Huffman, as salza2 does; the build deflates its packs with dynamic Huffman codes, `zlib/deflate-packed`). JPEG is also decoded in Janet (baseline and progressive, libjpeg-exact), where upstream sends JPEGs it must shrink through a transcoder |
| `term/image.lisp`, `term/raster.lisp`, the probe and choice in `tui/view.lisp`, `tui/frame.lisp` | `image/term.janet` | Kitty graphics, sixel, half blocks, sextants and octants; the line-mode shell draws a `look`'s image at the cursor |
| `organism/evolve.lisp`, `organism/hook.lisp` | `evolve.janet`, `registry.janet` | See "Self-modification" |
| `organism/cells.lisp`, `cell-dsl.lisp`, `made-cells.lisp` | `cells.janet`, `semver.janet` | Manifests, dependencies, versions, hot load and unload; `:expose` binds a cell's functions in the eval environment, `:help` adds a `(help :TOPIC)` topic |
| cells hub `tools/nodecode-mcp` (nodecode-ai/cells, MIT) | `cells/mcp/` | The MCP client: `mcp.servers` over stdio or streamable HTTP, `mcp/SERVER/TOOL` wrappers, `(mcp/...)` verbs, `/mcp`, the tool cache and primer, OAuth sign-in (`oauth.janet`: discovery, dynamic client registration or a client metadata document, PKCE with a loopback listener or a pasted address, the token store `mcp/oauth.json` and its refresh), `/api/mcp` and `/api/mcp/catalog` |
| cells hub `tools/nodecode-cron` (nodecode-ai/cells, MIT) | `cells/cron/` | Scheduled prompts: every N, clock times, cron expressions, one-time runs, checks, pause after failures, reports to the origin session, `(cron/...)` verbs, `/cron`, `/api/cron/jobs`; the wake (`wake.janet`: `(cron/wake)`, `(cron/wake-next)`, `/wake`, its gates, observe level, spend and sources) |
| cells hub `tools/nodecode-context` (nodecode-ai/cells, MIT) | `cells/context/` | The standing skill for the working-context editor, in every session's harness block |
| `organism/generation.lisp` | `generations.janet`, `layer.janet`, `git.janet` | Sealed generations in git; rollback |
| `organism/profile.lisp`, `lib/paths.lisp` | `paths.janet` | Homes and profiles |
| `lib/config.lisp` | `config.janet` | `config.jsonc`, `auth.json`, the same keys |
| `lib/json.lisp` | `json.janet` | JSON and JSONC |
| `lib/openssl.lisp`, `lib/dial.lisp` | `native/ncsys.c`, `http.janet`, `sys.janet` | TLS through memory BIOs; HTTP/1.1, CONNECT proxies, SSE |
| `engine/provider-websocket.lisp`, websocket-driver | `provider-websocket.janet`, `websocket.janet` | nodecode.ai's chat lane over one WebSocket (deltas, fallback to HTTPS + SSE); an RFC 6455 client over the same transports, framing shared with the gateway |
| `session/checkpoint.lisp`, the turn tree of `session/lifecycle.lisp`, the gateway's navigation | `checkpoint.janet` | Turn tree, movable head, undo/redo/rewind, captures, the `/checkpoints` routes |
| `organism/heap-image.lisp`, `image-save.lisp`, `images.lisp` | `freeze.janet`, `images.janet` | Snapshots: the organism's state frozen with `marshal` against a dictionary of the shipped program; see "Snapshots and warm images" |
| `organism/launch.lisp` | `launch.janet` | `trial`, and the warm launch cache (`warm`, `warm-dump`) |
| (none) | `lazy.janet`, `slot.janet` | Code the built image carries packed and unpacks on first use: the full-screen TUI, and the slots -- the modules eager ones reach only when called (the import walk behind `import/entry.janet`, the JPEG, GIF and WebP decoders, the ACP agent), deflated; see "Launch cost" under Benchmarks |
| `session/snapshot.lisp` | `snapshot.janet` | Shadow-git workspace store: capture, anchor, hash-guarded restore, diff documents |
| `store/` | `store.janet` | Append-only event log with an ownership lock |
| `gateway/sandbox.lisp`, the `--sandbox` wiring of `cli/entry.lisp`, `client/client-boot.lisp` and `client/client-update.lisp` | `jail.janet` (a slot), `client.janet` | `nodecode --sandbox`: the organism in srt's jail, the shell outside it; behind `offer-sandbox`, off as upstream. See "The OS jail (`--sandbox`)" |
| `gateway/sandbox.lisp` | `home-sandbox.janet` | The sandboxed home's mark (`<home>/sandbox/jailed.json`), the unjailed launches it refuses, `sandbox review` and `sandbox release` |
| `gateway/secrets.lisp`, the secret-file tier of `engine/provider.lisp` | `secrets.janet` | One 0600 file per API key under `<home>/secrets/`; `secrets split`, `secrets list` |
| (none) | `sandbox.janet` | Isolated eval: a separate worker process with capabilities dropped |
| `gateway/background.lisp`, `lanes.lisp` | `tasks.janet` | Supervised fibers, bounded parallelism, timeouts |
| `gateway/background.lisp` (the gateway unit, `gateway on/off/restart/status/logs/run`), `keep-running` of `gateway/gateway.lisp` | `background.janet`, `organism.janet`, `main.janet` | This home's organism kept running by systemd (a user unit), launchd (a LaunchAgent) or, on Windows, the Task Scheduler (a logon task); see "Background gateway" |
| `term/` (terminal, program, screen, input, render, width, message) | `term/*.janet` | Raw mode and the size through termios and TIOCGWINSZ (ncsys.c's posix-native-tty block), on Windows through the console's modes and screen buffer, its keys read as input records (win32-input-mode); the Elm program loop on fibers; the cell diff painter |
| `session/workspace-journal.lisp` | `workspace-journal.janet` | Windows only: a `ReadDirectoryChangesW` epoch per workspace, so an unmoved one skips its capture's walk |
| (none: this port's own) | `ui/*.janet` | The UI library the TUI draws with: text measure and wrap, styles and SGR, the cell canvas and its borders and washes, a box layout, list, field, key hints, hit regions, toasts, progress and tables; pure Janet, packed with the TUI. See `docs/ui.md`; `examples/ui-gallery.janet` shows it |
| `tui/` core (model, view, frame, paint, theme, keys, mouse, editor, composer, status, timestamps, history, connection, fact-block, `transcript/`) | `tui/*.janet`, `tui/transcript/*.janet` | The full-screen TUI, the default at a terminal; see "Full-screen TUI" |
| `tui/slash.lisp`, `tui/commands/`, `tui/history.lisp`'s dialogs | `tui/slash.janet`, `tui/commands.janet` | The slash catalog, its dropdown and Tab completion, Enter's dispatch and each command's typed-alone dialog; a command with no dialog runs the line shell's handler (`shell.janet`), which stays the front end behind `NODECODE_LINE_SHELL=1` and whenever stdout is not a terminal |
| `tui/commands/cell-control.lisp`, `open-effect.lisp` | `tui/cell-control.janet`, `tui/open-effect.janet` | A cell command run at the gateway: its trigger character, the draft it reads, the effects its answer carries and the dialog it carries opened as a picker; see "Cell command answers" |
| `tui/commands/tree.lisp` | `tui/tree.janet` | `/tree`: the checkpoints as the metro, folded by turn, the files chrome and the confirm stage |
| `tui/dialog.lisp`, `tui/sheet.lisp` | `tui/dialog.janet`, `tui/sheet.janet` | The docked picker (search, tabs, checklists, input fields, the Answer picker) and the sheet in the middle of the window, with a generic list sheet |
| `tui/cells-sheet.lisp`, `tui/generations.lisp`, `tui/settings-sheet.lisp` | `tui/cells-sheet.janet`, `tui/settings-sheet.janet` | `/cells`, `/generations`, `/settings` (narrowed; see "Full-screen TUI") |
| `tui/models-wizard.lisp`, `tui/setup.lisp` | `tui/models.janet`, `tui/setup.janet` | The connect wizard (key checked, saved in `auth.json`), `/models`, the effort ladder, `/setup` and `nodecode setup` |
| the theme catalog of `tui/theme.lisp`, `resources/config/themes/` | `tui/themes.janet`, `tui/themes.json` | Every bundled theme, `themes.jsonc` overlays, the selection file, `/themes` |
| (the web board's question cards) | `tui/questions.janet` | The organism's open questions as a picker in the TUI |
| `import/` | `import/*.janet` | `nodecode import`: another agent's home read into this one; see "Import" under Differences |
| `gateway/files.lisp`, `rows.lisp`, `activity.lisp`, the HTTP routes of `control.lisp`, `settings.lisp` the web page calls | `api.janet`, `rows.janet`, `gateway.janet` | The gateway's HTTP routes for the web page; see "Web and link" under Differences |
| cells hub `rooms/nodecode-web` (`cell.lisp`, `tasks.lisp`, `page/`), the `web` verb | `cells/web/`, `main.janet` | The browser page, verbatim, and its Board |
| cells hub `rooms/nodecode-link` (`package`, `pair`, `line`, `proxy`, `qr`, `cell.lisp`, `page/`) | `cells/link/` | This machine's page through a relay |
| `tui/account-login.lisp`, the account rows of `tui/commands/accounts.lisp` | `account.janet`, `tui/account-login.janet`, `tui/account-meter.janet`, `tui/usage-dialog.janet` | `login`, `logout`, `machine link`: the machine-link protocol, the grant saved, the meter; see "Account" under Differences |
| `organism/update.lisp`, `tools/install/install.sh` (the layout) | `update.janet` | `update`: the channel's pointer, sha256-checked staging, `current` swapped with rollback, the hold, the poller and feed; see "Update" under Differences |
| `organism/upgrade.lisp`, the idle exit of `gateway/gateway.lisp` (`restart-way`, `restart-when-idle`, `exit-for-restart`), `serve-next :restart` in `client/client-session.lisp`, the reconnect ladder of `client/client-update.lisp` | `restart.janet`, `client.janet` | An applied update's restart: once idle the organism hands its home to the release `current` names, verifies it answers, and serves again on its own build when it does not; clients reconnect. See "Update" under Differences |
| `gateway/observe.lisp` (request timings, usage rollups, turn spans, model history) | `usage.janet` | The same projections as an append-only journal; see "Usage" under Differences |
| `gateway/observe.lisp` (timeline, request, activity), `gateway/activity.lisp`, `engine/tool-summary.lisp`, `store/bodies.lisp`, the request-prefix diagnosis of `engine/turn.lisp` | `observe.janet`, `activity.janet`, `delta.janet`, `control.janet` | A session's timeline, the request bodies kept as deltas (`/request`), the activity read and its journal; see "Usage" |
| the body wire of `engine/provider.lisp` | `body-wire.janet` | A request body sent as a delta to a relay that offers it, resent whole on 412 |
| `organism/knowledge.lisp` (the use ledger, its stats, the hot index) | `knowledge.janet`, `boot.janet` | `(index)` ranked by the use ledger; `/api/gateway/index` |
| `organism/profile.lisp` (roster, create, delete, use, export, import, install, update), the profile routes of `gateway/control.lisp` | `profiles.janet`, `backup.janet`, `main.janet` | `nodecode profile`, `/api/gateway/profiles` (souls, use, export); see "Profiles and backups" |
| `store/backup.lisp` | `backup.janet` | `/api/gateway/backups`, its file and restore; see "Profiles and backups" |
| the hub of `organism/cells.lisp`, `/api/gateway/cells/hub` | `hub.janet` | The cells hub client; see "Cells hub" |
| `store/sessions.lisp` (IMPORT-SESSIONS), `/api/gateway/sessions/import` | `control.janet` | A session file brought back, positions moved with its rows |
| the crash marker of `cli/entry.lisp`'s stdio log | `crash.janet` | `<store>.stdio.log`: an error that ends `nodecode serve`, which qa counts |
| cells hub `rooms/nodecode-channel-kit`, `-telegram`, `-slack`, `-discord` | `cells/channel-kit/`, `cells/channel-telegram/`, `cells/channel-slack/`, `cells/channel-discord/` | Chat channels as shipped cells; see "Channels" under Differences |
| cells hub `rooms/nodecode-channel-discord` `voice.lisp`, `voicelap.lisp`, `dave.lisp` (libdave) | `cells/channel-discord/voice.janet`, `voicelap.janet`, `dave.janet`, `mls.janet` | Discord voice: the voice gateway, RTP, DAVE over an MLS subset in Janet, `/voice`; see "Channels" under Differences and "Native code" |
| `tui/channel-setup.lisp` | `channel-setup.janet` | `/gateway setup [CHANNEL]` and `nodecode gateway setup [CHANNEL]` in the line-mode shell, and in the full-screen TUI as a panel of its own (`tui/channel-setup.janet`) |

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
- Snapshots (`nodecode snapshot`, `freeze.janet`) keep the running
  organism's values exactly, closures and runtime state included, the way
  upstream's heap images do; a launch boots one only when asked
  (`snapshots restore`). The warm launch cache freezes the loaded folder so
  later launches thaw it instead of replaying the layer. See "Snapshots and
  warm images".

**Trust boundary.**
- In-process eval has the organism's authority, exactly as upstream: the
  agent is the operator's agent.
- Untrusted code runs through `sandbox.janet` in a separate worker process.
  The worker starts from a fresh environment with a scrubbed process
  environment, and calls Janet's `sandbox` before it reads a form. That
  drop is enforced in C and cannot be undone.
- The worker runs under a memory bound and a wall-clock deadline: `ulimit
  -v` on POSIX; on Windows a job object the worker puts itself in before it
  reads the request (`sys/job-confine`: committed memory, the UI limits --
  no clipboard, desktops, display settings, global atoms, foreign USER
  handles, system parameters, logoff -- its children ended with it, no
  breakaway). The worker confines itself rather than being started
  suspended and assigned by the parent because the parent needs os/spawn's
  pipes; it is this program, running nothing it was sent until then.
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
- The OS jail is `--sandbox` (`jail.janet`): the whole organism, eval, `sh`
  and file verbs included, under srt on Linux. See "The OS jail
  (`--sandbox`)".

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
- A round cut by the context edge (a length finish with no output cap sent,
  or one the stream stopped short of) is voided as upstream's: a
  `turn.attempt_voided` (detail "context-edge length cut", disposition
  "rerun"), its `turn.usage` voided with finish reason "length", one turn
  evicted (`session.context.evicted` reason "provider_rejected"), and the round
  streamed again; with nothing evictable the round records as it came.
- The prompt and the window (`context.janet`, as upstream's
  `engine/context.lisp`, `working-context.lisp`, `session/recall.lisp`):
  - The conversation's prompt is pinned (`turn.context.prompt`, kind pin):
    the system message is the cache-stable base (no session id, no date),
    the folder and the help topics; the standing sections (the context
    skill, the operator rules, the AGENTS.md-style instructions under a
    64 KiB budget, the memory index pinned/ranked/budgeted and scoped to
    the project, and the live notices, build skew and resume note) ride a
    head ahead of the first user message. The pin carries the tools too:
    every later request sends those bytes, a pinned tool no longer bound
    is withdrawn by a reminder ("No longer available: ..."), and one bound
    since waits for the next pin (a pin an older build wrote holds no
    tools: the current ones are offered). A later change is a
    `<system-reminder>` delta (kind change, `+`/`-` lines) at the turn it
    is seen; the pin is taken afresh when the history floor moves. The
    prompt is computed once per turn and never drifts mid-turn. An old
    log's first input, which carried the rules and instructions as a
    leading `<harness name=...>` block, is replayed without it.
  - Help: `(help)` is upstream's index (verbs, then topics); every topic's
    text is upstream's verbatim (`manual-text.janet`, loaded on first use).
  - The window: `NODECODE_CONTEXT_TOKENS`, then the model's configured,
    listed or catalog window, else one learned from what the provider took
    and refused (`context-window-observations` in the store's state, by
    provider/model). The prompt estimate is provider.janet's chars/4 times
    a per-model ratio calibrated from each round's reported input tokens
    (clamped to 0.5-4, blended by half); the belief and the ratio live in
    provider.janet, as upstream's, and the output cap reads both (a round
    our own cap refuses when only the ratio fills the window forgets the
    ratio once and goes). Past 85% the model is warned once
    (`(context :drop ...)`), and the request after that evicts whole turns
    down to 50% (`session.context.evicted`, reasons budget_fill,
    provider_rejected, operator_requested, room_budget) leaving a real stub
    with the evicted snippets' notes. Within a turn the soft ceiling
    (`context.soft_ceiling_tokens`, 160000; floor ratio 0.6) first thins old
    results to their head, then evicts rounds (`turn.context.evicted`).
    A 400/413 that names the context records the ceiling and evicts a step,
    up to eight times, before the failover chain is asked; past the eighth
    the rejection walks the chain and the retry ladder like any failure. A
    side call's rejection stands before the chain too, its ceiling learned
    (no history to evict). Past a fill threshold (60k, or half the window
    when smaller) every result's seq line says how full the window is,
    `[seq 57 · context 87k of 180k]`, from the fact's metadata (`spend`);
    under a turn budget that metadata carries the whole spend line, wall
    clock last (`[seq 57 · turn 2m of 10m · 3 rounds · 4 of 40 calls ·
    Wed 2026-09-16 18:37 +02:00]`), never the result itself. An eviction stub's `defined:`
    clause honours `organism.definition_forgotten`, the fact a `(forget
    name)` now writes. The shell's header reads the window of the round's
    model and the organism's 85% line.
  - Facts: `organism.generation_sealed` and `organism.generation_restored`
    record each generation sealed and restored; `(move-sessions FROM TO)`
    writes one `session.moved` per session a renamed folder carries, and
    the store reads a session's folder from the newest; a child made since
    takes its parent's folder now. `sh` in a folder that is gone says so
    and names the `(move-sessions ...)` that brings it back. `(help :image)` is
    on the manual while the gateway serves.
  - `(recall-log :match "text" :kinds :before :after :limit :session-id)`
    scans a session's log as upstream's; `recall-entry` reads one whole.
  - Effort is admitted at turn start: a pick the target's ladder does not
    take falls back to the target's default.
  - A session whose first prompt is longer than five words is titled by a
    side call with upstream's instruction (`session.title`; an old log's
    `session.titled` still reads); a short one is titled by its words.
- The failover chain is climbed only on a failure whose trigger is on
  (`failover.on`: rate_limit, outage, slow_start, broken_answer, refusal;
  all by default); `POST /api/gateway/failover/test` asks each backup once.
  With a backup behind it an attempt is watched until its first token:
  past `failover.first_token_seconds` (60, 0 never) it is a slow start and
  leaves for the backup at once. `provider/skip-provider-attempt` (a
  room's press) cuts such a wait within a second, its words the detail;
  `provider/provider-attempt-next` names the candidate while one waits.
  Keyed by session: one attempt is in flight per session.
- Provider wire (`provider.janet`), as upstream's lanes:
  - Chat completions carry `reasoning_content` back on every assistant
    message (`""` where none streamed) for a thinking-mode model (DeepSeek,
    a Kimi thinking model) or a history that carries some; an
    `api.mistral.ai` endpoint gets none (its schema refuses the field), and
    Mistral's typed thinking/text content chunks are read. The trace is
    read under `reasoning_content`, `reasoning` or `reasoning_text`, and
    the key's presence is kept even when empty. An empty user message is
    left out.
  - The output cap: `NODECODE_MAX_TOKENS` (a side call's own ceiling first:
    the note's is 1024), else the model's output limit shrunk to its window
    less the estimated prompt (a token per four characters of JSON, an
    image 1600) and 4096; Anthropic falls back to 32000; a shrunk cap
    under 512 refuses the round before it is sent. The window is
    `NODECODE_CONTEXT_TOKENS`, `providers.<id>.models[].context_window`,
    the provider's own listing, then models.dev; the output limit and the
    ladder come from models.dev and `models[].reasoning_options`.
  - `NODECODE_TEMPERATURE`, `NODECODE_TOP_P` and `NODECODE_TOOL_CHOICE` are
    sent where each lane takes them (Anthropic drops sampling when it
    thinks, Responses drops temperature when it reasons, Google never sends
    topP).
  - Thinking per model: an Anthropic model whose ladder reaches above
    `high` thinks adaptively (`thinking.type adaptive`, `output_config.effort`),
    its off spelled as the endpoint's Models API declares
    (`capabilities.thinking.types`, asked once per endpoint and model by a
    request about to take thinking off, never with the listing cache off);
    an endpoint declaring nothing is sent `disabled` until its 400 names
    what the model takes (the round is then sent again at once, scope
    `provider_relearn`). An adaptive request digests its prefix (provider,
    model, system prompt, tools as a set, every block by role); the
    reply's signed and redacted thinking carries it (`reasoning_prefix`)
    and replays only while the prefix ahead of its message digests the
    same, so an eviction, another tool or a failover sheds it rather than
    drawing a 400; budget thinking replays every signed block. Other
    models spend upstream's budgets (1024/4000/8000/16000, an extended rung
    clamped to high) under `max_tokens` less 1024. Responses spells off
    `none` and asks `reasoning.summary` (`providers.<id>.reasoning_summary`,
    default auto); Google sends a `thinkingLevel`.
  - `anthropic_cache.static_ttl`, `conversation_ttl` (1h only with a 1h
    static) and `room_ttl` (a channel session's) place up to four
    breakpoints in upstream's order -- the tail, the end of the turn ahead,
    the system prompt, the previous round, the tools -- with the
    `extended-cache-ttl-2025-04-11` beta for an hour.
  - Past `providers.<id>.stream_rerun_ceiling_seconds` (120, 0 never) of
    streaming, a cut attempt is continued, not re-run: what streamed goes
    back as the assistant's cut-off reply with upstream's nudge, and the
    round's message is the seal merged with the continuation
    (`continued_from` on the message).
  - A failed request carrying images is re-sent at once without them, the
    upstream note where they stood; the second such failure in a session
    withholds those images from every later request of the process.
  - `providers.<id>.proxy` (http:// or socks5://) carries that provider's
    requests and listing; the environment's HTTPS proxy and TLS
    verification are unchanged for the rest. Requests to openrouter.ai
    carry `HTTP-Referer`, `X-OpenRouter-Title` and
    `X-OpenRouter-Categories` unless the provider's headers set them.
  - A `!command` key runs under a 10-second bound.
  - Provider listings: each provider's own `GET <base>/models` (and
    `<base>/v1/models` for an unversioned base) is cached in
    `provider-models.json` beside the models.dev cache
    (`NODECODE_PROVIDER_MODELS_CACHE`, empty for none) for 10 minutes (a
    failure 1, a local machine's 10 seconds), a failure kept beside the
    rows the last answer carried. `POST /api/gateway/provider-models/refresh
    {ids}` fetches them and `/api/gateway/models` lists them with each
    failure under `unlisted`. Ollama needs no config entry: it is dialled
    at `OLLAMA_HOST` (else 127.0.0.1:11434). A models.dev provider with no
    config entry resolves its wire from its npm package and its base from
    its `api` (`${NAME}` blanks from the key's saved vars or the
    environment). `/api/gateway/target` lists the target's own efforts,
    off included, and its full endpoint.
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
  accumulated arguments. `stream_reset` voids what the round streamed: another
  attempt streams it from its start, and `retry` says which retry it waits for.
  A `session_stream_resumed` of a session whose reply is streaming is followed
  by the round's stream so far, from its start.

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
- **Shell.** As upstream's, `nodecode` and `nodecode resume` open the
  full-screen TUI whenever `/dev/tty` opens (see "Full-screen TUI"): it
  draws on and reads `/dev/tty`, so stdin and stdout are free, and text
  piped into stdin leads the first prompt. With no terminal they refuse as
  upstream's do (`nodecode [resume ]needs a terminal (no controlling tty);
  run it in one.`, exit 2). This port adds the line-mode shell (prompt,
  streamed answer, tool lines, Ctrl-C cancels the turn), run when
  `NODECODE_LINE_SHELL=1` asks for it (and on Windows with no console): on a terminal with
  stdin a pipe, the piped text leads its first prompt and it reads its
  lines from `/dev/tty`, as the full-screen shell does; with no terminal it
  reads its lines from stdin, the port's scripted mode (the test suite's).
  A bare `resume`, or a SESSION-ID the home holds no session under, puts
  the line shell on a fresh session and lists the sessions to `/resume`,
  the line shell's stand-in for the picker.
- **Launch.** `main.janet` parses upstream's words (`cli/entry.lisp`
  `parse-launch-arguments`): `-p`, `-c`, `resume`, `setup`, `--`, `@FILE`
  (text in `<file name="...">` blocks, images staged), `--prompt-file`,
  `--provider`, `--model`, `--effort`, the 100,000-character and 5 MB
  limits and every refusal, with upstream's messages; `--help`, `help
  VERB`, `help --OPTION`, and the nearest verb or option for a mistyped
  one (`verbs.janet`, a port of `lib/verbs.lisp`). Where it differs:
  - the verb table also lists this port's `remove`, `cells`, `sessions` and
    `doctor`, and `gateway` its `stop`;
  - the `[PROVIDER/]MODEL[:EFFORT]` spec is split by the shell
    (`launch-args/target-from-spec`, upstream's `target-from-spec` over the
    configured providers and the models.dev cache) and sent as the new
    session's pin to `POST /api/gateway/sessions`; a provider or effort the
    organism refuses is said, the first prompt not sent;
  - bare `resume` opens the session picker (`/sessions`) on a fresh
    session, as does a SESSION-ID the home holds no session under, the
    picker titled `No session ID in this home`, on its This folder tab
    (All every session);
  - `add --wait SECONDS` (default 600) bounds the organism's install of the
    cell by an `ev/with-deadline` of the time less the switch margin
    (`min(30, SECONDS/2)`), and the shell says it stopped waiting after the
    whole time, as upstream does.
- **Line-shell images.** In the line shell, inline images use upstream's
  protocols and sizing, but are written once at the cursor as the image a `look` attached reaches the
  turn, rather than placed in a frame that redraws them; images an answer
  names (`![alt](path)`) are written under it, and a line that is only an
  image's path stages it for the next prompt (`[Image #N] `).
- **Provider wire.** What differs from upstream's lanes (see "Provider
  wire" above for what matches):
  - The prompt estimate behind the shrink-to-fit cap is the raw chars/4:
    upstream's learned per-model ratio (calibration from the server's own
    counts) lives with the learned window, which this port does not keep.
  - The turns a cache breakpoint marks are read off the messages: a turn
    opens at a user message.
  - Image withholding lives in the provider call, not the turn: the second
    failure in a session latches those images for the process, since this
    port keeps images in the log rather than on the live turn; `look`'s
    refusal of a text-only model (`provider/model-reads-images`) is the
    eval verb's to call.
  - `/api/gateway/models` lists as upstream's `model-choices`: every
    models.dev turn model (tool calls, text out) of a retained provider a
    lane drives (connected or listable; every one when none is), the
    cached listings, then `models[]`, nodecode.ai's own first, then newest
    first by release date. "Connected" counts a kept key (config, secrets
    file, auth.json, `api_key_env`, `<ID>_API_KEY`) without running a
    `!command` key. How the TUI draws the order is the TUI's.
- **Store.** An append-only JSONL event log (`history.jsonl`) with a
  crash-safe tail repair and an OS file lock. A write that fails is taken
  back whole (`ncsys/write-at`: Janet's files can neither be cut nor say why
  a flush failed). Upstream keeps events in SQLite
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
  `list_commands`, a session's target from `get_state`. A question the
  organism asks (the guard's ask, `questions.janet`) goes out as
  `session/request_permission`, as upstream's does. A model or effort the
  client picks for a session that has begun re-pins it over the session's
  model and effort routes (`/api/gateway/sessions/ID/model`, `.../effort`),
  as upstream's does; one picked before its first prompt rides that
  `start_turn`. A prompt whose turn the organism no longer
  holds (a queued turn cancelled) is answered at once; a turn the
  organism's restart cut off runs on after its boot (see "Turns a restart
  cut off"), and the prompt waiting on it is answered when it ends.
  `session/list` carries `updatedAt`, the directory's `updated_at` (the
  store keeps each session's newest fact's time), most recently active first.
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
    `/tree [N [continue|rewind|files]]` (a numbered list in the line
    shell; the full-screen TUI's `/tree` is upstream's picker, below).
  - Upstream's per-session KV store, which a rewind folds back, does not
    exist here, so there is nothing to fold.
  - Captures run in the turn's fiber: the prompt's capture is not deferred
    behind the first provider request, and git calls have no walltime bound.
  - The workspace journal (`workspace-journal.janet`, upstream's
    `workspace-journal.lisp`) is a Windows `ReadDirectoryChangesW` feed that
    lets an unmoved workspace skip its walk: a capture whose journal epoch
    has not moved since the last one answers that capture's tree. Off
    Windows upstream has none either and every capture walks, as here. The
    overlapped reads are C (`ncsys/journal-*`, see Native code).
  - A detached background eval's window closes at its exit as upstream's
    shell's does (`checkpoint/close-detached-window`): the exit fact
    carries the cumulative `workspace_diff` from the call's yield-time
    baseline and the completion tree is recorded as the call's capture.
  - The files route stages and diffs both trees (the row's undo target and
    the conflict baseline) in one `sh` child, each diff framed by a random
    token with its exit status after it; a batch that cannot be built, run
    or framed falls back to a git call per tree, as upstream's does.
  - The repack lane is upstream's: every 64th anchoring capture (the count
    in the store's `capture-count`) runs `repack -a -d -q` under
    `repack.lock` (broken once ten minutes old), first sweeping the
    temporary packs a killed git left (older than 60 s). It runs in a fiber
    of its own, off the turn's.
- **Execs.** Upstream's backgrounded shell processes are this port's
  background evals: an eval's id is the frame's `shell_session_id`, its
  form text the `command`, and its exit codes upstream's (0 done, 1 failed,
  130 stopped). The exit fact's tool name is `eval`, this port's tool,
  where upstream's says `snippet`; it is kept out of the model's context
  (the call was answered at the handoff, and the wake tells the model it
  ended). No `shell_exit`: an eval's `(sh ...)` status is in its output,
  not tracked apart.
- **Config writes.** Every writer of `config.jsonc` goes through one
  surgical JSONC editor, `json/set-jsonc-path` (upstream's
  `set-jsonc-path`), behind `config/set-in!`: a set or removal at a key
  path rewrites only that member's span, so comments, order, spacing and
  the members around it keep every byte. A value printed back as
  `[set]` (a redacted secret) is refused rather than written; nil or
  `:remove` removes. `config-set` (the eval verb) is upstream's: a string
  path with a dot is refused unless such a member exists (a dot does not
  nest a key), and the write answers a one-line diff (`general.theme:
  replaced`). A top-level key spelled with dots, or a shared config that
  does not read, raises the cells start notice, and `/doctor` (upstream
  health.lisp's `config-facts`) lists it: whether config.jsonc parses,
  each dotted key with its nested spelling as the remedy, and each
  declared section left wanting.
  Upstream has no "addons" warning in code (only a note in its docs), so
  there is none here.
- **Fork.** `(fork "task" ... :seconds N :from X :check C :keep NAME)` is
  upstream's (`fork.janet`). Forks are sessions of their own, titled as
  made, waited on together; a fork past its seconds is cancelled and
  answers where it stands. `:from -N` or a turn id takes the forks back
  to an earlier turn; `:from G` or `[old new]` with `:check` bisects the
  sealed generations, each asked in a fresh process (`trial`) under a
  throwaway home laid from the generation's cell heads; `:keep NAME`
  races the forks' versions (and a found generation's) of a function on
  the image's live calls, the fastest going live, held. A fork may define
  only names of its own and keeps nothing. `session_fork_progress` frames
  are published live, and a shell that attaches mid-call is sent each
  running call's last frame (`fork/progress-snapshots`, after the band's
  snapshots, as upstream's subscribe). Differences: a person's steer joins the fork's running turn
  (this port's steering), so `:steered` lists the steers, not cut turns;
  the generations' binaries are not rebuilt (every generation runs on
  today's binary, as upstream's `:program` verdict says).
- **Eval verbs.** `patch`, `turn`, `models`, `select-model`,
  `select-effort` and `soul-md` are upstream's. `look` refuses a model
  models.dev says reads text only, in upstream's words (one the catalog
  does not know is tried). A top-level `(patch ...)` in a snippet has its
  forms quoted before it runs: `patch` is a function, since a macro in the
  shared environment would capture a cell's local of that name. `(turn)` is
  upstream's plist as a table, every key: each round folds its cache
  reads, the prompt it placed in the window against the window it ran
  under (context.window, else the model's own, else the default) and,
  when it said something, the clock `:quiet-seconds` counts from.
  `(models)` refreshes stale or absent provider listings first, as
  upstream's does, and counts the picker's rows. A multi-line string prints raw under `[text: N
  lines, M characters]`. A form whose value is a read of memory is
  watched: shown again, as `[watched FORM: old -> new]`, when an eval
  that acted changes it. Upstream tells a memory read by the reads a
  thread made of the box (Linux I/O counters); Janet has no per-fiber
  count, so a watched form must call only known pure readers
  (`exec/watch-read-operators`).
- **Made cells.** `new-cell`, `enter-cell`, `leave-cell`, `current-cell`,
  `move-to-cell`, `fold-cell` and `cell-drift` are upstream's
  (`made-cells.janet`). A made cell is `<identity>-NAME/` with a
  `cell.jdn` marked `:made` and `:entry` its code files in load order; an
  eval in its session is a try, never kept, and `write-file` or `edit`
  to its files reloads the cell and commits the folder. Janet has no
  packages: a made cell's code runs in its own cell environment.
- **Heap images and warm start.** Ported as snapshots and warm images;
  see "Snapshots and warm images" below for how they differ.

## Snapshots and warm images

Janet has no `save-lisp-and-die`, but it can save the part of its heap that
matters: `marshal` serializes any graph of values, closures and their
captured vars included, against a *dictionary* that maps values which must
not be copied to names. `freeze.janet` builds that dictionary once per build
from the shipped program: `make-image-dict` (the core library), every
binding of every module under `nodecode/`, its subdirectories' included
(its value and its late-binding ref array), the environments of the modules
the cells' kit hands out (no other module environment is held at runtime,
so naming one would only carry its private bindings and docstrings into
every launch), and the eval environment's shipped bindings and registry
entries. In the built executable this runs at build time (`main.janet`
seals at top level), so it ships inside the binary's own image.

What is frozen is the evolvable state: the registry's agent definitions
whole (history, hooks, probation), the fields of shipped definitions an agent
hooked or redefined, the eval environment's extra bindings, cell records,
tools and providers registered at runtime. Shipped values are written as
references and resolved against the running binary, so an image only boots
on the build that took it: the manifest records a build stamp (a sha256 of
the sources plus the dictionary's key set) and any other build is refused,
naming both. Thawing restores values exactly, never by replay: a counter a
closure captured is the counter it was.

Unmarshalable values (streams, sockets, in-flight fibers, OS handles, TLS
contexts) are handled as upstream quiesces threads: before freezing, every
loaded cell is unapplied (its `:stop` runs, its fibers end) and after it
re-applied (its `:start` runs again); a value that still cannot be frozen
is left out and *reported*, in the answer to `snapshot`, in the manifest's
`unsaved` list and in the boot event, never silently dropped. Fibers that
are dead are forgotten.

`snapshot`, `snapshots` (list, `switch NAME|fresh`, `restore NAME`,
`delete`, `rename`) and `/snapshot`, `/snapshots` keep upstream's names,
layout (`~/.nodecode/snapshots/NAME/`, a manifest, the restore pointer),
refusals and messages. Differences:
- Upstream `exec`s the saved image; the port thaws in place. Taking a
  snapshot keeps running the same process; `snapshots switch` (a CLI verb
  standing in for the TUI picker) becomes the snapshot live, and `switch
  fresh` resets to the folder, both without a restart.
- Sizes are shown in KB as well as MB: a typical image is 5–150 KB,
  not hundreds of MB.
- The image is `organism.jimage`, a header line (format, length, sha256)
  and the marshalled bytes; a torn file is refused as incomplete.

The warm launch cache (`launch.janet`) follows upstream's design: after a
launch loads the folder directly it spawns a detached `nodecode warm`
builder, which runs `warm-dump PATH` (the folder loaded with no cell
started, frozen) under a 120 s deadline, verifies the image by thawing it in
a `trial` process that must answer its own key, then publishes it under
`~/.cache/nodecode/warm/<folder>/<build>/<key>/`. The key is a digest over
the cell directory, the binary's stat, the build, the stat of every
visible file under every cell folder but a knowledge cell's, broken links,
and the config's `cells` section. A failed marker stops use and rebuild
until the key changes; a boot receipt whose process died poisons the key;
prune keeps the newest two images and drops parts no folder owns after a
day; a keeper in the serving organism looks every 5 s, backing off to 60 s
while nothing moves. Differences: sha256 instead of FNV for the key; the
image is thawed in place instead of `exec`ed, so the cache is kept on
Windows too, where upstream keeps none; no prove-self step in the
keeper (the verify at build time is the gate); a folder holding a value
that cannot be frozen gets a failed marker rather than an image.

Why the warm cache is ported, measured with `serve` to a published
gateway port on a home with the guard and cron cells and N layer
definitions (median of 11, on the benchmark machine below under load from
other jobs):

| Layer definitions | Folder load (cold) | Warm image | Image size |
|---|---|---|---|
| 0 | 21 ms | 26 ms (no benefit: an empty folder loads as fast as an image thaws) | 9 KB |
| 50 | 39 ms | 26–28 ms | 15 KB |
| 200 | 65–67 ms | 34–35 ms | 34 KB |

Measured in-process, a folder load costs about 0.3 ms per definition
(5.5 ms at 0, 15 ms at 50, 61 ms at 200, 182 ms at 1000) while reading and
thawing the image costs 0.5–10 ms over the same range. The price is in the
binary: when it was added, sealing the dictionary at build time added about
150 KB to the executable (8,963,000 → 9,114,552 bytes) and about 1.8 ms to
`--version` (7.3 → 9.1 ms median), the time to load the larger image. The
same dictionary lets the image carry the full-screen TUI packed (see
"Launch cost" under Benchmarks).

- **Channels.** The cells hub's channel kit, Telegram cell (Bot API long
  polling), Slack cell (Socket Mode over `websocket.janet`) and Discord
  cell (REST v10, and the Gateway over `websocket.janet`) are shipped
  cells: `channel-telegram`, `channel-slack` and `channel-discord` require
  `channel-kit`, and installing one installs the kit. Same `channels.<platform>` keys and
  defaults (secrets only as `<base>_env` or `<base>_file`, allowlists
  required, `require_mention`, `reactions`, `text_chunk_limit`), the same
  rooms, lanes, write-back, gate, digest cards, pairing, `/stop`, `/help`
  and `/channels`, and the same control routes (`/api/channels`,
  `/api/gateway/cells`, `/api/gateway/config`, its probe). `/gateway setup
  [CHANNEL]` walks the same steps as upstream's setup screen over those
  routes, one line at a time; `nodecode gateway setup [CHANNEL]` opens the
  shell on it. Differences:
  - Cards and controls, as upstream: a turn's card carries Stop (Raise
    limit while queued) and Details, a step's Output press, an answer's
    choices (`channel_answer_choices`) and, in a thread, Close thread; a
    refused command offers Ask for access and the request Make operator.
    Telegram draws them as rich-message HTML with an inline keyboard and
    reads `callback_query` (answered with `answerCallbackQuery`); Slack as
    Block Kit (`markdown` and `actions` blocks) and reads `interactive`
    envelopes (`block_actions`, answered ephemerally); Discord as
    Components V2 containers and reads component interactions (type 3).
    A press that says a line carries a press token (`nck:p:` and 12 hex of
    its line's sha256), kept in the store under `channel-presses` (the 500
    newest). Reactions from people (`message_reaction`, `reaction_added`/
    `removed`, `MESSAGE_REACTION_ADD`/`REMOVE`) are room lines the next ask
    reads.
  - Files: `channel_answer_file` hands a file to the running answer (10
    files, 8 MiB each), `channel_post_file` posts one now; Telegram
    uploads as `sendPhoto`/`sendDocument`/`sendMediaGroup` (the caption
    cut at 1024 UTF-16 units, the rest after), Slack through
    `files.getUploadURLExternal` and `files.completeUploadExternal`,
    Discord as multipart attachments. An answer's GitHub-style tables are
    drawn as PNG pictures that ride it (60 rows, 14 columns, 200
    characters a cell, else a fenced block); Slack keeps a table its
    markdown block draws (100 rows, 20 columns, 10,000 characters).
    Upstream draws the picture with Pillow and DejaVu Sans Mono through
    `tools/table-png.py`; here the same card (its colours, paddings, gap,
    rule, rounded corners, numbers set right) is drawn in Janet with the
    same two faces (`channel-kit/fonts/`, subset to Latin, Greek,
    Cyrillic, punctuation, symbols, box drawing, blocks, shapes and
    dingbats), their TrueType outlines read and filled by
    `channel-kit/typeface.janet`, and written by `image/fit`'s PNG
    encoder. The faces ride the cell's deflated pack and are read the
    first time a table is drawn, never at launch. A character the subset
    lacks draws as the face's missing-glyph box, as Pillow draws one the
    face lacks.
  - Voice: the `speech` and `transcription` sections, keys and defaults as
    upstream. `voice_replies` (Telegram, Discord: off, on, tts) adds a
    voice message under an answer (`sendVoice`; Discord's
    IS_VOICE_MESSAGE attachment with its 256-point waveform), synthesized
    by a hosted OpenAI-compatible `/audio/speech` or the local sherpa-onnx
    Piper voice, encoded by ffmpeg as Ogg Opus. A recording an ask
    carries is transcribed (hosted `/audio/transcriptions`, or the local
    sherpa-onnx Parakeet model through ffmpeg) into
    `[Audio #N, length, transcribed] "..."`. The local engines are
    fetched by the `channel_install_speaker` and
    `channel_install_transcriber` tools (upstream's
    `nck:install-speaker`, `nck:install-transcriber`) from the same pinned
    archives and sha256 digests, unpacked with `tar`. `/voice on | tts |
    off` and `/voice replies` set what one room hears back (the room half
    of upstream's Discord `/voice`); the voice channel's own verbs are the
    Discord voice lane's, which adds them to the kit's `voice-verbs`.
  - Telegram forum groups open a topic per ask (`createForumTopic`), and
    Close thread locks it (`closeForumTopic`).
  - Thread boards, as upstream: Slack's `board_channel`, Discord's
    `board_channel` (Components V2, a section a press away) and Telegram's
    `board_chat` keep one message edited in place listing every open
    thread the bot started by who moves next (Needs you, No answer,
    Running, Done), and close what is finished (a Done thread after 48
    hours quiet, any other after 7 days; Discord archives, Telegram closes
    the topic). `/threads` answers the board of the platform it is typed
    on. Discord's probe says whether the bot can close threads in each
    allowed channel.
  - Rooms, as upstream: `channels.<id>.agents` and `routes` (`/agent`;
    the config reader keeps no key order, so agents are listed by name),
    `/models` and `/think` per room with their picker cards and the
    backups card (which shows no trigger switches: this port's backup
    chain takes every failure that outlasts its retries), `/sethome` and
    the home chat, `answer_words`, and the waiting mark
    (`channel_answer_waits`, written as a `waits` fact into the lane's log
    and read back by the kit, the core's session listing not reading it).
    A command's dialog is drawn in a room as a card of its rows (Refresh,
    Back, a menu a page at a time); this port's dialogs have no tabs,
    per-row option menus, pictures or tones, so the card draws none. A row
    that asks for text opens Slack's or Discord's modal, or asks by
    Telegram's force reply.
  - Asks a stop leaves queued are written to the host's state session
    and queue again when it is back (30 minutes at most; older ones are
    told to ask again). A turn the stop cut short is handed on, as
    upstream: its lane is written to the state session (key
    `interrupted-lanes`) with its card paused, and when the kit is back
    the lane is taken up again and its card settled from the turn's last
    answer and terminal. A turn the organism's own restart cut off is
    resumed by the boot after, and the lane taken back carries on with
    it: its answer lands on the line it had. A
    thread the room never heard is read back (its opening messages, 40 at
    most) before its first ask runs -- on Discord, the one platform whose
    API reads a thread's history to a bot -- and an ask in a thread
    carries its channel's chatter.
  - `/channels setup` opens Discord's setup card for a room operator
    (or, where the section names no owners, the application's owner): its own channel, user and
    role pickers, All channels, Save and Cancel, saved into
    `channels.discord` and taken into the running lane at once. Slack and
    Telegram have none, as upstream; their setup stays `nodecode gateway
    setup`. A card's marks (done, running, stopped) are the application's
    own emojis, uploaded from `channel-discord/emoji/` on the first READY
    that lacks them; until then, or when Discord refuses, the text marks.
  - Teams and peers (upstream's team.lisp and the peer half of
    host.lisp), in the kit's `peers.janet` and `team.janet`: bots a
    person names together share the ask's thread, each its slot (s1, s2,
    ...) and told so in its brief; a peer's line that names the bot wakes
    it (or is heard in its running turn), one that does not is context;
    the talk ends in one `FINAL ANSWER`, posted under **Final answer** to
    the person, after which peers' lines wake no one until a person
    speaks. A lane's @NAME of a peer goes out as the platform's mention.
    An ask several bots reach is answered by its owner (the bot the
    person named first, then by role), the others stepping aside for
    `owner-grace-seconds` (90) and taking over if the owner stays quiet.
    Discord reads a guild's roster (1000 a page, 5 pages) when a role is
    pinged, so a role reaches the bots that hold it, and a thread's
    posters (50) before a line there routes. Differences: the team's
    board verbs are the channel tools `channel_board_post`,
    `channel_board_verify`, `channel_board_read` and
    `channel_board_promote` (upstream's `nck:board-*` verbs at its REPL);
    the scorer runs in its own process group under the kit's deadline.
    A silent answer takes back the thread the kit opened for its ask when
    nothing but chrome went into it (no answer landed, nobody typed,
    reacted or posted on its board there, and the lane opened rather than
    took it), the working line and the lane with it, as upstream's
    `retire-thread`; a Discord answer's mentions are let through on every
    chunk, as upstream's.
  - Card pictures, as upstream: the digest keeps the images a turn's
    steps looked at (the newest four, from `look`'s image fact) and the
    card carries them -- a Discord gallery uploaded once with the card
    edit (multipart) and kept by attachment id after, Slack private
    uploads drawn as image blocks (dropped after three `invalid_blocks`).
    Differences: Discord uploads the bytes directly where upstream staged
    a copy; Telegram's cards carry no pictures, as upstream.
  - The paired list and the catch-up marks (`<home>/channels/slack.heard`,
    `<home>/channels/discord.heard`) are files, not session state. Chunk
    limits count code points, as upstream; the line-mode setup reads a
    token without echoing it (masked) at a terminal.
  - Discord: one shard, `encoding=json`, no gateway compression, as
    upstream. Identify, the beat and its 15 s ack grace, resume on the
    `resume_gateway_url`, RECONNECT, INVALID_SESSION, the fatal and
    resumable close tables, a 4014 that drops Message Content and runs
    degraded, a four-hour silence resumed; REST 429s paced by the body's
    `retry_after`. A thread per ask (`thread_behavior`, `flat_channels`)
    with the kit's took-part record, the edit that adds a mention, the
    stale copy that drops a thread's link written back, slash commands as
    the application's global menu (answered through the interaction),
    roles that address the bot, catch-up after a fresh READY, the
    `discord_request` tool with its read-back, and the probe (which
    switches the limited Message Content flag on and makes the invite
    link), Close thread archiving a thread (`PATCH archived`).
  - Discord voice (`voice.janet`, `voicelap.janet`, `dave.janet`,
    `mls.janet`, after upstream's voice.lisp, voicelap.lisp and dave.lisp):
    the voice gateway v8 (identify with `max_dave_protocol_version` 1,
    IP discovery over UDP, select protocol `aead_aes256_gcm_rtpsize`, the
    session description, heartbeats acking the last binary sequence,
    speaking), RTP sealed and opened under AES-256-GCM, and DAVE v1 end to
    end: the external sender, key packages, proposals committed (and a
    welcome for the added), announced commits and welcomes, transitions
    and epochs, each speaker's frames opened under their MLS-exported
    ratchet and ours sealed under our own. An utterance (900 ms of
    silence ends one; 400 ms the shortest, a minute the longest; 400 ms of
    speech cuts the answer being said) is wrapped as Ogg Opus with no
    codec -- Discord's frames as they arrive -- transcribed by the kit,
    posted in the text room as `🎙 <@user>: ...`, and that message is the
    ask through `handle-candidate`. An answer that lands in the room's
    lanes is synthesized, encoded by ffmpeg to 20 ms Opus frames, and
    played paced, with speaking announced and five frames of silence
    after. Seating as upstream: `/voice join` beside whoever typed it,
    `voice_autojoin` and `voice_follow`, `voice_idle_minutes`, the seat
    Discord does not grant in ten seconds let go with the permissions and
    invite that fix it, a lane dragged to another channel following, the
    hearing that goes deaf for fifteen windows recovered once a minute.
    `/voice` verbs join, leave, status (with its dialog), room, hear,
    notes, say, hears and speaks, added to the kit's `voice-verbs` so
    there is one `/voice` (its on, tts, off and replies are the kit's,
    per room), and meeting notes handed to
    the room as `meeting-transcript.txt` and an ask. The `voice_*` keys,
    defaults and messages are upstream's. Differences: MLS and DAVE are
    Janet, not libdave (no download); a commit or welcome that does not
    apply is reported to the gateway (op 31) and the session starts over
    with a new key package, as Discord's protocol asks; each speaker's
    decryptor moves to the new epoch at every transition (the previous
    ratchet kept ten seconds); the voice gateway is dialled afresh on a
    dropped socket (upstream does not resume either); "Thinks with"
    lists the default model and the failover chain, the models a room
    can run on here.
- **Import.** `nodecode import [WORLD] [--source PATH] [--only KINDS]
  [--dry-run] [--overwrite] [--keep-running] [--yes]` reads the same
  sixteen worlds (`import/worlds.janet`) with the same shape readers; TOML,
  YAML and `.env` are read in pure Janet. It previews, asks at a terminal,
  and lands on `--yes`; an organism serving the home runs it (admin op
  `import`), otherwise the command holds the store's lock. Where this port
  has no runtime for a kind, the kind still lands where it would be read:
  - MCP servers land in `mcp.servers` turned off, as upstream: `/mcp on
    NAME` starts one. Applying installs the `mcp` cell when the home
    lacks it.
  - Bots land in `channels.<platform>` (token in `secrets/`, 0600) and
    their channel cell is installed or reloaded to read the section, as
    upstream does: Telegram, Slack and Discord alike.
  - A foreign gateway polling the same bot is detected (systemd unit or
    `/proc`). One running as its systemd user unit is stopped and disabled
    first (`systemctl --user`), unless `--keep-running`; a bot it still
    polls lands off and goes on the held record (`<home>/import/held`).
    The serving organism watches that record and turns the held sections
    on, restarting their cells, once the gateway is gone for two looks.
  - Cron jobs land through the `cron` cell's own `add-job`, as upstream:
    every N, a cron expression or a one-time run, its model carried and a
    job off in its home paused. Applying installs the cell when the home
    lacks it. A script- or skill-only job is named and left. Imported with
    no organism running, a job's session (and its pinned model, which the
    job's record keeps until then) is made at its first fire.
  - Memories and skills land as knowledge `.md` files (one commit per run);
    a skill library is linked into the `linked-skills` cell, read where it
    is. Keys land in `auth.json` as `api_keys.<id>`.
  - Sessions are recorded into the JSONL store on their own clock.
  - Hermes's and OpenCode's SQLite stores are read through `python3`'s
    `sqlite3`; with no `python3` the report says so in a note.
  - Use ledgers (`usage.jsonl`, an experience ledger's `sightings.jsonl`)
    land in this home's use ledger once, each line saying where it came
    from (the `usage` kind).
  - `nodecode import --sources` lists the repositories held and
    `--remove LABEL` takes one back (its links, the servers it declares as
    configured here, its folder).
  - `POST /api/import` runs `plan`, `apply` and `scan` (the plan's JSON;
    with `stream` true as server-sent events, an `item` event per item, a
    closing `result`, a `: working` comment every ten seconds) and
    `verify` (one tiny completion on the default target, no fallback, the
    key taken out of a refusal).
  - The setup walk offers each home found, previews it, and asks: Import,
    Only some of it (the kinds as a checklist, planned again over the
    ticked ones), or Skip.
  - Import, in the walk, lands the providers while the walk waits (the one
    thing its steps read) and every other kind the plan brings behind it,
    once the keys have landed; its answer is said with the whole import's
    count on the last page (drawn again when it is open), or in a toast
    once the walk is over. As upstream's, the walk plans and lands a home
    without its conversations (`without: sessions`, the plan's JSON read for
    `sessions_left`), and says, when the home has some, that they stay
    where they are for now and that `/import --only sessions` brings them
    over.
  - Not ported: the `standing` kind (this port pins no harness sections,
    so there is no retired carrier's pin to take off).
- **Bundled hub cells** (`cells/websearch`, `cells/cyber-security`,
  `cells/chrome`, from the cells hub at `f4d1cbf`). Same config sections,
  defaults, thresholds and texts; the agent reaches each through eval
  exports instead of upstream's packages: `web/search`, `web/fetch`;
  `security/report`, `security/check`, ...; `chrome/snapshot`,
  `chrome/click`, ... (`(help :web)`, `(help :security)`, `(help :chrome)`
  answer the primers, rewritten in Janet syntax). They use `define-cell`'s
  `:export` and `:help` clauses (see "How cells reach the organism").
  Differences:
  - No transcript receipts or verb stamping, and no dialog panels: bare
    `/security` and `/chrome` answer text (the panel's rows as lines).
  - cyber-security: a check's `match` regex runs on the organism's own
    engine (`regex.janet`, the cl-ppcre subset upstream's patterns use; a
    leading PCRE `(?i)` selects its case-insensitive mode). The scan's news
    search finds Exa's through the mcp cell (an MCP server named `exa`,
    its `web_search_advanced_exa` tool bound as
    `mcp/exa/web-search-advanced-exa`), after Claude's and DeepSeek's, as
    upstream. Decide v1
    needs the key provider `nodecode` holds (`nodecode login` lands it, or
    `providers.nodecode`, or `NODECODE_API_KEY`).
  - chrome: a session's `/chrome background` choice is kept in
    `chrome-background.json` under the home (upstream: a session-state row).
    The bridge binds its port with address reuse after probing that no
    process answers there, so a restart is not held off by TIME_WAIT.
    `(chrome/snapshot :mode :full)` prints keys sorted (this port's JSON
    encoder). The vendored extension is byte for byte upstream's, so its
    own error texts still name the Lisp verbs (`(chrome:snapshot)`).

- **The mcp and cron cells.** Ported from the cells hub with the same
  config keys, defaults, verbs and messages; the differences:
  - The cron registry is one file, `<home>/cron/jobs.json` (`{"version":
    2, "jobs": [...]}`, written atomically), not store rows; a fire's
    session is `cron-<id>`.
  - A cell command answers text, so in the line shell `/cron` with no job
    named lists the ids (`needs a job; name one: ...`), `/mcp restart` with
    no server lists the servers, and the overflow line reads `+N more in
    /cron jobs`. The full-screen TUI opens bare `/mcp` and `/cron` as sheets
    over `/api/mcp` and `/api/cron/jobs` (`tui/cell-panels.janet`): a
    server's Enter restarts it, t tests, l and o sign in and out; a job's
    Space pauses or resumes, Enter runs it, x removes it. A server's on/off
    switch stays `/mcp on|off NAME` (the route has none, as upstream).
  - `/api/mcp` also takes `login` and `logout` ops (upstream's page signs in
    through `/mcp`). A section with `"enabled": false` vetoes the cell, so
    its routes are not served then (upstream serves `/api/mcp` with the
    switch off).
  - OAuth: the loopback listener is a Janet `net/server` on 127.0.0.1; the
    browser opens through `$BROWSER`, `open` or `xdg-open` when a display
    is there. Tokens and registrations live in `<home>/mcp/oauth.json`
    (0600) keyed `NAME|URL`, as upstream's.
  - The wake keeps its own clock in unix seconds, as the rest of the cron
    cell. Its observe level is a `turn/tool-call` hook that refuses every
    tool but eval and walks the snippet's Janet forms against a whitelist
    (pure core functions, the read verbs `help`, `index`, `recall-entry`,
    `list-evals`, `$`, cron's reads, and `sh` with a literal command the
    ported shell table admits). Its spend reads `turn.usage` facts over the
    wake's session and every session under it. The waits source reads
    `session.waits` facts, which this organism's gateway does not write
    (upstream's ANSWER-WAITS does), so it reports nothing until one does;
    the wake turned on asks the organism to keep running
    (`organism/keep-running`, see the link cell below).
  - The organism's budget hook (`turn/turn-budget`, a `registry/defl`)
    meters a cron fire's turn: past the budget its tool calls are refused,
    and a round that calls tools after a refusal ends the turn.
- **The working context and the context cell.** Every tool result the model
  reads ends with `[seq N]`, the log position of its fact.
  `(context :drop SPANS :keep IDS :note TEXT)` writes one turn-scoped
  `context.edited` fact (upstream's contract: start, source, previous,
  items, first-change and the counts); the replay applies the newest
  visible one: kept messages as the log has them, an assistant message
  with only the calls whose results stayed, the model's notes labelled
  `[context note]`, every call still answered (`[result not in context]`)
  and a note between a call and its answers after them. A span is written
  `'(12 .. 56)` (upstream's `'(12 . 56)`), every block `true`. The active
  request's ask and the round still running are never covered; a rewind
  past the editing turn takes the edit back. The `context` cell puts the
  hub's rule, in Janet syntax, into every session's harness block. It is a
  bundled cell (`nodecode add context`), not compiled in as upstream's.
- **Web and link.** Upstream bundles the `web` and `link` cells from the
  cells hub (github.com/nodecode-ai/cells, MIT); this port ships both
  (`nodecode add web`, `nodecode add link`) with the page's files verbatim.
  - The gateway answers HTTP on its port: the Host must be `127.0.0.1` or
    `localhost` (`host_refused`), a socket's Origin must be the gateway's own
    (`origin_refused`), `/healthz` is public, every other route needs the
    operator's Bearer (`operator_auth_failed`), and a cell may add routes
    (`define-cell :route`, `:public`). A WebSocket upgrade carrying the
    operator's Bearer is the operator at the door: its `gateway_connect`
    needs no token (the link cell's bridge).
  - `nodecode web [--print]` prints the page's link
    (`http://127.0.0.1:PORT/web/#t=TOKEN`) and opens it where there is a
    display, with upstream's messages when nothing serves the home or the
    cell is missing.
  - The page's sessions, rows (`subscribe_rows`, `rows_snapshot`,
    `rows_delta`), standby sessions (`POST /api/gateway/sessions`), naming,
    target, model and effort pins, the folder's files, images, slash
    commands, export (JSONL in this port's own format, and Markdown), search,
    prune, evict, checkpoints and logs answer as upstream. A deleted session
    is a `session.deleted` fact the store indexes as a tombstone.
  - Also served: the account and usage reads (`nodecode serve`), MCP
    (`/api/mcp`, the mcp cell's) and cron jobs (`/api/cron/jobs`, the cron
    cell's), `config/raw` (the document whole, each secret read as `[set]`
    and put back from the file on a save, a stale stamp refused), `keys`
    (where each provider's key comes from and its last four; save, check,
    take out, forget an entry), `health` and `doctor` (the model pin, the
    cells, the key; the doctor also reads the store back whole and looks
    at the build, git and config.jsonc), `generations` and
    `generations/rollback`, and `failover` (the backup chain).
  - The headless slash catalog (`api.janet`'s `slash-catalog` and `slash`,
    upstream's headless.lisp and SLASH): `GET /api/gateway/slash` lists the
    builtins a caller with no shell runs, in /help order (help, clear,
    rename, undo, redo, models, evict, context, status, usage, cells,
    generations, snapshot, snapshots, doctor, backup, profile, import,
    think), then
    each cell's command a builtin does not shadow, each with `session`, and
    `trigger` and `reads` where declared; `/index` is the core's, on `$`.
    `POST` `{line, session_id?, effects?, draft?}` answers `{text, dialog?,
    effects?}`: typed alone, rename, evict, think, models (Main,
    Auxiliary and Decider tabs), usage (its ranges), cells (its report as
    rows), profile (the homes; a home's name opens what it takes) and import
    (what to read) answer their bare dialog; undo, redo and clear move the head conversation-only; a shell's
    own command says it needs an interactive shell. ACP's and a client's
    `list_commands` / `run_command` run the same catalog. A cell declares a
    command's `:trigger`, `:reads [:draft]` and `:session false`, and
    answers `[TEXT DIALOG EFFECTS]` (`[:clipboard TEXT]`, `[:draft TEXT :how
    :set|:insert|:append]`, `[:open SESSION :prompt TEXT]`); the effects a
    caller names it performs are `(dyn :slash-effects)`. `/status` is
    status.lisp's overview text (needs attention, runtime, connections and
    cells, work now, today); `/cells` render-cells' report; `/generations`
    the history in words and as a card, `N` the question before going
    there, `N go|keep|discard` the restore; `/doctor` the facts with
    upstream's config facts; `/import` the walk's own headless entry
    (`import/slash.janet`, upstream's RUN-SLASH: a preview's summary and
    report path, its dialog landing it, `--sources`, `--remove LABEL`).
    A model pick -- the default's, a session's, the auxiliary, `/models` --
    is checked against the provider's own listing (upstream's
    check-model-offered): an id it lists, a `providers.<id>.models` entry
    or its models.dev row passes; one the listing lacks is refused naming
    twelve it lists; no listing passes any. Difference: a generation is
    one change of the history (this port's list carries no kinds, days or
    files), and a cell's line says its public bindings for its
    definitions.
  - Also served, as upstream: `config` and `config/probe` over the declared
    sections, `update`, `account/login` and `account/logout`, `overview`
    (identity, mode, health, notices, activity, the target), `prompts`
    (newest first, each with its lane), `images` and `images/save`,
    `restore`, `switch`, and a session's `history?before&limit` and
    `header`. `identity` names `eval` first among the tools, the standing
    notices' texts and the runtime folder; `health` adds the gateway's
    unit, the sessions the store holds and the requests kept.
  - The wire: a client's first subscribe is sent the standing board
    (`organism.notices`, then an `organism.notice` per entry not quiet;
    its `rows` the status rows a cell sets with `organism/status-row`,
    upstream's nle:status-row: key, text, session, draft or run, verb; a
    row a cell's start set goes when the cell stops),
    as is every client when the board moves; the shipped cells not yet
    installed stand on it once per home (`<home>/cells-named`). A command
    result carries its session beside it (sequence 0). `turn.provider_request`
    and `session.titled` are evidence: neither streamed nor replayed. A
    replay past 16 MiB comes in chunks under one sequence, the last
    carrying the cursor.
  - A desktop notice when a turn ends (`notify.janet`, upstream's
    notify.lisp): the `notify` section's `command` (`{title}`, `{body}`)
    or notify-send, osascript, on Windows its own notification-area
    balloon (Shell_NotifyIconW, a toast on Windows 10 and 11; no program),
    under WSL a toast through Windows PowerShell; `scope` attached or all;
    once a turn; a cancel is silent.
  - The operator token resolves as upstream's: `NODECODE_GATEWAY_OPERATOR_TOKEN`,
    `NODECODE_OPERATOR_TOKEN`, the first line of `<home>/operator-token`,
    the config's `gateway.operator_token`, else one minted into
    `operator-token` (0600). `NODECODE_GATEWAY_PORT` names the port.
  - Also served (`control.janet`, `backup.janet`, `hub.janet`): the
    session timeline and `/request`, the activity read, `service` (how
    this organism runs: `serve`, `shell` or `unit` (the gateway's unit,
    named; `restart` and `stop` then go through the service manager);
    `stop` works where it
    serves; `restart` lets the store go and execs the process's own
    `serve --store PATH` in its place, same pid, `{"when": "idle"}` holding
    it for the first moment no turn or background eval runs), `generations/plan` and `generations/edits` (keep commits
    a folder's uncommitted edits and seals a generation; discard stashes
    them), the knowledge `index` (list, read, save, forget), backups,
    profiles and their souls, the cells hub listing, and `sessions/import`
    (a session file of this port's format; the positions its payloads name,
    `fork_cursor` and `anchor-position`, move with the rows).
  - Transcription is the channel kit's, as upstream's: `GET /api/transcribe`
    says whether a transcriber is ready (`ready`, `engine`, `why`,
    `max_seconds`), `POST` one recording (its bytes) answers `{text}`, with
    upstream's refusals (413 `too_large`/`too_long`, 400 `empty`, 503
    `no_transcriber`, 415 `not_audio`, 502 `transcription_failed`, 405). The
    route is the kit's own, so it answers 404 until a channel cell is on.
  - Cells reach the shipped modules by prefix, as an import binds them
    (`cells/provide`; see "How cells reach the organism").
  - The link cell: the same wire, pairing, cookie, replay, bridge, backoff,
    state file and QR code (checked against the hub's known answers). Its
    `/link` answers as text, its panel drawn as text lines (the QR in half
    blocks), since Janet slash commands return text and the shell has no
    dialogs. With the line up it tells the nodecode.ai account this
    machine's name at the relay (`account/machine-update`, the link's own
    secret as Bearer): once a name, again when it moves or after an hour, a
    refusal a standing warning and ten minutes' wait.
  - Keeping running (`organism/keep-running`, upstream's `keep-running`):
    the link turned on (or an organism starting with it on), a cron job
    added, cron's jobs at start and the wake turned on ask for it. Upstream
    turns the background gateway's service unit on, which also comes up at
    every login, and so does this port where there is a service manager
    (see "Background gateway"): once per organism, said in a notice, a
    failure a warning. Only the default home and named profiles are
    kept: any other home's first ask says how (`nodecode gateway on`), and
    an organism on another store (`--store`, `--ephemeral`), or one whose
    unit is installed or turned off, does nothing. Where there is no
    service manager (`NODECODE_SERVICE_MANAGER=none`, or neither systemd
    nor launchd) the organism a shell started stops waiting for its last
    shell to close and serves on, as `nodecode serve` does. The channel
    kit asks for each bot it starts ("the Telegram bot"), and an organism
    the unit serves asks for "your sessions" at boot when it is the
    default home or a profile, as upstream.
- **Background gateway** (`background.janet`, upstream's
  `gateway/background.lisp`). `nodecode gateway on|off [--force]|restart
  [--force]|status|logs [--follow]|run|stop`: one unit per home, a systemd
  user unit (`nodecode-gateway.service`, `nodecode-gateway-NAME.service`
  for a profile, another home's named by a digest of its path) or a
  LaunchAgent of the same label, whose text is upstream's line for line
  (the marker comment naming the home, `NODECODE_HOME`, `Restart=always`,
  `Type=notify`, `WatchdogSec`, `KillMode=mixed`, `KeepAlive`, the log
  under `<home>/logs/gateway.log` on macOS). `gateway run` waits while a
  shell owns the store and serves the moment it lets go; under systemd it
  says READY and pets the watchdog over `NOTIFY_SOCKET`. `off` leaves a
  mark so nothing turns it on again by itself; `on` from inside the unit,
  or a unit file another home wrote, is refused; `status` reads `systemctl
  show` / `launchctl print`, the linger, the log. The manager is a value
  (`NODECODE_SERVICE_MANAGER`: `systemd`, `launchd`, `none`; the test
  harness sets `none`), and the tests script `systemctl`, `loginctl`,
  `journalctl` and `launchctl` on PATH under a fake HOME. Narrowed, each
  said: launchd runs the executable itself, not upstream's launcher that
  never moves (`tools/build/launcher.c`, C this port does not carry), so a
  protected folder macOS granted is asked again after an update moves the
  binary; a restart under systemd ends what a tool shell left running in
  the unit's group (upstream moves those trees to scopes of their own
  first); a stop does not watch for an organism too frozen to take its
  signal; two units serving one home are not reported. Windows' arm is a
  per-user logon task of the Task Scheduler (manager `taskscheduler`, the
  default there), registered through the Task Scheduler 2.0 COM API with
  no admin rights: its XML (`<LOCALAPPDATA>\nodecode\gateway\<label>.xml`,
  the same marker comment) runs `nodecode --home HOME gateway run` at your
  logon with your interactive token, least privilege, restarted on failure
  each minute, no time limit; the log is `<label>.log` beside it, which
  `gateway run` points its output at once it leaves the task's console
  (rotated past 8 MiB). `status` reads the task's state, last result and
  running pids. A stop sets the named event `Local\nodecode-stop-<digest
  of the home>` that `serve` waits on (falling back to the shutdown
  command), waits 20 seconds, then ends the owner's tree. `logs --follow`
  polls the file itself, with no tail or PowerShell.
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
    when it lands), `/logout` and `/account` (the meter's lines) where the
    TUI has its dialogs and footer badge. They are admin ops (`account-login`,
    `account-logout`, `account`), and the gateway serves upstream's routes
    too: `GET /api/gateway/account[?fresh=1]`, `POST .../account/login
    {mode}` (the sign-in begun, `account` JSON with its page and code;
    nodecode.ai not reached is 502, or 504 for a timeout) and `POST
    .../account/logout` (every attached client told).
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
    with none; it unpacks in process (`archive.janet`: no `tar`), probes `nodecode --version` where it
    lies (install.sh probes `--help` for `usage: nodecode`), keeps the answer as `<label>/version`,
    and takes away a release that does not answer. Linking renames a fresh
    symlink over `current`, probes it, and points `current` back when it
    does not answer; old releases are pruned by upstream's rules. The hold
    is `<home>/release-pin`; `nodecode update VERSION` sets it, a bare
    `update` lifts it.
  - Nothing goes live in a running organism: a Janet executable has no
    definitions to load into one, so upstream's classifier and converge
    (`upgrade.lisp`: hot, hot+ and restart verdicts, the undo log) have
    nothing to classify, and every update a running organism applies is
    what upstream calls a restart: `current` moves, an `organism.upgraded`
    fact records it (`from`, `to`, `mode` "restart", `line`, `held`), and the
    update's standing note says when it runs. The release this home last said lives in `<home>/release.json`
    (upstream keeps it in the store's `gateway` session state), and `GET /api/gateway/release` reads
    it. The organism's update is the admin op `update`, and upstream's
    `POST /api/gateway/update {version?, check?}` answers `{from, to,
    verdict, applied, text, held}` (the verdict `same` or `restart`: no
    hot verdict here, above).
  - The poller and the release feed
    (`<host>/api/release/feed?pointer=...`, server-sent events) run as
    upstream's. On Windows `current` is a junction, as install.ps1 makes it
    (see Windows). Not ported: hub cells' installs.
  - Restart when idle (`restart.janet`), as upstream's `restart-way`: an
    organism serving headless (`nodecode serve`, `gateway run`) from an
    installed layout starts again on `current` by itself; a shell's
    organism (one a client started, which ends with its clients) leaves
    the release to the shell's next launch, as upstream's does. The wait
    is upstream's: one at a time, asked every 5 s from a first 5 s wait
    (`idle-poll-seconds`), until no turn runs or waits in a queue; it also
    waits for running background evals, which live in the organism's
    process here (upstream kills its background shells at a restart).
  - The swap. Upstream execs `current` in its own place and cannot fall
    back if the new build does not come up. Here the organism lets go --
    its cells quiesced, the poller, listener and connections stopped, the
    store closed and its lock released, its `.owner` saying it hands over
    (`{"pid", "handover"}`) so no client starts an organism of its own in
    the gap -- then spawns `current serve --store PATH` with its own stdio
    and environment, detached, and waits up to 60 s (`handover-seconds`)
    for it to hold the store, publish its port and answer
    `/api/gateway/release`, with the operator's token, as the release it
    was asked to be. Then it exits 0. A successor that exits, does not
    answer, or answers as another release is stopped, `current` is
    pointed back at the release this process runs, and the process runs
    its own executable again in its place (`exec`: same pid and stdio),
    which records an `organism.upgraded` fact with `mode` "rollback",
    says why as the update's standing warning, and leaves that release be
    (as `*refused-release*`) until an update names it again. The
    difference: a successful swap ends in a new pid (upstream's exec
    keeps one); a supervisor that follows the main pid sees the old one
    exit 0 and may start `current` itself, which runs the same release.
  - What carries over is what a launch reads: the store (sessions, turns,
    history), the layer, the cells and their state, the generations, the
    config and the operator token. A snapshot does not: `freeze.janet`'s
    images name the shipped program by build stamp, and another build
    refuses them, as upstream's heap images belong to the binary that
    saved them; so the successor boots the folder (or its own warm image),
    as upstream's restart boots `current`. Nothing runs in the gap: the
    wait was for idle.
  - Turns a restart cut off (upstream's `recover-interrupted-turns`,
    `claim-turn-resumption`, `note-back`, `start-gateway-recovery`): a
    process that ends while a turn runs -- the restart route's immediate
    `run-again`, a crash, a kill, a stop -- leaves it started and never
    ended. The boot that opens the store again closes each such turn's
    unanswered tool calls (`interrupted by process restart`) and marks it
    `turn.suspended` (`reason` "process restart", `resumable`), holding
    its session so a prompt landing first queues behind; once the cells
    are up and the gateway listens, each is claimed for the boot
    (`turn.resume_claimed`: `boot_id`, `attempt`, `claim_token`; both
    facts are evidence, never streamed) and runs on under its own id
    from the rounds it completed: no second `turn.started`, its input,
    target and source read back from its admission. Past three claims a
    turn is failed (`condition-type` "turn-resume-exhausted"). Its first
    round is told, as upstream's `resumed` live section (here an
    attachment fact, a `<harness name="resumed">` block no transcript
    shows), that a restart cut it off, with the boot's note from the
    `run` stamp in the store's `gateway` state (`started`, and at a clean
    stop `stopped` and `why`: "quit" for a shell's organism its shell
    left, "a restart", "an update"): "nodecode is running again after 5m
    away: it restarted for a restart. It picks up the turn the stop cut
    off." A client that reattaches sees the same turn go on.
  - A read the restart cut off runs again before the resumed provider is
    asked (upstream's `claim-turn-replays`, `replay-safe-form-p`), in a
    round of the harness's own: one eval call per cut-off read, with the
    arguments the model wrote, recorded and run as a provider's calls are
    (no provider request, no spend), once per turn per boot. A read is an
    eval call closed by the restart after the turn's newest assistant
    message whose every toplevel form only reads (`replay.janet`):
    upstream's policy over Common Lisp forms translated to Janet's --
    every operator is the core's (`root-env`) and none that assigns or
    destroys what it is handed (`set`, `put`, `update`, `array/push`,
    `sort`, `++`, ...), reaches the file system, the process, a fiber or
    the network (`file/`, `os/`, `ev/`, `net/`, `fiber/`, `buffer/`,
    `spit`, `slurp`, ...), loads, evaluates or calls what the form does
    not name (`eval`, `require`, `apply`, `resume`, quasiquote, `match`),
    or defines (upstream's DEF prefix: `def...`, `var`); or it is one of
    the organism's readers (`help`, `index`, `recall-entry`, `list-evals`,
    `recall-log`, `$`). A name passed as a value is held
    to the same rule; quoted data is data and the names a binding form
    binds are no calls; a helper or layer definition the eval environment
    binds beyond the core, or a form the walk has no rule for, is refused.
  - The prompts queued behind a turn are durable (upstream's queue
    snapshot): every move of a session's queue writes a
    `session_input_queue_snapshot_updated` fact (evidence; `snapshot`:
    `count`, `active_turn`, `active_turn_steerable`, `pending_prompts`
    each with `prompt_id`, `command_id`, `content`, `sequence` and the
    turn's kind, target and source). The boot queues the newest
    snapshot's prompts again under their ids, behind the turn it resumes,
    its session held until the dispatch. Difference: the queue a running
    organism reads is the one in its memory, the snapshot what survives
    it; a follow-up writes no `turn.input_committed` (disposition
    `follow-up`) at admission, the transcript showing its prompt when it
    starts.
  - The boot's note, in the model's words (upstream's `say-note`): what
    the boot has to tell -- the back note above, and the note on a
    release it runs for the first time -- goes to the model in one side
    call (no tools, no history) under upstream's instruction, purpose
    `note`, on a fiber of its own; the words are said as an
    `organism.note` frame to every attached client, to a client that
    attaches within 10 minutes (once each), and posted in each channel
    host's home room (once; a host that starts later posts the fresh one),
    where the release's note went before. `welcome.note` false in
    config.jsonc says nothing and asks no model. The line shell prints it
    once per text; the full-screen TUI draws it once per text as a bare
    row in a chat that has begun, none on the landing screen (a note that
    came there is spent), as upstream. The side call is capped at
    1024 tokens, as upstream's. Difference: upstream's restored generation
    line has no counterpart here.
  - The gateway binds the port the store's gateway had last when it is
    free (upstream's remembered port, kept in the store's `gateway` state),
    so a client finds the successor -- or any organism started again --
    where the one before was: the web page's socket reconnects to its own
    origin. A port something else answers on is not taken; the kernel
    picks one, and `.owner` names it.
  - Clients walk upstream's reconnect ladder (`client/reattach`): quiet
    retries from 0.25 s, doubling to 2 s, reading `.owner` again at every
    rung; never starting an organism while one hands over; starting one
    when the owner is gone (the resurrection, at most 3 per outage, 30 s
    apart, through the executable `current` names, as upstream's
    `serve-command`). The line shell says "the organism went away;
    reconnecting" and "reconnected", and re-subscribes; the full-screen
    TUI shows each rung on its status line (unreachable after 30 s, still
    trying), then folds the session afresh from its replay; `nodecode acp`
    re-attaches its sessions as before, now waiting out a handover.
    `rpc` and `mcp` end with their connection, as before.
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
  - The timeline (`GET .../sessions/ID/timeline`) folds a session's facts
    as upstream's projection does: calls, steps, retries, fallbacks, and
    the flags (slow start, cache miss, retried, switched model, memory
    trimmed, failed). The activity read (`GET /api/gateway/activity?range=`)
    is a second journal, `<store>.activity.jsonl` (step, round, hour,
    retry, fallback, failed, cancelled and call lines, compacted the same
    way): step families from `activity.janet` (tool-summary.lisp's table,
    with the Janet tools' heads and a shell-line lexer), spend by cost or
    calls, the slowest steps, the hour-of-week grid, retries, fallbacks,
    failed turns and the newest calls.
  - Each provider round keeps its request body (`<store>.bodies`: a JSON
    head line and the body as a delta against the session's previous one,
    upstream's encoding), capped by `request_bodies.keep_mb` (256; 0 keeps
    none), oldest chains dropped first; `turn.provider_request` carries
    `provider-round`, `body-sha256`, `provider-message-count` and the
    prefix diagnosis (`prefix-shared-bytes`, `prefix-diverged-in`), and
    `GET .../sessions/ID/request?turn=T&round=N` answers the body with
    `x-shared-bytes`, `x-diverged-in` and `x-previous`.
  - The TUI's `/usage [RANGE]` is upstream's dialog: a tab per range,
    each its own read of the route, the account's slabs first, then the
    headline, the totals, the models, the costliest sessions (Enter opens
    one) and the folders. A tab whose read landed before the account's
    takes the slabs when it lands (upstream draws them only on tabs read
    after the footer's meter).
## Full-screen TUI

`main.janet` opens the TUI (`tui/app.janet`) when `/dev/tty` opens and
`NODECODE_LINE_SHELL` is not `1`. The TUI is
a gateway client like the line shell. It subscribes to the session's frame
stream, folds the frames into transcript rows (`tui/transcript/ingest.janet`)
and lays them out (`layout.janet`, `markdown.janet`). It sends `start_turn`,
`steer_turn` and `cancel_turn` through `tui/gateway.janet`. The keys, the
defaults (`tui.keybinds`), the Standard and Developer viewports (Ctrl+O), the
thresholds (a 5-row tool output window, 10-line paste collapse, a 5-second
status, 3 toasts) and the messages are upstream's.

What is generic in it -- measuring and cutting text, colour and SGR, the
sheets' cell canvas, the screen washes behind a sheet and under a
selection, a list's selection and window and its fuzzy query, the search
field, the key-hint bar, hit regions, the toast stack -- is the UI library's
(`ui/`, `docs/ui.md`); the TUI's modules keep their names for it.

How it differs:

- **Size.** Janet has no SIGWINCH binding, so a fiber measures the terminal
  (TIOCGWINSZ, `sys/tty-size`) every 0.25 s, as upstream's Windows path polls; on
  Windows the console's screen buffer is read every 0.1 s, upstream's
  interval there.
- **Worker.** `tui/worker.lisp` guards SBCL threads. Here commands run in
  one serial fiber, and the program reports a failing update, command or
  paint as a status line instead of crashing.
- **Slash answers.** A slash command's text shows in the composer status
  when it fits there, else in the Answer picker, as upstream.
- **Slash commands.** `tui/slash.janet` keeps upstream's catalog, aliases,
  descriptions and help words for the commands this port answers: help,
  clear (new), sessions (agents), rename, tree (checkpoints), undo, redo,
  history, themes, settings, models, evict (compact), status, usage,
  account, privacy, login, logout, details, cells, generations, snapshot,
  snapshots, gateway, setup, think (effort), exit (quit), execs, fork,
  context, doctor, backup, profile (profiles), web, import and gc
  (`tui/home-commands.janet`), and export (the session as Markdown from
  the gateway's `export?format=markdown`, written where this shell runs:
  typed alone it asks this folder or a path); the gateway's cell commands join it from
  `/api/gateway/slash`, which also answers `/context` itself. The
  dropdown, Tab, the no-arguments gate and "unknown command /NAME" are
  upstream's. `/backup` asks upstream's `/api/gateway/backups` route
  (POST, then the job read until done, `backup.janet`'s job) and says
  where the archive went; a job already running is the route's refusal.
  /add, /remove, /rollback, /resume, /answer, /channels and the line
  shell's other words run its handlers.
- **`!` commands.** `!COMMAND` and Enter runs COMMAND through `sh -c` in
  this shell's folder (`tui/local-command.janet`, upstream's
  `local-command.lisp`): its output fills a view (the last 2,000 lines of
  2,000 characters, terminal controls removed), Ctrl+X or Esc stops it,
  and Enter on the ended view puts the command and its output in the
  composer. Nothing goes to the session.
- **Status rows.** The rows a cell keeps with `organism/status-row`
  (carried in `organism.notices`' `rows`) stand on the line between the
  composer and the footer, as upstream's frame draws them: muted, joined
  with ` · `, every row without a session and those of the session shown.
  While the composer is empty and no dialog is open, the first row with a
  draft or a run puts its key hint on the right (` tab  VERB`, `accept` or
  `run` by default), and the accept-suggestion key takes it: a draft goes
  into the composer, a run's slash line runs as typed. The line shell
  draws none, as upstream has no line shell to draw them in.
- **Notification popups.** `tui.notification_popups` (default false), as
  upstream: off, toasts are kept and expire but none is painted. `/settings`
  lists it as Notifications › Popups, Enter switching it.
- **Cell command answers.** A cell command runs at the gateway (POST
  `/api/gateway/slash`, `tui/cell-control.janet`) as upstream's
  `cell-control.lisp`: the catalog keeps each command's trigger, session
  and reads, so a command that reads the draft is handed the composer's
  text and the trigger typed as the draft's first character (the index's
  `$`) runs its command. The answer's effects are done here, in order:
  the draft set, inserted or appended (pictured as a paste is), a
  dismissal (the picker closed, its acknowledgement held under the draft),
  the clipboard, and `open` (`tui/open-effect.janet`, upstream's
  `open-effect.lisp`: the session in a new tab of tmux, zellij, screen,
  WezTerm, kitty, Windows Terminal or Ghostty, else the line that opens it
  by hand; named among the effects only where a tab can open). The dialog
  it carries opens as a picker: headings never chosen, tabs, the picture,
  a row's value into the draft at the caret in the trigger's place, a
  row's run lines at the gateway on Enter and Space, Esc and a gesture's
  text reading the dialog under it again on its row (the reopen stack),
  an answer that sets the draft or dismisses closing the stack. Narrowed,
  with the reason: the gateway answers off the loop, so a reopen that
  lands over a dialog opened meanwhile gives way to it; and a row that
  asks for text asks in the panel's field (Enter runs its line as typed,
  Esc puts it away, the draft untouched) rather than under the
  composer's own label, which this port's composer does not carry.
- **`/tree`.** Upstream's picker (`tui/tree.janet`, `tree.lisp`): the
  turns in the order they ran on the metro's rails (the head's line the
  leftmost, a branch a rail of its own joined by its fork, the head's,
  failed and cancelled marks), each turn's clock time, how it ended, its
  calls and how long it ran; every turn folded, Right opening its calls
  under it and Left folding them (a call's Left folds its turn), a query
  declining the fold; the highlighted row's changed files fetched staged
  on the frame clock (`.../checkpoints/CID/files`); Enter on a turn opens
  the confirm stage (continue, rewind, rewind with the code changes), the
  highlighted move drawn live as a sentence over the graph, and on a call
  navigates at once. The listing is read off the loop, so the picker opens
  on "Reading the tree…" and the rows land into it. The listing carries no
  file count, so the confirm stage's code-changes row wears the static
  label until the files read lands the count.
- **Dialogs and sheets.** Every dialog waits on the organism off the loop
  (`dialog/off-loop`) through the gateway lane: a command, or the control
  surface through the admin `api` op. Narrowed, with the reason:
  - `/sessions` folds forks under the session they came off (Right opens
    them, Left folds them) under a heading per day, from
    `GET /api/gateway/sessions`, under upstream's tabs: This folder (the
    trees begun in this shell's folder, a day heading kept over its own
    rows) and All, each counted; Tab moves between them, as does an arrow
    with nothing to fold. It has no running clock on a row. It reads the
    newest 300 and says so where there are more (`&total=1`); its search
    and `/resume NAME` have the gateway look through all (`&search=TEXT`).
  - `/status` shows what the Janet organism reports (version, cells,
    tasks, the target, today's usage): there is no attention ranking.
  - `/usage` and `/account` are upstream's (`tui/usage-dialog.janet`):
    the plan's slab and the credit's side by side on their grounds, the
    paying one badged, an unlimited account's one slab; read again from
    nodecode.ai (`?fresh=1`) as they open. The footer carries upstream's
    account badge (`tui/account-meter.janet`) while the session runs on
    `nodecode` or `nodecode-free`, read at connect, on reconnect, after a
    turn and when the sign-in moves (`model_changed` with `account`:
    signed out, the meter goes and the shell moves onto a fresh session);
    the meter rides the model, not a global. The footer's links answer a
    click (model, effort, sessions, the badge), the badge lighting under
    the pointer.
  - `/models` has upstream's four tabs: Main, Auxiliary (over
    `/api/gateway/auxiliary-model`, Same as main giving it back), Decider
    (`/api/gateway/decider-model`, None) and Backup (the chain, Add, Test
    backups, and the triggers Enter switches, over
    `/api/gateway/failover` and `/failover/test`). The organism keeps the
    models.dev cache and the providers' own listings
    (`/api/gateway/provider-models/refresh`). Each open reads
    `/api/gateway/models`, and when listings are absent or past their time
    (`provider/stale-provider-ids`: the listable providers and the local
    runtimes nothing configures) asks the organism to refresh those, then
    reads the list again into the picker still open, the reader's row kept
    (upstream's `start-provider-models-refresh`), one refresh at a time.
  - `/context` lists the window's parts as rows marked in their tones, with
    no grid picture, and has no skills-and-memories index or notes part
    (this organism's prompt carries neither apart); the window is the
    one the context read believes (configured, learned or default).
  - `/profile`'s roster is upstream's over `profiles.janet`: Enter runs a
    home here (the shell quits and runs itself again with `-p NAME`), the
    new-profile, new-empty, new-fork and bring-in rows, and Right's run
    here, boot by default, export (whole), new from it and delete (asked
    first). No "Install a distribution" row and no "Pull its
    distribution": this port installs no home from a git repository.
    `/import` reads the homes found here or a folder, not a repository.
  - `/gc` times the loop's spans (each update and paint) and sees a
    collection by a weak-keyed sentinel: Janet reports no collector run
    time, nursery or heap, so those lines are absent; the resident size
    comes from /proc.
  - `/settings` lists what the port reads (theme, transcript view, default
    model, reasoning effort, providers, Telegram, Slack, account) and hands
    each to its dialog. The declared sections behind upstream's generated
    pages are `settings.janet`'s (the core's: welcome, notify, index,
    request_bodies, cache_warming, update, fork, import; a cell's, offered
    while it runs) and the web page's Settings reads them over
    `/api/gateway/config`; the TUI draws no generated page from them.
  - `/cells` has a Hub tab (Tab, or Left and Right): the hub's entries
    under the index that lists each, Space asking in place before a second
    Space installs one at the commit read; Home's first row, `+ New
    cell`, and `/cells new [NAME | WHAT IT DOES]` leave "Make a cell
    that " in the composer for the agent to build (see "Made cells");
    `/generations` shows what a generation recorded (version, reason, the
    cell folders' heads).
  - The setup walk offers a found agent home whole (preview, then Import),
    and nodecode.ai's sign-in is `/login`, not a row of its provider step.
  - `/gateway setup` is a docked panel, not upstream's centred sheet with
    its illustrations.
- **Questions.** Upstream's TUI leaves the organism's questions to the web
  board; this TUI subscribes with answers, so an open question shows as a
  picker (`tui/questions.janet`) and a pick answers it, as does a typed
  choice or `/answer N`.
- **`nodecode setup`** opens the TUI with the walk on its first frame, as a
  first launch with no provider or no default model does. With no terminal
  it says `nodecode setup needs a terminal (no controlling tty); run it in
  one.` and exits 2.

- **Transcript hit-testing.** The layout keeps upstream's row-to-block
  mapping (`tui/model.janet`'s band window, `tui/select.janet`), so the
  pinned prompt band (with its `[+N lines omitted]` marker), pinning the
  sessions search's found block, keyboard transcript selection (Ctrl+Y),
  word selection by double-click, autoscroll at a drag's edge and the
  message timestamp tooltips (`tui/timestamps.janet`) are upstream's.
- **Composer lanes and cell sigils.** A cell declares a lane with
  `:lane [NAME SIGIL (fn [] ROWS) :description TEXT]` in `define-cell`
  (the cell clauses are keyword/value pairs); the
  organism lists them at `/api/gateway/lanes` and the composer recognises
  their sigils (`tui/composer-lanes.janet`).
- **Prompt token highlighting.** After prime-agent's
  `prompt_highlight.rs`: a leading slash command the catalog knows, `@path`
  and `--flag` tokens paint in their own tones in the composer's draft, the
  transcript's user block and the queued-prompt rows
  (`tui/prompt-highlight.janet`).
- **A draft per session.** After prime-agent's `prompt_stash.rs`: a
  draft left in the composer when the shell switches session (the
  sessions picker, `/resume`, `/fork`, `/new`) is kept under the session
  it was typed in, with its pastes and staged pictures, in this process
  only; opening that session again puts it back, the caret where it was,
  and says `Draft restored` (`tui/prompt-stash.janet`).
- **Ctrl+C's ladder.** After prime-agent's `exit_guard.rs`: over a marked
  draft it copies; on a draft it clears it (Up brings it back) and does
  nothing else; on an empty composer it stops a running turn and says
  `Press ctrl+c again to quit`, and a second press within 1.5 seconds
  quits (`tui/exit-guard.janet`). It is the keymap's `interrupt` action.
  The force-quit guard is prime's too (`term/watchdog.janet`): an OS
  thread (`ev/thread`) is the terminal's only reader, relaying chunks to
  the input fiber; two Ctrl+C presses (0x03 or kitty's `CSI 99;5u`) within
  1.5 seconds that the loop does not acknowledge within 1.5 more, or a quit
  the shutdown does not finish within 1.5 seconds, write the exit path's
  bytes (`terminal/exit-sequence`), restore the termios attributes saved
  before raw mode (`sys/tty-sane` without them) and exit with status 1
  (prime exits 0). On Windows the same thread owns the console natively:
  it waits on CONIN$ (WaitForSingleObject, 20 ms at a time so a pause or
  stop is seen), takes the records (ReadConsoleInputW) and forwards their
  keys as the input fiber decodes them; a Ctrl+C is a key-down of the C
  key with either Ctrl and no Alt, a character 0x03, or win32-input-mode's
  report of either. Its forced exit writes the exit bytes to CONOUT$
  (WriteFile), puts back the console modes and, when raw mode changed them,
  the code pages it saved (SetConsoleMode, SetConsoleCP), and ends the
  process with ExitProcess. Prime's exit-progress grace for a slow
  terminal draining is not ported.
- **The activity engine.** `activity.janet` ports the per-tool
  summarizers, their verbs and the shell grammar as one engine, as
  upstream's `tool-summary.lisp` is: the cards, the live bar and the
  gateway's reads (the Run view's step titles, the activity read's
  families) all read it; an exec's receipt carries the call metadata they
  read. It registers its head table through `registry/defl`, so
  `main.janet` imports it before the seal (as it does the slash catalog)
  and the rest of the TUI stays packed.
- **Image bands.** Images an answer names (`![alt](path)`) and pictures
  pasted into the composer (`[Image #N] `, sent as `start_turn` content)
  are drawn in bands that scroll with the transcript, through kitty,
  sixel or cell blocks (`tui/images.janet`, `image/term.janet`); the line
  shell shows the same pictures. The terminal is probed at launch (the
  kitty query, `CSI 16 t`, XTVERSION, DA1). Narrowed, said in
  `image/facts.janet`: no `png_path` transcode of a non-PNG preview (a
  picture the painter cannot read shows its caption); a prompt's pictures
  are drawn under its `[Image #N]` line too.
- **Animations.** The fades, the running line's ember, the chip glints and
  the mark's glow are upstream's (`tui/animate.janet`,
  `tui/transcript/fades.janet`, `tui/paint.janet`). An ember flares
  when first seen and on each line its background exec writes, then
  breathes. Narrowed: a thought fades in as a standalone reasoning block
  only.
- **The draft under the pointer.** A press on the composer's text puts
  the caret there, a drag marks from the press to the pointer, a double
  click marks the word, the release copies it; the draft's mark (a drag's
  or the Shift keys') washes as the transcript's does (`tui/mouse.janet`).
- **TLS facts.** The connection check reports the handshake's protocol,
  key-exchange group and the peer certificate (subject, issuer, validity,
  SHA-256 fingerprint) through `tls/peer-facts` (see Native code).

### Extension points for slash commands and sheets

- `tui/model.janet`: `push-overlay!`, `pop-overlay!` and `top-overlay`
  manage a stack of overlays on the model. An overlay is a table with
  optional keys:
  - `:key (fn [model msg] -> [model cmd] or nil)` takes keys before the
    composer, and paste messages too. Nil passes the message on.
  - `:mouse (fn [model msg] -> [model cmd] or nil)`.
  - `:panel (fn [model width bg] -> rows)` gives painted rows that take
    the composer box's place, the way upstream's sheets do. The transcript
    band shrinks by the extra rows (`:panel-height` on the model).
  - `:cursor (fn [model] -> [x y] or nil)` places the caret while a panel
    shows.
  - `:frame (fn [model rows width height] -> rows)` paints over the whole
    frame.
  - `:tick (fn [model] -> truthy when it changed)` runs on each frame clock
    tick.
- `tui/model.janet`: `slash-commands` maps a command name without the slash
  to `(fn [model args] -> [model cmd])`. `frame/run-slash` tries it first,
  then the catalog's dispatch (`tui/commands.janet`'s
  `execute-slash-command`, its `handlers` table), then `slash-fallback`,
  which `tui/app.janet` sets to run `shell/slash-command` and show its
  output.
- `tui/dialog.janet`: `open-picker-dialog` opens a docked picker (rows from
  `picker-row`; options for search, tabs, checklists, input fields, ticks);
  `off-loop` runs a wait off the update loop. `tui/sheet.janet`:
  `open-sheet` and `open-list-sheet` open a sheet in the middle of the
  window.
- `shell.janet`: `slash-command ctx line` is the line shell's dispatcher. It
  is called by both front ends. The ctx keys are `:session`, `:set-session`,
  `:out`, `:command`, `:send`, `:show-result`, `:running`, `:port` and
  `:tree-rows`.
- `tui/gateway.janet`: `send-command`, `await-command`, `subscribe`,
  `start-turn`, `steer-turn` and `cancel-turn` on the model's `:lane`.
- `tui/frame.janet`: `render-state` re-projects the transcript and
  `switch-session` resubscribes to another session.
- `tui/composer.janet`: `show-status` writes the composer status.
  `tui/toast.janet`: `toast` raises a toast.
- `tui/connection.janet`: `connection-dialog-rows` gives the `/status`
  dialog's connection rows.
## How cells reach the organism

One `define-cell` form declares everything a cell adds, and the loader
derives its exact inverse (`nodecode/cells.janet`). The clauses, each any
number of times unless said:

| Clause | What it does while the cell runs |
|---|---|
| `:hook [point key fn]` | A hook on an evolvable (`tool-call`, `turn-budget`, `turn-round`, `compose-system`, ...) |
| `:tool [name description schema fn]` | A model tool |
| `:provider [name spec]` | A model provider |
| `:command [name fn description]` | A slash command; one answering `[text dialog]` prints the dialog's rows under its text |
| `:route [METHOD? path fn & opts]` | A route on the control surface: the gateway's HTTP port and `cells/api` in process. Upstream's `(:route PATH FN &key public)`, with an optional METHOD (`"GET"`, `"POST"`) before the path; a path ending in `/` answers everything under it. The handler takes the request `{:method :path :query :headers :body :data}` (`:data`, the body read as JSON) and answers a gateway response or a JSON value. Over HTTP the operator's Bearer is required unless opts hold `:public`; `cells/api` (the admin op `api`, which `/gateway setup` drives) is the operator already |
| `:expose [name value doc]` (also spelled `:verb`) | NAME bound in the eval environment; stop puts back what it meant before. Bound even when the section vetoes the cell, as upstream's package functions are |
| `:export [name value doc]` | NAME bound for good and late-bound: a reload swaps the value under code already compiled against it; while the cell is down a call answers `NAME: the CELL cell is not running`. Bound even when vetoed |
| `:help [topic summary text]` | `(help :topic)` answers TEXT (a string or a thunk); every request's harness lists the topic and its one-line summary (upstream's `set-help-topic`) |
| `:section [path ...]` (once) | The config section `:start` reads (default `cells.NAME`); `"enabled": false` there vetoes the cell, installing nothing but its verbs |
| `:start fn` (once) | Run with the section; may answer a stop thunk. Not run while `cells/state :no-start` holds (a warm image's dump, a trial) |

A cell's code runs in an environment of its own whose parent is the kit:
every module in `cells/kit-modules` bound by prefix as an import binds it
(`util/`, `json/`, `paths/`, `config/`, `organism/`, `registry/`, `store/`,
`turn/`, `provider/`, `http/`, `websocket/`, `secrets/`, `tasks/`, `sys/`,
`checkpoint/`, `context/`, `evolve/`, `textrules/`, `questions/`, `regex/`,
`usage/`, `catalog/`, `image/`, `account/`,
`cells/`, and `gateway/` once the gateway loads; `cells/provide` adds
one), over the eval environment. `(use-organ "http" "h")` binds one of
those modules again under a prefix of the cell's choosing;
`(use-cell "channel-kit")` binds the public definitions of a cell the
manifest requires, so a cell others stand on is a library they share. A
manifest's `:entry` may list several files, loaded in order. Unloading a
cell unloads its dependents first, reloading it loads them again after,
`restart-cells` restarts in dependency order, and installing a shipped
cell installs the shipped cells it requires. The eval environment also
carries the helpers the hub cells use (`record-fact`, `submit-turn`,
`section-value`, `run-bounded`, the dialog rows, ...; see "Hub cells").

## Hub cells

`janet/cells/` carries faithful ports of the cells hub's guard, board, goal,
qa, team, experience and prs (`tools/nodecode-<name>`), and of its
`template/`. Each keeps upstream's config keys, defaults and messages. Its
verbs are `name/verb` (`goal/start`, `prs/rank`) where upstream has
`name:verb`. Upstream offers template only as a starting folder; here it
is installable like the rest.

What `define-cell` gained for them, all generic (`nodecode/cells.janet`):

- `:help [topic summary text]`: a topic for `(help :topic)` and a line in
  the system prompt (one clause, shared with the mcp, cron, websearch,
  cyber-security and chrome cells).
- `:verb [name f doc]`, the same clause as `:expose`: binds a symbol in the
  eval environment and puts back the earlier binding at stop.
- `"enabled": false` in a cell's section vetoes it.
- Dialogs (`list-dialog`, `run-row`, `ask-row`, rendered as text rows by
  `dialog-text`).
- `section-value`, a checked config read.
- `run-bounded`: a process with a deadline that kills its whole tree.
- `log-key`.
- `http-request`, `json-encode`/`json-decode`, `base64-encode`,
  `release-version`/`release-platform`.
- `snippet-forms`: an eval snippet read as the eval tool reads it.
- The organism as cells reach it: `record-fact`, `facts-of-type`,
  `session-facts`, `on-fact`, `session-info`, `session-state-get`/`put`,
  `create-session`, `submit-turn`, `running-turn-id`, `queued-turns`,
  `withdraw-turn`, `cancel-turn`, `turn-answer`, `record-exchange`,
  `home-path`.

Hook points the cells use, made `registry/defl` where they were not:

- `tool-call` (upstream's `:tool`);
- `turn-budget` (the meter);
- `turn-round`;
- `name-session`;
- `may-keep?` (upstream's record-definitions point).

Where the ports differ:

- **guard** asks through the question board (`questions.janet`), which the
  gateway, the line shell, the full-screen TUI (a typed choice or
  `/answer N`) and ACP's `session/request_permission` answer.
- **board** posts to no channel lanes: the channel kit's rooms carry no
  board lines.
- **qa**:
  - `crashes` counts the marker lines of `<store>.stdio.log`
    (`crash.janet`), one per error that ended `nodecode serve`, classed by
    what the error is (`provider-error`, a keyword's name, else the value's
    type);
  - a failed turn's class is `error`;
  - there is no time-to-first-token unless the log carries one;
  - "unanswered" names `config.jsonc` rather than `/settings`.
- **team** writes `team.jdn` (Janet data) where upstream writes `team.sexp`.
- **experience** records sightings in `usage.jsonl` in upstream's line shape,
  and `(index)` ranks by that ledger (`knowledge.janet`): a view, keep,
  call or helped sighting adds one (a reflection's view a tenth), harm
  takes one off, and an import's rule waits to be vouched for. Where it
  differs:
  - a marked recap reaches the operator as a notice, since there is no
    room to post it in;
  - the recap's exchange carries no usage facts.
- **prs**:
  - reaches GitHub through one `:http` seam;
  - honours `NODECODE_GITHUB_API_URL` for the API's address, so tests stay
    hermetic;
  - keeps its scratch clone under `<home>/cache/prs/`.

## Windows

Upstream runs on Windows (SBCL, install.ps1); the port follows it there.
What is ported, file by file:

- **The console** (`term/terminal.janet`, `term/program.janet`, from
  `term/terminal.lisp` and `term/program.lisp`). Raw mode clears the input
  modes' echo, line, processed and quick-edit bits and sets VT input,
  window and extended flags; output gets VT processing; both code pages go
  to 65001; leaving restores all four. Keys are read as the console's
  input records (ReadConsoleInputW, 20 bytes each), the characters of
  key-down events, and win32-input-mode (`ESC[?9001h`, pushed beside the
  kitty flags) reports turned back into the legacy bytes the decoder reads,
  surrogate pairs joined. The size comes from the screen buffer, polled
  every 0.1 s; there is no SIGSTOP, so suspend only restores the console.
  The clipboard is Windows' own (native/ncsys.c's win-native-desktop
  block): text is written as CF_UNICODETEXT beside the OSC 52 write; the
  picture is read as the registered PNG format's bytes, else the first
  image file of an Explorer copy (CF_HDROP), else the bitmap (CF_DIBV5,
  CF_DIB: 1 to 32 bits, BI_RGB or bit fields, either row order, alpha kept
  when it shows something) as pixels written as PNG by WIC (the port's own deflate if
  WIC cannot). A turn's desktop notice is a notification-area balloon from a
  message-only window on a thread of its own, removed when it times out.
  No PowerShell is started on Windows.
- **The release layout** (`update.janet`, from `install.ps1` and
  `client-update.lisp`). Releases are .zip archives unpacked in process
  (`archive.janet`, as the .tar.gz is on POSIX); `current` is a junction, removed and made
  again with 20 tries 0.15 s apart as Set-Current does; a release whose
  executable or DLL cannot be opened for writing is in use and is not
  pruned; `link-target` reads the junction's target.
- **The workspace journal** (`workspace-journal.janet`, from
  `workspace-journal.lisp`, with `snapshot.janet`): see Snapshots.
- **Processes** (`util.janet`, `launch.janet`, `restart.janet`,
  `exec.janet`, from `lib/os.lisp`). Windows has no exec: what upstream
  calls run-in-place starts the successor with this process's standard
  handles and exits, printing `PATH runs in this process's place as
  process PID` (`util/run-in-place`, used by restart, the profile switch
  and the TUI's relaunch). Detached children use DETACHED_PROCESS and a new
  process group with NUL stdin and the log for output. A tool shell and
  its children are enrolled in a job object, so `kill-tree` ends the tree
  whole; a child no job holds is ended with its descendants by a walk of
  a CreateToolhelp32Snapshot, deepest first, TerminateProcess each
  (ncsys's `pid-kill-tree`; no taskkill). A pid is live when OpenProcess
  finds it still active (or refuses access); on POSIX, when kill(PID, 0)
  says so (ncsys's `pid-live?`, `pid-signal` for kill-tree's SIGKILL). A
  URL or file is opened by the shell's open verb (ShellExecuteExW, ncsys's
  `shell-open`, behind `sys/open-target`; macOS `open`, elsewhere
  `xdg-open`), not by `cmd /c start` or url.dll. The shell is Git
  for Windows' sh.exe (on PATH, beside git.exe, or under Program Files or
  LOCALAPPDATA); without it a shell call is refused with "install Git for
  Windows (winget install Git.Git); its sh.exe is the shell". `which`
  tries PATHEXT's extensions.
- **Files** (`util.janet`). `rename-over` replaces with MoveFileEx and asks
  again for 2 s while another process holds the file (errors 5 and 32);
  every atomic write in the core goes through it. `real-path` follows
  junctions (GetFinalPathNameByHandle). `rm-rf` removes a junction as
  itself and clears a read-only mark (git's packs) first. `dirname`,
  `basename` and `path-within?` take either separator; `~\` reads against
  the home.
- **Paths elsewhere**: the Files view (`api.janet`, from
  `gateway/files.lisp`) takes a drive or a share as a session's folder,
  splits a path on either separator and refuses a colon in a path, and a
  backslash or colon in an uploaded name; an answer's `file:///C:/x` image
  and a file: URI (`markdown.janet`, `image/facts.janet`) are native paths;
  `self-argv` names the running executable (GetModuleFileNameW). Paths
  compare as Windows' file systems do (`util/path-key`, `same-path?`,
  `path-within?`): letters without case (ASCII), `/` and `\` alike -- the
  Files view's bounds, the home written `~`, an import's roots, a moved
  session's folder, the snapshot storage's place in its workspace; a share
  (`\\server\share`) is absolute. nodecode.exe carries a manifest
  (`tools/windows/nodecode.manifest`, linked by windres): longPathAware,
  so paths past MAX_PATH work where the LongPathsEnabled policy allows,
  and asInvoker.
- **Per-user folders** (`util/home-dir`, `local-app-data`,
  `roaming-app-data`, `cache-root`; ncsys's `known-folder`): the home is
  HOME, else USERPROFILE, else the profile folder (FOLDERID_Profile); the
  cache is XDG_CACHE_HOME, else LOCALAPPDATA, else FOLDERID_LocalAppData.
  The environment wins where it names a folder, so a throwaway home
  (`launch/throwaway-environment`) stays whole; the known folder answers
  when it names none.
- **Private files** (`util/owner-only!`, ncsys's `owner-only`): where
  POSIX sets 0600 or 0700 -- secrets, auth.json, the operator token,
  snapshots and their manifests, backups, the sandbox mark, the jail's
  settings, the channel files of board and link, MCP's sign-ins, chrome's
  bridge secret, the editor's draft -- Windows gets a protected access
  list (nothing inherited from the folder above) of one entry: full
  control for the user the process runs as. As with 0600, nobody else is
  named, not Administrators and not SYSTEM (an administrator can still
  take ownership, as root can read a 0600 file). A folder's entry is
  inherited, so what is made in it is the owner's alone too. A file
  system with no access lists (FAT, some shares) is left as it was.
- **The network**: the TLS context adds the Windows ROOT and CA stores
  (`lib/dial.lisp`); a refused, unknown or unreachable host is named from
  Winsock's own words (`account.janet`).
- **Profiles** (`profiles.janet`, from `organism/profile.lisp`): what
  POSIX links, Windows links as it can without a privilege
  (`util/link-folder`, `util/link-file`): a folder -- `secrets`, a
  knowledge cell, a cell linked into the home -- by a junction; a file --
  `auth.json` -- by a symbolic link where Developer Mode grants one
  unprivileged, else it is copied and recorded as carried. A made cell's
  `:source` folder and an import's skill library are junctions too.
  `util/link?` and `util/read-link` tell a junction or link by its reparse
  point, since Janet's `os/lstat` follows one there and `os/readlink` and
  `os/symlink` refuse (the Files view lists a junction by where it leads,
  never as a folder of the session's). Folders copy in this process on every
  platform (`util/copy-tree`, what `cp -a` and robocopy did): bytes in
  64 KiB pieces, on POSIX modes and modification times kept and links
  made again, on Windows a junction made again as a junction. `sandbox
  review`'s files written since the mark are a walk too, by times to the
  nanosecond (ncsys's `modified`), not find(1).
- **The standard streams** are binary (`ncsys` sets them so as it loads):
  a "\n" is written as itself, as upstream writes it, never "\r\n".
  Files appended to are opened binary too (Janet's `:a` is text mode on
  Windows). Piped stdin is told from a console by the handle's type
  (GetFileType, ncsys's `stdin-kind`, as upstream asks it).
- **Stat and temporary files** (`util.janet`): `exists?`, `file?` and
  `dir?` trim a trailing separator first (Windows' stat finds no `dir/`);
  `temp-dir` is TMPDIR, else the user's temporary folder (GetTempPathW,
  ncsys's `temp-path`: TMP, TEMP, the profile's), else /tmp.
- **Cells**: cron's check runs through `util/shell-argv` (Git for Windows'
  sh.exe, as exec's `sh`); board, team, link and chrome replace files with
  `rename-over`; mcp's `${file:PATH}` takes a drive-qualified path, and its
  child's stderr starts at the log's end; the channel kit's scratch
  folders are `util/temp-dir`'s (TEMP), not /tmp.
- **The console's control events** (`term/console-events.janet`, ncsys's
  win-native-rest block): what POSIX delivers as SIGINT and SIGHUP, the
  console delivers to a control handler (SetConsoleCtrlHandler) that ends
  the process by default. The port's handler counts Ctrl-C and Ctrl-Break,
  and holds a closing console (CTRL_CLOSE_EVENT, a logoff, a shutdown) open
  for up to 4.5 s; a fiber takes what it counted every 0.1 s. The line
  shell answers a Ctrl-C as its SIGINT handler does on POSIX -- the running
  turn cancelled, else the shell ended (130) -- and a closing window as
  SIGHUP (the connection closed, 129); the TUI hangs up as on SIGHUP, and
  drops a Ctrl-Break, as raw mode drops SIGINT's key on POSIX.
- **The background gateway** (`background.janet`, `main.janet`, ncsys's
  win-native-service block): a per-user Task Scheduler logon task, through
  the COM API and without admin rights (`NODECODE_SERVICE_MANAGER`
  `taskscheduler`, or `none`). The task has no environment of its own, so
  its command carries `--home HOME` (quoted as CommandLineToArgvW reads).
  `serve` stops on the home's named stop event, on the console's control
  events, or on the shutdown command; `gateway stop` sets the event, waits
  20 s, then ends the owner's tree. `logs --follow` polls the log file.
  See "Background gateway".
- **The line shell's console lines** (`stdin.janet`): read as the
  console's own UTF-16 (ReadConsoleW, cooked), so typed text arrives whole
  whatever the code page; a Ctrl-C cuts the read short and the prompt is
  written again, where Janet's getline would read it as end of input.
- **A key's `!command`** (`provider.janet`): `sh -lc` through
  `util/shell-argv`, Git for Windows' sh.exe on Windows (upstream's
  shell-argv with LOGIN), its tree in a job object, so a timeout ends it
  whole. **The external editor** (Ctrl+G) is Notepad when neither VISUAL
  nor EDITOR names one, and without Git for Windows the command's words
  start as they are. A shell write to NUL counts as no write (`activity`).

Differences from upstream on Windows:
- Upstream refuses snapshots on Windows ("Windows has no fork"); the
  port's snapshots are frozen in place (`freeze.janet`), so they work.
- Upstream's git redirector (a perf shortcut around `git.exe`'s start
  cost) is not ported: git is run as on POSIX.
- Windows has no signals Janet can catch (`os/sigaction` refuses there):
  `serve` stops on the home's stop event (`gateway stop`), on the console's
  control events (the same `term/console-events` the line shell and the
  TUI take), or on the shutdown command.
- The background gateway is a Task Scheduler logon task where upstream has
  no Windows arm (see "Background gateway").
- Warm launch images on Windows (`launch/warm-cache-directory`), where
  upstream keeps none (it execs an SBCL core; the port thaws in place). The
  key reads each file's modification time to the nanosecond there
  (`sys/modified`), and a folder is known by its volume and file index
  (`util/file-identity`), since `os/stat` answers whole seconds and no
  inode on Windows.
- Text piped into a launch is read to its end without the one-second
  "reading the first prompt from stdin" notice.
- A profile archive is packed, gzipped and unpacked in process
  (`archive.janet`), on Windows and POSIX alike: upstream's gzip-file
  everywhere, and no `tar`. A link is stored as a link on POSIX and by its
  content on Windows; unpacking makes symbolic links on POSIX only.
- Owner-only access lists where POSIX sets 0600 and 0700 (see Private
  files above); upstream sets none on Windows.

### Building and testing on Linux

`tools/build-windows.sh` cross-compiles `build/windows/nodecode.exe` with
mingw-w64 (its header says what it needs and each step). The Janet runtime
is the pinned commit with every patch in `patches/`, six of them for
Windows:
- `janet-windows-process-pid.patch`: a process's `:pid` (Janet had none on
  Windows), for job objects and pid checks.
- `janet-windows-accept-family.patch`: AcceptEx's accepting socket takes
  the listening socket's family (it was always IPv6, which wine refuses
  for an IPv4 listener with WSAEAFNOSUPPORT, error 10047).
- `janet-windows-connect-error.patch`: a failed connect reports its own
  error, read before closesocket resets it ("Success." otherwise).
- `janet-windows-connectex.patch`: the ConnectEx lookup tested
  WSAIoctl's result the wrong way round (0 is success), so every
  `net/connect` fell back to a blocking WSAConnect that held the event
  loop. The overlapped path is taken now (the socket bound to its family's
  wildcard first, as ConnectEx requires), its completion handled in
  `net_callback_connect`.
- `janet-windows-orphan-read.patch`: a read cut off by its deadline
  (`net/read` with a timeout, `ev/with-deadline`) left its overlapped read
  in flight, and what it read was dropped when it completed: the next read
  waited for bytes that had come already. The gateway's 0.25 s sniff of a
  new connection lost the client's handshake this way, which hung every
  test that dialled an organism. The cut-off read is kept as the stream's
  orphan and its bytes (or its end) go to the stream's next read; a closing
  stream drops its orphans. The same patch keeps a stream rooted while any
  cancelled operation on it is still in flight: Janet unrooted it at once,
  and a collected stream's completion read freed memory (four held HTTP
  requests cancelled in a row crashed janet.exe under wine, every time).
  test-windows checks these patches (on Linux the same checks hold
  unpatched).
- `janet-windows-socket-no-inherit.patch`: sockets are made with
  WSA_FLAG_NO_HANDLE_INHERIT, as SOCK_CLOEXEC makes them on POSIX. They
  were inheritable, so a child started while a listener was open kept its
  port bound after the listener closed, and a dial there connected and was
  never answered (test-link's relay that nothing answers).
- `janet-windows-sync-completion.patch`: a WriteFile, WSASendTo or
  AcceptEx that finished at once was not marked in flight, though Windows
  still posts its completion to the port. A stream closed before that
  completion arrived (a socket shut under a write, a listener closed)
  freed the operation's state at its end, and the completion, finding no
  fiber, freed it again: a heap corruption (0xC0000374) on real Windows,
  which wine never showed. Found under full page heap and gdb
  (.github/workflows/janet-windows-debug.yml); test-cell-slack,
  test-cell-telegram and test-gateway-control died of it.

It is built with `JANET_OS_NAME=windows`, since a mingw Janet otherwise
says `(os/which)` is `:mingw`. The image is made by the Windows janet.exe
under wine, so every top-level form is evaluated on Windows; jpm's C wraps
it, and the executable is linked statically (it needs Windows' own DLLs
alone).

`janet test/run-wine.janet` runs test files under wine (9.0 here), each
with the Windows janet.exe from source, with `NODECODE_BIN` naming
nodecode.exe and MinGit (busybox) as Git for Windows. The tests' `janet`
is that janet.exe (build/windows is on wine's PATH), busybox also stands
in as `bash` (tools/build-windows.sh copies it so), and each file gets a
test root of its own, named from its drive (`Z:/tmp/ncw-PID/N`): wine
hands every process the same few pids, so scratch homes named by pid
would meet. With no argument it runs every test file but the four
`windows-excluded` names below: every other file, every check
holding (test-cell-team and test-channel-peers joined the run when the
team's scripts and the board promote stopped calling flock).

A check that asserts what Windows does not do is not run there, and says
so (`not-on-windows` and `check-mode` in test/harness.janet print "(not
checked on Windows) ... -- why"): POSIX modes other than 0600 and 0700
(those are checked as owner-only access lists, `check-owner-only`, except
under wine, which takes an access list and keeps none: there they are
skipped, saying so); systemd, launchd and the notify socket
(test-background, whose Task Scheduler checks run there instead); the
installed layout's symlinks and the restart
script stand-in (test-update, test-restart: test-windows covers the
Windows layout); python3's pty (the TUI's end-to-end tests); a job
object's memory limit, which wine does not enforce (test-sandbox's memory
cap; it runs on Windows); an empty environment variable, which
`_putenv("X=")` removes (test-catalog); find(1) (test-home-sandbox,
where `find` is Windows' FIND, under upstream too); the no-terminal
refusal (on Windows the console is the line shell's); the hermetic
posture (test-provider-wire); `web`'s no-display answer (Windows has no
DISPLAY: the page goes to the default browser). Where Windows has its own
answer the test checks that instead: test-observe empties the journal a
handle holds open rather than removing it; test-hub's "other platform" is
Linux; test-exec reads the working folder through janet; the chrome
bridge's over-cap body reads as a reset (Windows resets a connection
closed with its request unread) and its unpacked-extension origin is nil
(the bridge pins the first authenticated origin there); the browser tests
want a .exe browser and node (under wine the Linux ones ran, and took the
Windows paths they were given for relative ones).

Verified under wine: the console's key translation and records (pure);
the platform's paths; the workspace journal (ReadDirectoryChangesW works
in wine); detached processes, run-in-place, a job killing a grandchild, a
Toolhelp walk ending a tree no job holds, folder copies in this process,
file times to the nanosecond,
pid checks; a rename over a file another process holds open; the TLS
context with the system stores; the shell through MinGit's sh.exe;
nodecode.exe `serve`, `rpc`, `acp`, `mcp`, `web --print`, checkpoints
across its restart; the warm launch cache end to end (an image built,
verified, published, booted, and asked for by a serving organism: the
three warm tests of test-snapshot); a file's identity; every cell's suite,
team's included (its ./note, ./lock and ./verify through sh.exe and
`nodecode.exe append`/`lock`), and the board promote of test-channel-peers;
the gateway's Task Scheduler task registered, read and deleted, its stop
event and a serving organism stopped by it (`gateway stop`, in about
0.6 s), the process parents from Toolhelp, and `gateway status`, `on` (to
the task's registration), `logs` and `off` by hand.

Compiled, not verified under wine:
- Starting the gateway's task: wine 9.0's IRegisteredTask::Run answers
  E_NOTIMPL, so `gateway on` registers the task and then reports that
  error there, and `restart` likewise; its put_Enabled is a stub, so a
  disabled task still reads enabled (test-background skips that check
  under wine, saying so). The logon trigger, the restart on failure, and
  `gateway run` leaving the task's console for its log (FreeConsole) need
  a real logon session.
- Junctions, and so the release layout's `current`: wine 9.0 answers
  FSCTL_SET_REPARSE_POINT with ERROR_NOT_SUPPORTED (50). test-windows
  skips those two tests under wine, saying so, and runs them on Windows.
- The console itself: the tests run with pipes for standard handles and
  no console attached, so raw mode, the console's size and ReadConsoleInputW
  are not exercised (the records' decoding is).
- The desktop notice: headless wine has no notification area, so the
  shell refuses the balloon (test-windows checks the answer is a boolean;
  under Xvfb with wine's explorer running it is taken and removed).
- ShellExecuteExW's success (it would start a handler); its refusal of a
  file that is not there is checked.
- The console's control events and its cooked line read: arming the
  handler and an empty take are checked, and a console line read with no
  console answers nil; a real Ctrl-C and a closing window need a console.
- The links `util/link-folder` and `util/link-file` make: wine makes no
  junction (above), and its CreateSymbolicLinkW answers success and makes
  nothing, which `symlink-create` reads as no link -- so under wine a
  profile's shared entries are copied, as before, and test-windows skips
  the links test, saying so.

The files left out (`windows-excluded`), each for a reason checked under
wine:
- test-backup: the settings clone is checked for POSIX's links (Windows
  copies what POSIX links).
- test-channel-cards (its voice card) and test-discord-voice: ffmpeg
  encodes the spoken answer; it is not on wine's PATH.
- test-import: its fixtures' SQLite databases are written by python3, not
  on wine's PATH.

What the wine runs found and fixed, besides the patches above: the
organism's serve refused to stop (`os/sigaction`, which Windows has not,
raised in its main fiber); a turn's cancel landing in a workspace
capture's git call was taken for a missing git (git starts slowly under
wine, so the cancel landed there every time); a pack named its native
functions by names only the building process knew, so in nodecode.exe the
workspace journal's functions were nil and no capture ever ran; `stat`
refused a path ending in a separator (the import walk, the setup walk);
files appended in text mode; an MCP server's log rewritten from its start;
a test reading a pipe it never drained.

## The OS jail (`--sandbox`)

Upstream `gateway/sandbox.lisp` and its wiring, ported in `jail.janet`
(packed as a slot: only `--sandbox` loads it), `client.janet` and
`main.janet`; the mark and `sandbox review | release` are
`home-sandbox.janet`'s.

**The gate.** `main.janet`'s `offer-sandbox` is upstream's
`*offer-sandbox*`: a build-time switch, `false` in the source and so in
the built executable, as in 0.1.23. Off:
- `--sandbox` is refused as an unknown option (`no option "--sandbox".`,
  exit 2), and `secrets` as an unknown command, as upstream's parser
  refuses both;
- help names none of `--sandbox`, `sandbox` and `secrets`, and a
  did-you-mean never suggests them;
- `sandbox review | release` is still taken, so a home a jailed run
  marked can be reviewed and released.

On (`(set main/offer-sandbox true)` before `main/main`, or `true` in the
source and a rebuild), the three are offered and `--sandbox` runs end to
end. `test/sandbox-offered-main.janet` is nodecode from source with it on:
what test-jail and test-secrets run the gated verbs through.

**A sandboxed launch.** `nodecode [-p NAME] --sandbox [resume SESSION-ID]`
(the shell, line or full-screen, and `setup`); with `serve`, `rpc` or a
one-shot command it is refused, `--sandbox is a shell's flag`. Before
anything paints, `jail/preflight`:
- refuses with upstream's sentence when it cannot run: neither Linux nor
  Windows (macOS is refused, as upstream: srt's macOS backend is
  `sandbox-exec`, but upstream wires no seatbelt profile and nor does the
  port; Windows has a jail of the port's own, below); on Linux no srt (`$NODECODE_SRT`, else `srt` on PATH); no `bwrap`; no
  `socat`, or one without `ACCEPT-FD` (before 1.7.4); a home whose
  `sandbox/srt/` path passes 72 bytes (srt's sockets live there); the
  background gateway serving this home; an organism already holding the
  store; auth.json still holding API keys (`secrets split` first);
- makes `sandbox.jsonc` and `config.jsonc` (`{}`, 0600) when absent, so the
  jail never creates what the launcher reads, then writes the mark;
- writes `<home>/sandbox/srt-settings.json` (0600) and makes
  `sandbox/run`, `sandbox/cache`, `sandbox/srt` and `sandbox/tmp` (0700);
- picks a free loopback port and mints the launch's operator token into
  `NODECODE_GATEWAY_OPERATOR_TOKEN`: the jailed gateway and the shell share
  it, since operator-token is read-denied in the jail;
- hands `client.janet` the jail (`client/jail`): every organism the shell
  starts, the first and a reconnect's resurrection alike, is spawned
  wrapped.

**The settings** (`jail/settings`), as upstream's:
- `network.allowedDomains`: the configured providers' hosts (local
  endpoints left out), then nodecode.ai, api.nodecode.ai, models.dev and
  GitHub's five hosts, then `sandbox.jsonc`'s `allowed_domains`.
  `tlsTerminate` is on when a key is masked.
- `filesystem.denyRead`: `$HOME` whole and the account's passwd home,
  `/tmp`, `~/.ssh`, `~/.gnupg`, `~/.aws`, `~/.azure`, `~/.config/gcloud`,
  `~/.kube`, `~/.docker`, `~/.netrc`, `~/.git-credentials`, `~/.claude`,
  `~/.codex`, `~/.cursor`, `~/.config/gh`, the docker sockets,
  `/tmp/.X11-unix`, the runtime directory (`XDG_RUNTIME_DIR`, else
  `/run/user/<uid>`), the home's `auth.json`, `operator-token` (upstream's
  `operator-token`), `backups/`, `link/state.json` and every unmasked
  file under `secrets/`, then `deny_read` -- each only if it exists.
- `filesystem.allowRead` (read back inside the denied home): the folder,
  the home, the executable's directory, srt's package, `~/.gitconfig`,
  `~/.config/git/config`, `~/.config/git/ignore`, `allow_read` and
  `allow_write`.
- `filesystem.allowWrite`: the folder, the home, `allow_write`.
- `filesystem.denyWrite`: `sandbox.jsonc`, `config.jsonc`, the settings
  file, the mark, `sandbox/srt/`, `secrets/`, the executable and srt's
  package.
- `credentials.files`: each `secrets/providers.<id>.api_key` whose
  provider has a host, masked (`extract` `^\s*(\S+)`, deny on no match)
  and injected only toward that host.
- No `allowAllUnixSockets`: srt's seccomp filter stays on.

The provider set is the port's: config providers carrying `base_url`,
`api_key` or `api_key_env`, auth.json's `api_keys`, and the providers with
a key under `secrets/`, each at its `base_url` or its dialect's default
endpoint (the port has no models.dev address tier for an unconfigured
provider).

**The spawn** (`jail/wrap`): `env -u NODECODE_PRISTINE
NODECODE_SANDBOXED=1 NODECODE_GATEWAY_PORT=<port>
XDG_RUNTIME_DIR=<home>/sandbox/run XDG_CACHE_HOME=<home>/sandbox/cache
TMPDIR=<home>/sandbox/srt CLAUDE_CODE_TMPDIR=<home>/sandbox/tmp srt
--settings <settings> -- sh -c <script> <port> <serve argv>`. The shell
listens on the loopback port and hands the listening socket to the jail
as its stdout (its stderr is the log). The script, first inside the jail:
moves the socket to descriptor 3 and stdout back to the log; exits 78
unless `/proc/self/status` shows `Seccomp: 2`; runs `socat
ACCEPT-FD:3,fork TCP4:127.0.0.1:<port>` in the background; and execs the
serve with descriptor 3 closed. Inside, the gateway binds
`NODECODE_GATEWAY_PORT` in the jail's own network namespace and takes its
token from the environment, so the shell's ordinary attach -- by the port
the store's .owner names, the lock vouching for a jailed owner whose pid
is the jail's own -- reaches the jailed gateway through the bridge. The
organism's network is srt's proxy alone (`HTTPS_PROXY`, its user and
password percent-decoded into `Proxy-Authorization`, as `http.janet` now
does for any proxy URL). The srt process is spawned detached from the
shell: it outlives the shell until the organism auto-exits, then removes
its proxy and the placeholders it bound over the folder's absent
dotfiles. Inside the jail auth.json reads as no store
(`NODECODE_SANDBOXED`), as upstream.

Where the port differs:
- The shell is not made pristine: the port's shell never evaluates what
  the organism loads (no `organism.loaded` re-evaluation, so no
  `[sandbox] the shell keeps its own code` toast), so it already stands on
  the binary alone.
- The health check's pristine-shell exemption has nothing to exempt.

Tested (test-jail, Linux with srt 0.0.83, bubblewrap 0.9.0, socat
1.8): a jailed process writes the folder and the home and reads
config.jsonc and `~/.gitconfig`; it cannot write config.jsonc,
sandbox.jsonc, the mark, `secrets/` or outside its roots, cannot read
auth.json, operator-token, an unmasked secret, `~/.ssh`, the rest of
`$HOME` or the host's `/tmp`, and reads a masked key as srt's stand-in.
Its `http.janet` CONNECT goes through srt's proxy to an allowed host (the
host-side server hears it), is refused 403 for a host not allowed, and a
direct dial out fails. A sandboxed shell started through
`sandbox-offered-main.janet --sandbox` attaches to its organism through
the bridge; that organism runs under seccomp, in a pid namespace of its
own, `NODECODE_SANDBOXED=1`, on the plan's port; the home is marked, and a
plain launch is refused afterwards.

**Windows' jail** (where upstream refuses). No srt, namespace or seccomp
exists there, so the settings above are carried out by Windows' own
access checks (ncsys's win-native-sandbox block):
- The serve runs under a restricted token (`sys/jail-run`:
  CreateRestrictedToken with every privilege dropped but change-notify,
  and restricting SIDs this home's jail SID -- `jail/jail-sid`, S-1-9-...
  from the home's digest, the same at every launch -- Everyone, Users,
  RESTRICTED and the logon session; CreateProcessAsUserW, a default DACL
  that lets the jailed process open what it makes). Every open must pass
  the account's access and, besides, be granted to one of those SIDs. The
  account's profile is granted to the account alone, so it is closed to
  the jail whole, as `$HOME`'s denyRead closes it on Linux.
- srt's filesystem lists become ACL entries for the jail SID
  (`jail/windows-acl`, `sys/acl-set`): allowWrite a grant of modify
  (inherited), allowRead a grant of read, denyRead and denyWrite deny
  entries -- auth.json, operator-token, backups/, link/state.json; the
  config the launcher reads, sandbox.jsonc, the settings file, the mark,
  secrets/, the executable. The profile and /tmp are no entries (nothing
  grants them; a denial inherited over a whole profile would rewrite every
  ACL under it). The entries stay on the files after the jail ends; they
  name only the jail's SID. They are laid down once per policy (a stamp,
  `sandbox/acl-applied`), since a folder's grant is rewritten into every
  file under it.
- `nodecode jail-run SETTINGS -- ARGV` (taken before the launch's options
  are parsed) stands where srt stands: it reads the settings file's
  `windows` part, lays the ACLs down, and runs the serve under the token
  with NODECODE_SANDBOXED, the launch's NODECODE_GATEWAY_PORT, the cache
  and TMP/TEMP under the home, NODECODE_PRISTINE taken away; it waits and
  exits with the serve's code. The gateway binds the port on the host's
  loopback itself (no namespace to bridge), so no listener is handed in
  and its stdout is the log.
- What Windows does not get: a domain allowlist (a restricted token does
  not confine sockets, and the Windows Filtering Platform needs an
  administrator), and masked keys (no proxy puts the real key back), so
  secrets/ reads as itself inside, write-denied. Reads outside the profile
  follow the files' own ACLs for Users and Everyone, as reads outside
  `$HOME` do on Linux.

Tested under wine (test-jail): the jail SID, the policy's entries,
`jail-run` running a command with the jail's environment and its exit
code. Not verified under wine, which stores no ACL entries and enforces
none, nor a restricted token: the grants and denials themselves, and a
jailed process refused auth.json (test-jail checks that on Windows).

## Not ported

Nothing upstream ships is absent. `--sandbox`, withheld upstream at
0.1.23, is ported behind the same switch (see "The OS jail
(`--sandbox`)").

## Native code

`native/ncsys.c` (about 470 lines, 350 more for voice's crypto below, and
about 750 for Windows, below) is the only C. Janet's core has TCP but no
TLS, and every model provider needs HTTPS. Pure-Janet TLS would mean
writing cryptography. OpenSSL is bound through memory BIOs, so all socket
I/O stays on Janet's event loop: nonblocking, cancellable and under ev
deadlines. The same library supplies SHA-1 (the WebSocket handshake),
SHA-256 (content keys) and the CSPRNG (tokens). File locks
(`fcntl`/`LockFileEx`) are here too, because Janet has no lock primitive;
`nodecode lock FILE COMMAND` and `nodecode append FILE LINE`
(file-lock.janet, internal verbs) give them to shell scripts in place of
flock(1): a team's `./note`, `./lock` and `./verify` call them, and a
channel board's promote takes the lock in-process. The terminal's raw
mode, echo and size are the "posix-native-tty" block (`tty-attributes`,
`tty-set-attributes`, `tty-raw`, `tty-echo`, `tty-sane`, `tty-size`:
tcgetattr/tcsetattr and TIOCGWINSZ; the stty(1) calls they replace are
gone, and on Windows they refuse, the console's modes serving there).

`tls/peer-facts` reads the finished handshake's facts for the connection
check: the protocol version, the key-exchange group and the peer
certificate's subject, issuer, validity and SHA-256 fingerprint. These live
only inside OpenSSL's `SSL` object, which Janet cannot reach, so the binding
is a short read of it (`SSL_get_version`, `SSL_get1_peer_certificate`, the
X509 getters). The group name comes from `SSL_get0_group_name` on OpenSSL
3.2 and later, and from the negotiated group's NID before that.

OpenSSL is linked statically, so the Linux binary depends only on libc and
libm (`test-cli` checks this with `ldd`).

Discord voice adds the smallest set of OpenSSL calls its end-to-end
encryption (DAVE) needs, and nothing else: `hmac`, `hkdf-extract`,
`hkdf-expand`, `aead-seal`/`aead-open` (AES-128-GCM with DAVE's 8-octet
tag, AES-256-GCM for the RTP transport, ChaCha20-Poly1305 for MLS suite
3), and `ec-generate`, `ec-public`, `ec-dh`, `ec-sign`, `ec-verify` on
P-256, X25519 and Ed25519. Each is a thin wrapper over one EVP call, raw
octets in and out. MLS itself (RFC 9420: the TLS codec, the ratchet tree,
TreeKEM, the key schedule, HPKE base mode from RFC 9180, framing, commits,
welcomes) and DAVE's frame format are Janet. The justification is speed
and correctness: every voice frame is encrypted or decrypted (50 a second
per speaker), and every MLS operation is a P-256 scalar multiplication or
an ECDSA signature, which pure Janet would run in big-integer arithmetic
at milliseconds per operation, with constant-time behaviour nobody could
vouch for. Measured on this machine with the bindings: one 60-octet frame
DAVE-encrypted and decrypted in 14-20 µs (about 0.1 % of a frame's 20 ms);
two members forming a group (key packages, proposals, a commit with a
welcome, both sides applying it) in about 6 ms. Opus is not linked: the
frames that arrive are wrapped as Ogg Opus without decoding (the
transcriber takes Ogg), and a spoken answer is encoded by ffmpeg, as the
kit's voice messages already are (three seconds of speech in about 90 ms).
Each binding is checked against its RFC's published vectors
(`test/test-crypto.janet`: RFC 4231, 5869, the GCM specification's test
cases, 8439, 7748, 8032, 5903, 6979, 9180), and MLS against the MLS
working group's interop vectors (`test/test-mls.janet`). Those vectors
carry no license, so they are not shipped: `janet
test/fetch-mls-vectors.janet` fetches them from the pinned commit into the
gitignored `test/cache/` (hash-checked), and test-mls runs them when they
are there and prints a notice naming that command when they are not; its
own-group test runs always.

On Windows, `ncsys` adds the Win32 calls upstream makes through SBCL's
alien interface and Janet's core does not offer (all compiled on
`_WIN32` only; elsewhere each raises "a Windows call, and this is not
Windows"):
- the console: `console-mode`, `console-set-mode`, `console-code-pages`,
  `console-set-code-pages`, `console-size` (GetConsoleScreenBufferInfo),
  `console-read` (ReadConsoleInputW of the waiting records, raw
  INPUT_RECORDs, decoded in `term/terminal.janet`), `console-write`,
  `console-close` -- Janet's file and stream I/O cannot set a console's
  modes or read its key events;
- junctions: `junction-create` (FSCTL_SET_REPARSE_POINT with a mount-point
  buffer, what install.ps1's `New-Item -ItemType Junction` does) and
  `link-target` (FSCTL_GET_REPARSE_POINT): `os/symlink` makes symbolic
  links, which need a privilege, and `os/readlink` does not exist there;
- paths: `self-path` (GetModuleFileNameW, for `self-argv`) and
  `final-path` (GetFinalPathNameByHandleW, upstream's `real-path`, which
  follows a junction where Janet's `os/realpath` does not);
- the workspace journal: `journal-open`, `journal-harvest`,
  `journal-close` (ReadDirectoryChangesW, overlapped, on an I/O completion
  port drained without waiting);
- processes: `spawn-detached` (CreateProcessW, DETACHED_PROCESS and a new
  process group, only the named handles inherited), `start-successor` (the
  successor that runs in this process's place, since Windows has no exec),
  `pid-live?` (OpenProcess and GetExitCodeProcess), and job objects
  (`job-enroll`, `job-kill`, `job-release`) for ending a tree whole --
  Janet's `os/spawn` offers none of these flags or a job;
- `replace-file` (MoveFileExW with REPLACE_EXISTING and WRITE_THROUGH),
  whose error number `util/rename-over` reads to wait out a reader holding
  the file (errors 5 and 32), as upstream's `rename-over` does;
- private files and per-user folders (block "win-native-private"):
  `owner-only` (SetEntriesInAclW and SetNamedSecurityInfoW with a
  protected DACL), `owner-only?` (GetNamedSecurityInfoW: protected, one
  allowing entry, this user's SID), `known-folder` (SHGetKnownFolderPath)
  and `temp-path` (GetTempPathW);
- the rest (block "win-native-rest"): the console's control events
  (`console-ctrl-arm`, `console-ctrl-take`, `console-ctrl-done`,
  `console-ctrl-disarm`: SetConsoleCtrlHandler, its count taken by a
  fiber), `console-read-line` (ReadConsoleW, cooked), `symlink-create`
  (CreateSymbolicLinkW, unprivileged where Developer Mode allows, and only
  a link that is there counts: wine's call answers success and makes
  nothing) and `file-id` (GetFileInformationByHandle's volume serial and
  file index; stat(2)'s st_dev and st_ino on POSIX);
- the sandbox (block "win-native-sandbox"): `job-confine` (a job object of
  this process's own: JOB_OBJECT_LIMIT_PROCESS_MEMORY and JOB_MEMORY,
  KILL_ON_JOB_CLOSE, DIE_ON_UNHANDLED_EXCEPTION and the UI limits),
  `acl-set` and `acl-sids` (GetNamedSecurityInfoW, SetEntriesInAclW,
  SetNamedSecurityInfoW: one SID's explicit entries replaced), `jail-run`
  (CreateRestrictedToken, CreateProcessAsUserW, waited for);
- the gateway's task (block "win-native-service"): `task-register`,
  `task-delete`, `task-state`, `task-control` (the Task Scheduler 2.0 COM
  API: ITaskService, ITaskFolder::RegisterTask with XML and the
  interactive token, IRegisteredTask's state, Run, Stop and Enabled,
  IRunningTask's pid), the stop event (`stop-event-open`,
  `stop-event-wait`, `stop-event-close`, `stop-event-set`: CreateEventW,
  WaitForSingleObject, OpenEventW and SetEvent), `console-detach`
  (FreeConsole and the standard handles reopened on the log, only when
  the console is the process's own) and `process-parents` (a Toolhelp
  snapshot's pid to parent, where POSIX reads ps);
- the TLS context also takes the Windows ROOT and CA certificate stores
  (CertOpenSystemStoreW), as upstream's `lib/dial.lisp` does: OpenSSL's
  default paths are empty on Windows.

What is left of the Windows sweep (POSIX-only shell-outs, `HOME`
readers, the gateway, the sandbox) is tabled in `docs/windows-audit.md`.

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

The Janet column is three rounds of the port as built now (2026-12-12, at
728b0f5 with the gateway's routes slotted: the full-screen TUI, snapshots,
the shipped cells, the request bodies log, background evals as execs, the
Windows port and the rest; see "The regression after dc33833" below); the
upstream
columns are the earlier pass, three rounds of each configuration alternating.
All rounds `--runs 20`. Each cell is the median of the three rounds, with the
range in brackets.

| Metric | Janet port | SBCL upstream, warm image | SBCL upstream, cold |
|---|---|---|---|
| Executable size (bytes) | 13,265,568 (13,265,568–13,265,568) | 96,613,672 (96,613,672–96,613,672) | 96,613,672 (96,613,672–96,613,672) |
| `--version` cold start, median of 10 (ms) | 19.5 (19.4–20.8) | 24.0 (20.6–24.7) | 23.2 (21.5–23.7) |
| Cold start to first rpc frame, organism boot included (ms) | 316 (316–316) | 405 (343–434) | 404 (337–421) |
| Idle organism RSS (KiB) | 21,632 (21,252–21,664) | 60,252 (59,264–61,060) | 60,904 (59,460–61,144) |
| Text turn, median of 20 (ms) | 21.0 (19.0–21.7) | 37.6 (32.8–40.0) | 36.3 (35.0–37.8) |
| Text turn, p95 (ms) | 29.1 (28.8–33.6) | 56.5 (54.2–78.9) | 61.0 (45.8–61.7) |
| Prompt to first streamed delta, median (ms) | 9.2 (8.6–9.3) | 23.7 (20.4–27.2) | 22.5 (20.1–22.6) |
| Turn with one eval round trip, median (ms) | 38.7 (38.4–38.9) | 81.3 (71.9–97.0) | 74.9 (73.8–90.0) |
| Concurrent throughput, 8 clients x 5 turns (turns/s) | 25.5 (25.3–25.7) | 18.5 (17.9–19.4) | 17.9 (16.4–18.7) |
| Concurrent wall time (ms) | 1,570 (1,556–1,580) | 2,165 (2,064–2,240) | 2,229 (2,140–2,439) |
| Peak organism RSS (KiB) | 43,648 (43,648–43,688) | 137,464 (137,148–142,552) | 137,364 (135,240–137,924) |
| Full GC inside the organism (µs) | 10,461 (10,148–13,747) | 24,000 (20,000–24,000) | 24,000 (20,000–36,001) |
| RSS after full GC (KiB) | 40,412 (40,280–40,664) | 83,492 (81,156–86,116) | 84,188 (83,800–84,316) |

Notes on these results:
- Upstream was checked again on 2026-12-11, one round with its warm image
  present, on the same idle machine right after the Janet rounds. Most
  numbers match the table within its ranges: text turn 28.4 ms (p95 43.7),
  first delta 19.1 ms, eval turn 70.8 ms, 21.0 turns/s, full GC 20 ms.
  These differ materially:
  - `--version` 17.7 ms;
  - idle organism RSS 18,240 KiB (a second run read 17,968);
  - peak RSS 106,492 KiB (the second run 134,604);
  - RSS after GC 73,100 KiB;
  - first rpc frame 1,524 ms (the second run 358).
- The workspace capture costs the Janet turn about 5 ms. Since turn
  checkpoints landed, every turn captures the workspace (the bench runs in
  `janet/`, a git checkout) as upstream does: one `git add -A --dry-run`
  walk per boundary, and an eval turn brackets its tool call with two more.
  With `workspace.captures` off, the same build measured a text turn of
  15.9 ms, p95 30.6 ms, first delta 5.5 ms, eval turn 32.3 ms and
  27.1 turns/s: the 8,963,000-byte build's numbers (15.8, 30.1, 5.3, 29.9,
  27.2), which had no captures.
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

### Launch cost and memory

Between the 8,963,000-byte build (70d0e74) and 25116ae, as subsystems
landed, the port had grown slower and larger. Measured with this bench, three
rounds:
- `--version`: 7.9 → 29.5 ms.
- Idle organism RSS: 9.9 → 25 MB.
- Peak RSS: 18 → 145 MB; RSS after a full GC: 18 → 142 MB.
- Full GC: 9 → 140 ms.
- Text turn: p95 30 → 360 ms (median 20 ms).

The causes, each fix's effect (single runs unless marked), and what is
left:

1. **The models.dev catalog, decoded whole and kept.** The first turn's
   price (`turn.janet`) and the loop guard's family read
   `~/.cache/nodecode/models.dev/api.json`. That is 6.9 MB, some 10,000
   models across 330 providers. It was decoded in full by the pure-Janet
   JSON reader (2.2 s on the first turn) and kept memoized: about 90 MB of
   tables that lived for good and that every collection walked.
   - The fix: `catalog.janet` now reads the file through one compiled PEG.
     The PEG checks the whole document is well-formed JSON, passes over
     everything else, and captures only the provider ids and, for the
     model ids asked, the raw text of the `family` and `cost` members,
     which are then decoded alone. What it finds is kept per id until the
     file changes. Past eight ids, one read answers them all (a usage
     report across many models).
   - The first lookup takes about 150 ms and the RSS barely moves (7.8 →
     8.1 MB in a bare process). Answers are the same as decoding the
     whole document: checked on 1,705 of its ids, and in
     `test/test-footprint.janet`.
   - Bench after this fix alone: peak RSS 145 → 49 MB, RSS after GC 142 →
     45 MB, full GC 149 → 15 ms, p95 363 → 60 ms. The p95 spikes were
     collections over that heap.
2. **The shipped cells' files in the image.** `cells/shipped` held every
   shipped cell's files as text: 2.73 MB, the web page's assets among
   them. Every launch copied them into memory and every process kept
   them.
   - The fix: the build deflates each cell's files into one pack
     (`image/zlib.janet`); only the manifests stay as text, and installing
     a cell inflates its pack (the web cell's in 0.18 s).
   - Executable 13,878,200 → 12,223,416 bytes; `--version` 29.4 → 27.7 ms
     (median of 40); idle RSS 25.5 → 21.6 MB.
3. **The full-screen TUI in every process.** The TUI is 38 modules
   (`tui/*`, the `term/` painter and its width tables, the theme catalog),
   about 0.6 MB of the image, and only a client's shell runs it.
   - The fix: `lazy.janet` packs it at build time. The image carries the
     TUI marshalled through the snapshot dictionary, so the packed code
     refers to the eager modules' values by name, and main unpacks it
     when a shell opens. The slash catalog, an evolvable definition, stays
     eager.
   - The build refuses a pack whose loading changed eager state, or that
     would copy an eager object the dictionary does not name. For that,
     the dictionary now names the modules in `nodecode/`'s subdirectories
     too.
   - `--version` 27.7 → 25.1 ms (median of 40); idle RSS 21.6 → 21.1 MB.
4. **The snapshot dictionary carried every module's environment.** It
   named each module's environment table: every private binding, every
   docstring and source map. Most of these the image held only because
   of the dictionary.
   - The fix: only environments the cells' kit hands out are named. No
     other is held at runtime, so evolved state can never refer to one.
     Every binding's value and ref is still named.
   - Image 3,708,000 → 3,423,000 bytes; `--version` 25.1 → 20.5 ms
     (median of 40); idle RSS 21.1 → 19.9 MB.

Together, with the bench's three rounds above: `--version` 29.5 → 21.1 ms,
idle RSS 25 → 20 MB, peak 145 → 41 MB, RSS after GC 142 → 37 MB, full GC
140 → 5.5 ms, p95 360 → 33 ms, 18–21 → 25.9 turns/s.

What remains, and why:
- **Startup is unmarshalling the eager code.**
  - The image is 4.1 MB, against 0.35 MB at 70d0e74. About 1.75 MB of it
    is code the organism runs: the gateway and its HTTP API, cells, turns,
    checkpoints, snapshots, usage, observability. Executing
    `--version` is 80 M instructions (was 113 M): 72% unmarshalling, 17%
    freeing the heap at exit (Janet's `os/exit` always runs
    `janet_deinit`), 8% the one collection that follows.
  - The packs (the TUI, 0.82 MB; the cells, 1.34 MB; the slots, 0.21 MB)
    are strings, cheap to copy.  The executable's 0.7 MB over dc33833's is
    upstream's later content: the TUI's pack grew 0.21 MB, the cells' 0.27
    MB (the channel kit's fonts, the Discord cell).
- **Idle RSS is the image twice.** Its bytes are mapped from the executable
  and touched as they are read; the heap holds what they unmarshal to (but
  the TUI's pack, which the organism lets go of).
- **The rest of the peak is per-session state.** The peak's distance from
  idle (21 MB against 8 MB at 70d0e74) comes from sessions holding more
  state than they did: the turn tree, the capture index, the cache warmer
  with its last request, the usage journal. Rounds of 8 new sessions grow
  the organism by 2.2 MB each, against 1.0 MB at 70d0e74. Turns themselves
  leave nothing behind: in-process, 60 turns after the first five grew RSS
  by 0 KiB (`test/test-footprint.janet` allows 8 MiB).
- **The turn's extra milliseconds are the workspace capture** (see the
  notes above).

### The regression after dc33833, and its fixes

Between the build the table above was first measured on (dc33833) and
e2d9217, as upstream's observability, the context editor, background evals
as execs, the channels and more TUI landed, the port had grown slower and
larger again: `--version` 21.1 → 28–32 ms, idle RSS 20.2 → 24.1 MB, eval
turn 38 → 51–58 ms, 25.9 → 19.8–21.5 turns/s, full GC 5.5 → 8.9–14.4 ms,
RSS after GC 37.4 → 44 MB, the executable 12,067,768 → 13,399,800 bytes.
Bisected, measured, and fixed without leaving out a feature:

1. **The request bodies log rebuilt bodies on every round.** Each round's
   body is kept as a delta against its session's last (`observe.janet`,
   upstream's `store/bodies.lisp`). That last body was rebuilt along its
   chain from the file, a read per link, whenever another session had kept
   one in between -- every round of the bench's eight concurrent clients:
   a run made 5,300 more `openat`, 4,700 more `lseek` and 9,000 more
   `read` calls than at dc33833 (7bfc968 is where the turns-per-second
   dropped). Each round also walked its whole body byte by byte, in the
   interpreter, for the JSON path its prefix diverged in (32 ms a round
   for a megabyte), and encoded the delta with a per-byte rolling hash.
   - The fix: the log indexes each session's newest row and holds the
     bodies it kept or rebuilt lately (16, at most 16 MB), so a session's
     next body is kept against the one in memory; a rebuild that does run
     walks back only to a held body, through one file handle.  The
     diagnosis goes on from where the session's last scan stopped.  The
     delta is keyed by each window's first six bytes as one number, rolled
     a byte at a time, and runs are compared a slice at a time: a
     megabyte's delta takes about 10 ms where it took 37, and allocates
     0.9 MB where it allocated 2.9 (a `string` that copied every body
     before encoding it is gone).  The body is kept off the round's path,
     after its `turn.provider_request` fact, as upstream keeps it after
     the fact; what the log records is unchanged.
   - In-process (`test/test-footprint.janet`): sixteen sessions side by
     side, eight rounds each, a keep allocates 47 bodies' worth at
     e2d9217 and 5.8 now, counted by malloc (mallinfo2, the collector held
     off): the process's RSS growth it read before depended on the heap it
     ran in (0.3 to 3.4 bodies for the same code), the count is the same
     in any heap and at every commit since the fix; twenty rounds of a megabyte-long conversation
     took 0.68 s of diagnosis and take 0.1 s.
2. **The image had grown by 1.3 MB, 0.55 MB of it eager.** e2d9217's image
   was 4,737,000 bytes, 2,306,000 of them unmarshalled by every launch
   (1,751,000 at dc33833), 4,907 tables (3,823).
   - The cells' kit held whole module environments: every private
     binding and every imported one, 3,279 binding tables a cell can never
     reach.  The seal now slims the kit to each module's public bindings
     (`cells/slim-kit!`), and the dictionary names those views.
   - The import walk (`import/api`, `import/plan` and what they reach),
     the JPEG, GIF and WebP decoders and the ACP agent were eager, though
     only a call reaches them.  They are slots now (`slot.janet`): declared
     where they are called, packed into the image at build like the TUI
     (`lazy/pack-slots!`), deflated, and unpacked by the first call
     (`import/entry.janet` is the import walk's one door).
   - The shipped cells' files grew by 0.5 MB of packs (the channel kit's
     fonts, the Discord cell).  They are deflated with dynamic Huffman codes
     now (`zlib/deflate-packed`): 1.61 → 1.34 MB.  The TUI's pack grew
     0.61 → 0.82 MB with the TUI itself; it stays undeflated (inflating it
     would cost a shell's first frame 0.12 s).
   - Now: image 4,114,000 bytes, 1,746,000 eager, 1,730 tables.
     `test/test-footprint.janet` holds the image under 4.3 MB, its eager
     part under 1.9 MB and 2,300 tables (then; see 5 for today's limits),
     every slot packed and deflated,
     the cells deflated under half their size and the kit free of private
     bindings.
   - The guard had measured nothing: its probe ran under `janet -e`, whose
     defs land in the root environment, so the image it marshalled was a
     7-byte reference.  It runs the probe from a file now and checks that
     the image it measured is over 1 MB.  WP2's prompt and window work
     then slotted its cold code: the line shell rides the TUI's pack
     (`tui/app.janet`'s `line-shell`), the snapshot store is a slot of
     `checkpoint.janet` (`slot/stubs`), and context.txt's machinery is a
     slot (`context-file.janet`).
3. **The organism carried the TUI's pack.** A process that never opens the
   TUI (`serve`, `rpc`, `mcp`, `acp`, `worker`) lets go of it
   (`lazy/release!`), and the organism collects once it is up: idle
   anonymous memory 10.5 → 9.6 MB.
4. **Background evals sorted every eval five times a second.**
   `execs/collect-updates` sorted all of an organism's evals on each tick
   to find the few owed a frame; it collects those first.
5. **The gateway's HTTP routes were eager again.** The 75 commits after
   the fixes above (the audit's gaps, the context work, the Windows port)
   grew the image to 4,717,000 bytes, 2,153,000 eager (2,295 tables), and
   the bench to `--version` 21.3 ms, idle RSS 22.5 MB, peak 45.8 MB
   (37212b5, rebuilt and run beside it: 17.2 ms, 19.9 MB, 40.7 MB).  The
   largest eager part no launch but a page or a shell's reads ever runs was
   the gateway's HTTP routes: `api.janet` (0.14 MB of image), with
   `control.janet` and `backup.janet`.
   - They ride a slot now, declared by `gateway.janet`: each module keeps
     its routes as it loads and `install!` puts them on the gateway, which
     calls it the first time it is asked -- an HTTP request, an in-process
     `api` call, an rpc client listing or running a command
     (`gateway/ensure-routes!`).  What else `api.janet` registered at load
     stands eager where it is read without the gateway asked:
     `cell-off-refusal` (the web cell hooks it at boot) and the settings
     sheet's cell answer in `cells.janet`, the `index` command in
     `gateway.janet` (a channel's room lists the commands), reaching
     `api/index-slash` when run.  `hub.janet` and `tui/format.janet`, which
     the routes and the eager image (the TUI's pack) both reach, load
     eagerly from `main.janet`.  The WebSocket API nodecode.ai's endpoint
     rides is a slot of `provider.janet`.
   - Image 4,598,000 bytes, 1,915,000 eager, 2,293 tables.
     `test/test-footprint.janet` holds them under 4.65 MB, 1.95 MB and
     2,330 (the measure plus about 1 %, 2 % and 40 tables), checks the
     routes ride a slot, and fails 728b0f5 (4,717,497 and 2,152,649
     bytes).  The Windows image (`tools/windows-image.janet`) packs the
     same slots; its `serve` answers the routes under wine.
   - Bench, three rounds (the table above): `--version` 19.5 ms, idle RSS
     21.6 MB, peak 43.6 MB, RSS after GC 40.4 MB.  An organism a page or a
     shell has asked unpacks the routes: its idle is about 1 MB more.
   - Still above 37212b5: the rest is code and per-session state the
     features added, spread over many modules.  Most of what is left of
     the image's cost is its source maps (8 bytes of heap per bytecode
     instruction, 1.5 MB): built without them, the bench reads 17.2 ms,
     19.5 MB idle, 41.7 MB peak -- but the executable's own stack traces
     (crash reports, `NODECODE_DEBUG`) would lose their file and line, so
     they stay.

Allocation per turn (the collector held off, the organism's growth):
dc33833 2,142 KiB a text turn and 4,219 an eval turn, e2d9217 2,337 and
4,867, now 2,313 and 4,717 -- the rest is what upstream's features record
(the activity journal, the execs, the bodies log).

Bench, three rounds after these fixes (the table above): `--version` 20.0 ms,
idle RSS 20.3 MB, text turn 22.1 ms (p95 33.2), eval turn 40.0 ms,
25.6 turns/s, peak 41.4 MB, RSS after GC 37.3 MB.  dc33833, rebuilt and run
alternately on the same machine the same day: `--version` 20.4 ms, idle RSS
19.3–19.6 MB, text turn 18.0–21.8 ms, eval turn 34.1–38.1 ms,
26.8–27.2 turns/s, peak 40.4–41.0 MB, RSS after GC 36.4–36.8 MB, full GC
7.1–9.6 ms.  The full GC is the one number still well above the first
table's: it is mostly the sweep of whatever garbage the last collection
left, so it swings with where the run stops (10.8–15.3 ms here); a
collection right after another, the live heap alone, takes 2.7 ms against
dc33833's 2.4.


## Profiles and backups

`nodecode profile list|use|switch|create|delete|export|import|install|update`
(`profiles/profile-command`, upstream's words and answers; `delete` asks
for `--yes`) and the page's
`/api/gateway/profiles` routes read one table of a home's entries
(`profiles/home-entries`, upstream's `+home-entries+` with this port's
files): what a clone carries, what it shares by a link (`secrets`,
`auth.json`, the knowledge cells), what an archive ships. A clone is built
in a dot-named folder and published by one rename; a `settings` clone
leaves the channels out of its config. A home's `SOUL.md` is read and
written at `/api/gateway/profiles/soul`. A backup (`/api/gateway/backups`)
is the whole archive -- keys, secrets and the store as it reads now --
under `<home>/backups/` (0700, each archive 0600 beside a JSON note), made
and restored as one job at a time, sent from its file. A restore is a
profile of its own beside this home. Where this port differs:

- a `settings` clone carries every installed cell folder but the layer
  (Janet cells keep no installer's marker telling a shipped install from
  the operator's own);
- no wrapper command is written into `~/.local/bin`; `switch` execs
  `nodecode -p NAME` in the process's place.

`profile install URL [--name NAME]` and `profile update NAME` are
upstream's distributions: a git repository laid out as a home, cloned
shallow (one carrying a symbolic link refused), named by its
`profile.jsonc` or the repository, stamped in `distribution.json`, with
what the organism keeps for itself (the state rows, `secrets`,
`auth.json`, `/cells`) in `.git/info/exclude`; `update` is `git pull
--ff-only --autostash` in its home. `/profile` offers "Install a
distribution" and, on a home that is a git checkout, "Pull its
distribution".

## Cells hub

`hub.janet` reads Nodecode's index (`NODECODE_HUB_INDEX`) and the
community's (`NODECODE_COMMUNITY_INDEX`) in upstream's format 1, refusing a
malformed index whole, leaving out another platform's entries and the
release's names, and keeping each read under `<home>/hub/` to stand in
when a read fails. `/api/gateway/cells/hub` lists them; `nodecode add NAME`,
the page and `/cells` install an entry by name, cloned at its pinned commit,
a tree carrying a symbolic link refused, the `.hub` marker beside it.
Where this port differs: the hub's folders are written for the Common Lisp
organism, so an entry whose folder has no `cell.jdn` is listed but refused
at install, by name; entries' `depends_on` and `serves` are not read (there
are no Lisp systems here and no provider offers from the hub).
