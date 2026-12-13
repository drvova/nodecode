# Windows audit: what still assumes POSIX

A sweep of `nodecode/`, `cells/` and `tools/` for shell-outs, POSIX paths
and `HOME` readers that do not serve Windows natively. What the sweep fixed
on the way is listed last. "Owner" names the branch of the Windows work
the item belongs to: (1) owner-only ACLs, per-user folders, path
comparisons; (2) the gateway as a service; (3) sandbox and jail; "open"
for no branch yet.

Severity: **high** breaks a feature on Windows; **medium** degrades it
or answers wrongly; **low** is cosmetic, optional, or already has a
Windows branch and only the POSIX side shells out.

## Open items

| Where | What | Severity | Owner |
|---|---|---|---|
| nodecode/account.janet:336, :339; freeze.janet:342; secrets, images, home-sandbox | `os/chmod 8r600/8r700` is skipped on Windows, so secrets and per-account folders inherit the parent's ACL rather than owner-only | high | 1 |
| nodecode/util.janet:278 (temp-dir) | falls back to `/tmp` when TEMP/TMP/TMPDIR are unset | medium | 1 |
| nodecode/image/fit.janet:527 | image cache under `XDG_CACHE_HOME` else `HOME/.cache`, not `paths` (LOCALAPPDATA on Windows, as paths.janet:74 does) | medium | 1 |
| nodecode/background.janet:106, :634, :786 | gateway managed through systemctl/launchctl; `ps -axo` for the process table; no Windows service | high | 2 |
| nodecode/background.janet:426 | reads the release's `current` with `os/readlink` (a junction on Windows) | medium | 2 |
| nodecode/main.janet:557-561 | `serve` stops on SIGTERM/SIGINT only; on Windows nothing but the console's control events (or a service stop) ends it cleanly | medium | 2 |
| nodecode/sandbox.janet:94 | memory cap through `sh -c "ulimit -v"`; Windows needs a job object's memory limit | high | 3 |
| nodecode/jail.janet:195, :429 | `/tmp` and XDG folders written into the jail's environment | medium | 3 |
| nodecode/account.janet:252 | `machine-os` runs `uname -sr`; Windows answers the bare `windows` (no release) | low | open |
| nodecode/account.janet:246 | `uname -n` after COMPUTERNAME: only reached when COMPUTERNAME is unset | low | open |
| nodecode/import/sqlite.janet:34, :43 | the SQLite reader runs `python3`; Windows installs `python`/`py`, so imports of SQLite stores refuse there | medium | open |
| cells/websearch/cell.janet:1011 | pypdf fallback runs `python3` (pdftotext, found through `util/which`, is tried first) | low | open |
| cells/cyber-security/cell.janet:226 | package versions through `python3 -c` | low | open |
| nodecode/util.janet:406 (children-of) | `pgrep -P` for the POSIX tree walk; Windows walks with Toolhelp natively | low | open |
| nodecode/term/program.janet:429 | Ctrl+Z through SIGTSTP; Windows consoles have no suspend (by design) | low | open |
| nodecode/tui/composer.janet:233-235 | clipboard pictures through osascript, wl-paste, xclip (Windows reads the clipboard natively) | low | open |
| nodecode/term/terminal.janet:471 | copy through wl-copy/xclip/xsel on POSIX (Windows is native) | low | open |
| nodecode/notify.janet:78-81 | osascript / notify-send on POSIX (Windows' balloon is native) | low | open |
| nodecode/image/media.janet:110; cells/channel-kit/speech.janet:107 | ffmpeg is an optional external tool on every platform | low | open |
| nodecode/launch-args.janet:186-201; stdin.janet:81 | `/dev/stdin` on POSIX (Windows has its own branch) | low | open |
| nodecode/update.janet:74, :516, :583 | `os/readlink`/`os/symlink` on POSIX; Windows uses junctions (not verifiable under wine 9.0) | low | open |
| nodecode/archive.janet:358-375 | modes and links restored only on POSIX, by design | low | open |
| tools/install.ps1 | native: LOCALAPPDATA, Invoke-WebRequest, Get-FileHash, Expand-Archive; nothing to fix | -- | -- |
| tools/install.sh | POSIX installer; Windows uses install.ps1 | -- | -- |

## Fixed by this sweep

- Cells calling `sh -c` directly now go through `util/shell-argv` (Git for
  Windows' sh.exe there): goal, prs, channel-kit's scorer, account's
  `!command` key (a login shell), and snapshot's checkpoint diff.
- `flock(1)` is gone: team's `./note`, `./lock` and `./verify` call
  `nodecode append` / `nodecode lock` (file-lock.janet over the native
  lock), and a channel board's promote is Janet holding the board's lock.
  The team's `./log` became `./note`, so it no longer meets `LOG` on a
  file system that ignores case.
- `stty(1)` is gone: raw mode, echo, sane and the size are termios and
  TIOCGWINSZ in ncsys.c ("posix-native-tty"); the watchdog restores
  through them.
- `kill -STOP` became `sys/pid-signal` with SIGSTOP.
- `HOME` readers in the TUI (markdown, paint, dialog, commands),
  launch-args and import/worlds take `paths/account-home`, and abbreviate
  `~\` as well as `~/`.
- git runs (git.janet, snapshot.janet) keep USERPROFILE, TEMP, APPDATA
  and the like on Windows, which git needs to find its config.
- websearch finds pdftotext through `util/which`, not `sh -c command -v`.
