# sys.janet -- the one doorway to the native module (TLS, digests, the
# primitives voice encryption needs, locks).
#
# SPDX-License-Identifier: MIT

(import /build/ncsys :as n)

(def tls-context n/context)
(def tls-client n/client)
(def tls-handshake n/handshake)
(def tls-feed n/feed)
(def tls-eof n/eof)
(def tls-take n/take)
(def tls-write n/write)
(def tls-read n/read)
(def tls-close n/close)
(def tls-peer-facts n/peer-facts)
(def sha1 n/sha1)
(def sha256 n/sha256)
(def random-bytes n/random)
(def openssl-version n/openssl-version)
(def try-lock n/try-lock)
(def unlock n/unlock)
(def lock-held? n/lock-held?)
# Cryptographic primitives Discord voice's DAVE/MLS and transport need (see
# native/ncsys.c): keys are raw octets, digests and ciphers keywords.
(def hmac n/hmac)
(def hkdf-extract n/hkdf-extract)
(def hkdf-expand n/hkdf-expand)
(def aead-seal n/aead-seal)
(def aead-open n/aead-open)
(def ec-generate n/ec-generate)
(def ec-public n/ec-public)
(def ec-dh n/ec-dh)
(def ec-sign n/ec-sign)
(def ec-verify n/ec-verify)
# Windows (native/ncsys.c's Windows section; each refuses elsewhere): the
# console, junctions, the directory change feed, detached and successor
# processes, job objects, a rename over a file.
(def console-mode n/console-mode)
(def console-set-mode n/console-set-mode)
(def console-code-pages n/console-code-pages)
(def console-set-code-pages n/console-set-code-pages)
(def console-size n/console-size)
(def console-read n/console-read)
(def console-wait n/console-wait)
(def console-inject n/console-inject)
(def exit-process n/exit-process)
(def console-write n/console-write)
(def console-close n/console-close)
(def junction-create n/junction-create)
(def link-target n/link-target)
(def touch-folder n/touch-folder)
(def journal-open n/journal-open)
(def journal-harvest n/journal-harvest)
(def journal-close n/journal-close)
(def spawn-detached n/spawn-detached)
(def start-successor n/start-successor)
(def windows-stdin-kind n/stdin-kind)
(def job-enroll n/job-enroll)
(def job-kill n/job-kill)
(def job-release n/job-release)
(def replace-file n/replace-file)
(def final-path n/final-path)
(def self-path n/self-path)
# The desktop (native/ncsys.c's win-native-desktop block): a bitmap's
# pixels everywhere; the clipboard and the notice on Windows alone.
(def dib-pixels n/dib-pixels)
(def clipboard-image n/clipboard-image)
(def clipboard-text n/clipboard-text)
(def clipboard-set-text n/clipboard-set-text)
(def clipboard-put n/clipboard-put)
(def desktop-notice n/desktop-notice)

# ---- win-native-proc: one platform layer, Win32 on Windows, POSIX
# elsewhere (native/ncsys.c's block of that name).
(def modified
  "PATH's modification time in seconds since the epoch, its fraction kept
  (os/stat's :modified is whole seconds); nil when nothing is there."
  n/modified)
(def pid-live?
  "Whether process PID exists: OpenProcess and GetExitCodeProcess
  (STILL_ACTIVE) on Windows, kill(PID, 0) on POSIX."
  n/pid-live?)
(def pid-signal "POSIX: kill(2) SIGNAL (a number) to PID; whether delivered." n/pid-signal)
(def pid-kill-tree
  "Windows: end PID and every process descended from it, the deepest first
  (a Toolhelp snapshot, TerminateProcess); how many ended."
  n/pid-kill-tree)
(def write-at
  "Make the file at PATH its first OFFSET bytes followed by BYTES, or leave
  it those OFFSET bytes and raise the system's reason alone."
  n/write-at)
(def shell-open "Windows: TARGET to the shell's open verb (ShellExecuteExW); whether it took." n/shell-open)
(def pixels-png
  "Windows: RGB (3) or RGBA (4) pixel rows as a PNG's bytes, encoded by the
  Windows Imaging Component; nil when it could not."
  n/pixels-png)

(defn- display? []
  (some |(let [v (os/getenv $)] (and v (not= "" (string/trim v)))) ["WAYLAND_DISPLAY" "DISPLAY"]))

(defn open-argv
  "The POSIX opener's argv for TARGET on OS (default this one): open(1) on
  macOS, xdg-open elsewhere where WAYLAND_DISPLAY or DISPLAY names a
  display; nil where nothing can show it (an ssh session).  Windows opens
  through no program (`open-target`)."
  [target &opt os]
  (case (or os (os/which))
    :windows nil
    :macos ["open" target]
    (when (display?) ["xdg-open" target])))

(defn open-target
  "Hand TARGET -- a web URL, a file URI or a path -- to the desktop's own
  opener, detached: on Windows the shell's open verb (ShellExecuteExW), on
  macOS open(1), elsewhere xdg-open(1) (`open-argv`), its output appended
  to LOG when given, else dropped.  => true once the opener took it, nil
  where none can show it or it could not start."
  [target &opt log]
  (when (bytes? target)
    (if (= :windows (os/which))
      (when (try (n/shell-open (string target)) ([_] false)) true)
      (when-let [argv (open-argv (string target))]
        (try
          (with [null (file/open "/dev/null" :r)]
            (with [sink (file/open (or log "/dev/null") (if log :ab :w))]
              (os/spawn argv :p {:in null :out sink :err sink})
              true))
          ([_] nil))))))

# ---- win-native-rest (native/ncsys.c's block of that name): the console's
# control events and its lines, a file's identity, symbolic links.
(def console-ctrl-arm
  "Windows: take the console's control events from here on: Ctrl-C and
  Ctrl-Break no longer end the process (`console-ctrl-take` reads them), and
  a closing console waits up to HOLD-MS (4500) for `console-ctrl-done`."
  n/console-ctrl-arm)
(def console-ctrl-disarm "Windows: the console's control events end the process again." n/console-ctrl-disarm)
(def console-ctrl-take
  "Windows: the control events since the last take: an :interrupt for each
  Ctrl-C or Ctrl-Break, then :close, :logoff or :shutdown while the console
  ends."
  n/console-ctrl-take)
(def console-ctrl-done "Windows: a closing console's wait is over." n/console-ctrl-done)
(def console-read-line
  "Windows: one line typed at the console (ReadConsoleW, cooked), UTF-8
  without its ending; :interrupt when a Ctrl-C cut it short; nil at the end
  of input or without a console.  Blocks: a reader thread's call."
  n/console-read-line)
(def file-id
  "The identity of what PATH names, links followed -- VOLUME:INDEX on
  Windows, DEV:INO on POSIX -- or nil.  Janet's os/stat has no inode on
  Windows."
  n/file-id)
(def symlink-create
  "Windows: a symbolic link at LINK naming TARGET (a folder's with FOLDER),
  made without a privilege where Developer Mode allows; true, or nil when
  Windows grants no link."
  n/symlink-create)
(def os-version "Windows: the running Windows' MAJOR.MINOR.BUILD (RtlGetVersion), or nil." n/os-version)

# ---- win-native-sandbox (native/ncsys.c's block of that name): the eval
# worker's job object, and the --sandbox jail's ACLs and restricted token.
(def job-confine
  "Windows: put this process in a job object of its own -- MEMORY-MB of
  committed memory at most (0: no bound), the UI limits (no clipboard,
  desktops, display settings, global atoms, foreign USER handles, system
  parameters, logoff) -- its children held in it and ended with it."
  n/job-confine)
(def memory-cap
  "macOS: end this process once its footprint passes MB megabytes, by a
  watcher thread -- macOS enforces no `ulimit -v'; true once set, nil off
  macOS."
  n/memory-cap)
(def acl-set
  "Windows: PATH's explicit entries for SID (S-1-...) replaced by MODES, a
  list of :read, :modify, :deny-read, :deny-write; inherited within a folder."
  n/acl-set)
(def acl-sids "Windows: PATH's DACL as [kind sid mask inherited] rows, or nil." n/acl-sids)
(def jail-run
  "Windows: run ARGV under this process's token restricted to JAIL-SID,
  Everyone, Users, RESTRICTED and the logon session, no privileges, ENV its
  whole environment, on this process's standard handles; its exit code."
  n/jail-run)
# ---- win-native-service (native/ncsys.c's block of that name): the
# gateway's Task Scheduler task, its stop event, its console, the process
# table's parents.
(def task-register "Windows: register the Task Scheduler task NAME from its XML definition (this user's, interactive logon); true." n/task-register)
(def task-delete "Windows: delete the task NAME; true, nil when there was none." n/task-delete)
(def task-state "Windows: the task NAME as {:enabled :state :last-result :pids}, nil when none is registered." n/task-state)
(def task-control "Windows: :run, :stop, :enable or :disable the task NAME; true, nil when there is none." n/task-control)
(def stop-event-open "Windows: the named event NAME, made when none is, reset." n/stop-event-open)
(def stop-event-wait "Windows: whether EVENT is signalled within MS milliseconds." n/stop-event-wait)
(def stop-event-close "Windows: let go of EVENT." n/stop-event-close)
(def stop-event-set "Windows: signal the named event NAME; true, nil when no process holds it." n/stop-event-set)
(def console-detach "Windows: alone on a console of its own, let go of it and write stdout and stderr to LOG; whether it did." n/console-detach)
(def console-free "Windows: let go of this process's console; whether there was one." n/console-free)
(def process-parents "Windows: every process's parent pid, {pid ppid ...}." n/process-parents)
# ---- win-native-private (native/ncsys.c's block of that name): what 0600
# and 0700 are on Windows, and its per-user folders.
(def owner-only
  "Windows: PATH's DACL made protected with one ACE, full control for this
  process's user (a FOLDER's inherited by what is made in it); whether it
  took."
  n/owner-only)
(def owner-only?
  "Windows: whether PATH's DACL is protected and admits this process's user
  alone; nil when it cannot be read."
  n/owner-only?)
(def known-folder
  "Windows: :profile, :local-app-data or :roaming-app-data's path
  (SHGetKnownFolderPath), or nil."
  n/known-folder)
(def temp-path "Windows: the user's temporary folder (GetTempPathW), or nil." n/temp-path)
# ---- posix-native-tty (native/ncsys.c's block of that name): the
# terminal's attributes and size by termios and TIOCGWINSZ, in place of
# stty(1); each refuses on Windows, where the console calls stand in.
(def tty-attributes "POSIX: PATH's terminal attributes (opaque bytes), nil for no terminal." n/tty-attributes)
(def tty-set-attributes "POSIX: set attributes tty-attributes answered; whether it took." n/tty-set-attributes)
(def tty-raw "POSIX: PATH raw, as the port's stty line set it (output processing kept); whether it took." n/tty-raw)
(def tty-echo "POSIX: PATH's echo ON or off; whether it took." n/tty-echo)
(def tty-sane "POSIX: `stty sane`'s attributes on PATH; whether it took." n/tty-sane)
(def tty-size "POSIX: [columns rows] of the terminal at PATH, nil when none." n/tty-size)
(def tty-resizes
  "POSIX: how many times the terminal was given a size (SIGWINCH, which
  Janet's os/sigaction does not know) since the first call."
  n/tty-resizes)
(def tty-poll-open
  "POSIX: a descriptor of its own on the terminal at PATH, read with
  tty-poll-read: macOS's and the BSDs' kqueue reports no terminal readable,
  so the event loop cannot wait on one there."
  n/tty-poll-open)
(def tty-poll-read
  "POSIX: up to N bytes from FD once some wait, waiting at most MS
  milliseconds (select): a string, :timeout, or nil at the end."
  n/tty-poll-read)
(def tty-poll-write
  "POSIX: write BYTES to the tty-poll-open descriptor FD, waiting at most MS
  milliseconds for room: how many went (0: none in time), nil when the
  terminal is gone."
  n/tty-poll-write)
(def tty-poll-close "POSIX: let go of a tty-poll-open descriptor." n/tty-poll-close)
