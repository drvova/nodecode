# open-effect.janet -- the open effect a command's answer carries: a session
# in a new tab of this shell's own terminal.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/commands/open-effect.lisp (and client.lisp's
# open-session-argv and shell-resume-argv).  A cell's command runs in the
# gateway, which does not know the person's terminal; the shell that ran
# the command does.  So the answer names the session -- {open: ID, prompt:
# P} -- and this shell opens it where it runs, as `nodecode resume ID --
# PROMPT' in a new tab of the terminal it sits in, over ssh and inside tmux
# alike.  A shell under no terminal it can drive does not name "open" among
# the effects it performs (shell-effect-names), so the command words its
# text for that: the line that opens the session by hand.

(import ../util)
(import ../sys)
(import ../paths)
(import ../term/program)

(defn terminal-tab-command
  "[COMMAND DETACH]: the command that runs ARGV in a new tab of the terminal
  this shell runs in -- a window or a pane where that terminal opens no tab
  from outside -- and whether it must run detached; nil when the
  environment GETENV reads names no terminal this shell can drive.  The
  innermost wins: a tmux inside kitty opens a tmux window."
  [argv &named directory title getenv darwin]
  (default directory (os/cwd))
  (default title "nodecode")
  (default getenv os/getenv)
  (default darwin (= :macos (os/which)))
  (defn env [name] (let [v (getenv name)] (and v (pos? (length v)) v)))
  (cond
    (env "TMUX") [["tmux" "new-window" "-c" directory "-n" title "--" ;argv] false]
    (env "ZELLIJ") [["zellij" "run" "--cwd" directory "--name" title "--" ;argv] false]
    (env "STY") [["screen" "-X" "screen" "-t" title ;argv] false]
    (env "WEZTERM_PANE") [["wezterm" "cli" "spawn" "--cwd" directory "--" ;argv] false]
    (env "KITTY_LISTEN_ON")
    [["kitty" "@" "--to" (env "KITTY_LISTEN_ON") "launch" "--type=tab" "--cwd" directory "--tab-title" title ;argv] false]
    (env "WT_SESSION") [["wt" "-w" "0" "new-tab" "-d" directory "--title" title ;argv] false]
    (= (env "TERM_PROGRAM") "ghostty")
    (if darwin
      [["open" "-na" "Ghostty" "--args" (string "--working-directory=" directory) "-e" ;argv] false]
      [["ghostty" (string "--working-directory=" directory) "-e" ;argv] true])))

(defn shell-effect-names
  "The effects this shell performs, as POST /api/gateway/slash names them:
  the clipboard, draft and dismissal always, and open where the terminal
  GETENV reads is one this shell can open a tab in."
  [&named getenv]
  (if (terminal-tab-command ["nodecode"] :directory "/" :getenv getenv)
    ["clipboard" "draft" "dismiss" "open"]
    ["clipboard" "draft" "dismiss"]))

(defn shell-word
  "WORD as one POSIX shell word: as it is when nothing in it is special,
  else single-quoted, a quote inside it closed, escaped and reopened."
  [word]
  (if (and (pos? (length word))
           (all |(or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (string/check-set "-_./:=@%+," (string/from-bytes $)))
                word))
    word
    (string "'" (string/replace-all "'" "'\\''" word) "'")))

(defn shell-resume-argv
  "The command that opens a shell on SESSION-ID in this home again."
  [session-id]
  (def home (string/trimr (paths/home) "/"))
  (cond (= home (string/trimr (paths/default-home) "/")) ["nodecode" "resume" session-id]
        (and (= (util/dirname home) (paths/profiles-dir)) (paths/profile-name? (util/basename home)))
        ["nodecode" "-p" (util/basename home) "resume" session-id]
        # A custom $NODECODE_HOME is no profile -p can name.
        ["env" (string "NODECODE_HOME=" home) "nodecode" "resume" session-id]))

(defn open-session-argv
  "The command that opens a shell on SESSION-ID in this home, PROMPT, when
  given, its first prompt: `nodecode resume SESSION-ID -- PROMPT'."
  [session-id first-prompt]
  [;(shell-resume-argv session-id) ;(if first-prompt ["--" first-prompt] [])])

(defn- run-bounded
  "Run COMMAND to its end or SECONDS: [status err-text]."
  [command seconds]
  (def proc (os/spawn command :p {:in :pipe :out :pipe :err :pipe}))
  (ev/close (proc :in))
  (def err @"")
  (def status
    (try (ev/with-deadline seconds
           (ev/gather (ev/read (proc :out) :all @"") (ev/read (proc :err) :all err))
           (os/proc-wait proc))
      ([_] (try (os/proc-kill proc) ([_] nil)) :timeout)))
  (try (os/proc-close proc) ([_] nil))
  [status (string err)])

(defn- spawn-detached
  "Start COMMAND apart from this process, its output appended to LOG: on
  Windows one CreateProcess (sys/spawn-detached), on POSIX through sh's &."
  [command log]
  (util/mkdirp (util/dirname log))
  (if util/windows?
    (sys/spawn-detached (map string command) log)
    (os/execute ["/bin/sh" "-c" "\"$@\" </dev/null >>\"$0\" 2>&1 &" log ;command] :p)))

(defn open-session-tab
  "Open SESSION in a new tab of this shell's terminal, PROMPT its first
  prompt => [notice error-p]: where it opened, or the line that opens it by
  hand.  The terminal's verb runs to its exit, five seconds at most, so
  `opened' is said only once the terminal took it."
  [session first-prompt]
  (def argv (open-session-argv session first-prompt))
  (def [command detach] (or (terminal-tab-command argv) [nil nil]))
  (defn by-hand [why]
    [(string "Open it in a terminal: `" (string/join (map shell-word argv) " ") "`"
             (if (and why (pos? (length why))) (string " (" why ")") ""))
     true])
  (cond
    (nil? command) (by-hand nil)
    detach (if (try (do (spawn-detached command (util/path-join (paths/cache-dir) "open-session.log")) true) ([_] false))
             [(string "Opened " session " in a new " (first command) " window") false]
             (by-hand nil))
    (let [[status err] (try (run-bounded command 5) ([e] [:failed (string e)]))]
      (if (= 0 status)
        [(string "Opened " session " in a new " (first command) " "
                 (if (index-of (first command) ["tmux" "screen"]) "window" "tab")) false]
        (by-hand (string/trim err " \n"))))))

(defn perform-open-effect
  "Open SESSION, PROMPT its first prompt, in a new tab of MODEL's terminal,
  saying in the composer status what became of it: off the loop, as a
  terminal's verb may take its time; at once without a program (a test)."
  [model session first-prompt show]
  (if-let [prog (model :program)]
    (ev/go (fn []
             (def [text error-p] (open-session-tab session first-prompt))
             (program/send prog @{:type :slash-output :text text :error-p error-p})))
    (let [[text error-p] (open-session-tab session first-prompt)]
      (show model text error-p))))

