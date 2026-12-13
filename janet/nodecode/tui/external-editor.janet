# external-editor.janet -- Ctrl+G: the draft in the person's own editor.
#
# SPDX-License-Identifier: MIT
#
# After prime-agent's pa-tui external_editor.rs (pi's openExternalEditor).
# The draft goes to a temp file of its own (.md, so the editor colours it
# as markdown); the program lends the terminal out (term/program's
# hand-over), and `$VISUAL', else `$EDITOR', else vi (on Windows Notepad,
# the editor every Windows has) runs on the file through sh, as git runs
# its editor, so "code -w" keeps its argument.  On Windows with no Git for
# Windows' sh.exe, the command's words are started as they are.
# What the editor saved comes back as the draft.  A nonzero exit keeps the
# draft and says so; an unchanged or emptied file keeps it quietly.

(import ../util)
(import ../term/message :as msg)
(import ./editor)
(import ./composer)
(import ./history)

(defn editor-command
  "The editor command GETENV (os/getenv by default) names: VISUAL, else
  EDITOR, an empty one passed over; when neither names one, vi, or on
  Windows (WINDOWS, this platform by default) notepad."
  [&opt getenv windows]
  (default getenv os/getenv)
  (default windows util/windows?)
  (defn configured [name] (let [v (getenv name)] (and v (pos? (length (string/trim v))) v)))
  (or (configured "VISUAL") (configured "EDITOR") (if windows "notepad" "vi")))

(defn editor-argv
  "The argv running editor COMMAND on PATH: through the shell, as git runs
  its editor; on Windows without a shell (no Git for Windows), COMMAND's
  words and PATH as they are."
  [command path]
  (if (and util/windows? (nil? (util/windows-shell)))
    [;(filter |(not (empty? $)) (string/split " " command)) path]
    [;(util/shell-argv (string command " \"$@\"")) command path]))

(var- drafts "The drafts this process opened, numbering each one's file." 0)

(defn draft-path
  "A fresh temp file name for one draft: the pid and a per-process count,
  so two shells' drafts never share a name."
  []
  (++ drafts)
  (string (util/temp-dir) "/nodecode-draft-" (os/getpid) "-" drafts ".md"))

(defn edit-text
  "Run COMMAND on a temp file holding TEXT and answer what came of it:
  {:text SAVED} once the editor exits 0, SAVED its one trailing newline
  dropped; {:exit CODE} when it exits otherwise; {:error WHY} when the file
  could not be written or read back, or the editor not started.  STDIO, a
  file, is the editor's stdin, stdout and stderr (the terminal); this
  process's own when nil.  The file is made owner-only and never over an
  existing path, and removed on every path past its creation."
  [command text &named stdio]
  (def path (draft-path))
  (def made (try (os/open path :wce 8r600) ([e] (string e))))
  # On Windows the mode is no access list: the draft is made its owner's there.
  (when (and util/windows? (not (string? made))) (util/owner-only! path 8r600))
  (if (string? made)
    {:error (string "could not write the draft to " path ": " made)}
    (do
      (def outcome
        (try
          (do
            (defer (:close made) (ev/write made text))
            (def argv (editor-argv command path))
            (def code (if stdio
                        (os/execute argv :p {:in stdio :out stdio :err stdio})
                        (os/execute argv :p)))
            (if (zero? code)
              (let [saved (string (slurp path))]
                {:text (if (string/has-suffix? "\n" saved) (string/slice saved 0 -2) saved)})
              {:exit code}))
          ([e] {:error (string e)})))
      (try (os/rm path) ([_] nil))
      outcome)))

(defn- open-terminal
  "The terminal as a file for the editor's stdio, or nil (Windows, where
  the console is shared; or no terminal at all)."
  []
  (unless util/windows? (try (file/open "/dev/tty" :r+) ([_] nil))))

(defn edited
  "The message EDIT-TEXT's RESULT for the draft DRAFT under COMMAND folds
  back into the shell as."
  [command draft result]
  @{:type :external-edited :command command :draft draft :result result})

(defn external-editor-command
  "Ctrl+G: the command that lends the terminal to the editor on MODEL's
  draft and sends back what it saved (`take-edit`).  COMMAND and GETENV
  stand in for the environment's editor."
  [model &named command getenv]
  (def cmd (or command (editor-command getenv)))
  (def draft (composer/composer-draft model))
  (msg/hand-over-cmd
    (fn []
      (def tty (open-terminal))
      (defer (when tty (file/close tty))
        (edited cmd draft (edit-text cmd draft :stdio tty))))))

(defn take-edit
  "Fold M, an `edited` message, into MODEL: the saved text becomes the
  draft (an emptied file clears it, as prime does); an unchanged file
  leaves it; a nonzero exit or a failure keeps it and says so in the
  composer status."
  [model m]
  (def result (m :result))
  (def text (result :text))
  (cond
    (result :error) (composer/show-status model (string "Editor: " (result :error)) :error-p true)
    (result :exit) (composer/show-status model (string "Editor `" (m :command) "` exited " (result :exit)
                                                       "; the draft is kept")
                                         :error-p true)
    (= text (m :draft)) nil
    (let [ed (model :editor)]
      (editor/reset ed)
      (editor/insert ed text)
      (history/reset-history-navigation model)
      (put model :suggestion-selection 0)
      (composer/show-status model nil)))
  model)
