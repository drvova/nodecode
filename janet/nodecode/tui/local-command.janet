# local-command.janet -- `!' in the composer: a command run where this
# shell runs.
#
# SPDX-License-Identifier: MIT
#
# Port of upstream's src/tui/commands/local-command.lisp.  `!git status' and
# Enter runs `git status' on the machine this shell runs on, in its working
# directory, through sh -c.  Its output fills a view as it comes, terminal
# controls removed.  Nothing of it reaches the model on its own: Enter in
# the view puts the command and its output in the composer, a [Paste #N]
# past the paste bounds, for the person to send with a question or to
# clear.  This is the shell's own gesture, so no cell code runs here, and a
# gateway that runs elsewhere never sees the command.

(import ../util)
(import ../term/width)
(import ./dialog)
(import ./editor)
(import ./history)
(import ./composer)
(import ./model :as m)

(def kept-lines
  "The most output lines a `!' command keeps, its last ones: the view and
  what Enter attaches.  The lines before them are counted, not kept."
  2000)

(def line-characters
  "The most characters a `!' command's output line keeps, its first ones:
  the rest of the line is counted, not kept."
  2000)

(defn draft-local-command
  "The command TEXT, a composer's draft, asks to run here: what follows a
  leading `!', trimmed, \"\" for a `!' alone; nil when TEXT does not start
  with one."
  [text]
  (when (string/has-prefix? "!" text)
    (string/trim (string/slice text 1) " \t\r\n")))

(def- controls
  (peg/compile
    ~(% (any (+ (* "\e[" (any (range "\x30\x3f")) (any (range "\x20\x2f")) (range "\x40\x7e"))
                (* "\e]" (any (if-not (+ "\a" "\e\\") 1)) (+ "\a" "\e\\" -1))
                (* (+ "\eP" "\e_" "\e^" "\eX") (any (if-not "\e\\" 1)) (+ "\e\\" -1))
                (* "\e" (? (range "\x20\x2f")) (? 1))
                (/ "\t" "    ")
                (range "\x00\x08" "\x0b\x1f" "\x7f\x7f")
                (<- 1))))))

(defn sanitize
  "LINE, one line of a command's output, with its terminal controls
  removed: escape sequences (colour, cursor, titles), carriage returns and
  the other C0 controls; a tab becomes four spaces."
  [line]
  (first (peg/match controls line)))

(defn- cut
  "LINE's first LIMIT characters, and how many more it had (or nil)."
  [line limit]
  (let [n (width/char-count line)]
    (if (> n limit) [(util/clip-chars line limit) (- n limit)] [line nil])))

(defn- note-line
  "Keep RAW, a line BANG's command wrote, its controls removed and cut."
  [bang raw]
  (def [line left] (cut (sanitize raw) line-characters))
  (++ (bang :written))
  (array/push (bang :lines) (if left (string line "… [+" (util/plural left "character") " left out]") line))
  # Trimmed in steps, so a chatty command costs one copy per kept-lines
  # lines rather than one per line.
  (when (> (length (bang :lines)) (* 2 kept-lines))
    (put bang :lines (array/slice (bang :lines) (- kept-lines)))))

(defn start-local-command
  "Start LINE through sh -c in DIRECTORY (this shell's folder), its output
  read in a fiber of its own into the table this answers: :lines, the kept
  lines oldest last, :written, :exit (nil while it runs; the status, or the
  text of why it never ran)."
  [line &opt directory]
  (def bang @{:line line :directory (or directory (m/shell-folder)) :lines @[] :written 0 :exit nil :stopped false})
  (try
    (let [[r w] (os/pipe)
          # Windows: Janet makes the spawn's stdio files streams, and NUL
          # takes no completion port ("failed to listen for events"): a pipe
          # closed at once is the same empty stdin.
          null (unless util/windows? (file/open "/dev/null" :rb))
          sh (if util/windows? (util/shell-argv "") "sh")
          proc (os/spawn [(if util/windows? (first sh) sh) "-c" line] :p
                         {:in (or null :pipe) :out w :err w :cd (bang :directory)})]
      (:close w)
      (if null (file/close null) (ev/close (proc :in)))
      (put bang :proc proc)
      (ev/go (fn []
               (def buf @"")
               (defer (:close r)
                 (while (ev/read r 4096 buf)
                   (var i (string/find "\n" buf))
                   (while i
                     (note-line bang (buffer/slice buf 0 i))
                     (def tail (buffer/slice buf (inc i)))
                     (buffer/clear buf)
                     (buffer/push buf tail)
                     (set i (string/find "\n" buf)))))
               # The last line, when no newline ended it.
               (unless (empty? buf) (note-line bang (string buf)))
               (put bang :exit (or (try (os/proc-wait proc) ([_] nil)) 1)))))
    ([e] (put bang :exit (string e))))
  bang)

(defn stop-local-command
  "End BANG's command and everything it started, when it still runs."
  [bang]
  (when (and (bang :proc) (nil? (bang :exit)))
    (put bang :stopped true)
    (util/kill-tree (bang :proc))))

(defn- state-of
  "BANG as it stands: [LINES OMITTED EXIT], LINES oldest first."
  [bang]
  (def all (bang :lines))
  (def lines (if (> (length all) kept-lines) (array/slice all (- kept-lines)) all))
  [lines (- (bang :written) (length lines)) (bang :exit)])

(defn exit-words
  "How BANG ended, EXIT its status: `exit 0', `stopped', or why it never ran."
  [bang exit]
  (cond (string? exit) exit
        (bang :stopped) "stopped"
        (string "exit " exit)))


(defn attachment
  "The text Enter puts in the composer: the command, its kept output, and
  how it ended when that was not exit 0."
  [bang]
  (def [lines omitted exit] (state-of bang))
  (string "$ " (bang :line)
          (if (pos? omitted) (string "\n[" (util/plural omitted "earlier line") " left out]") "")
          (string/join (map |(string "\n" $) lines))
          (if (not= exit 0) (string "\n[" (exit-words bang exit) "]") "")))

(defn view-parts
  "BANG's view as it stands: [ROWS CONTEXT HINTS DONE]."
  [bang]
  (def [lines omitted exit] (state-of bang))
  [[;(if (pos? omitted) [(dialog/picker-row :label (string "⋮ +" (util/plural omitted "line") " hidden") :value bang :tone :muted)] [])
    ;(map |(dialog/picker-row :label $ :value bang) lines)
    # Every key of the view needs a row to land on: Enter, Ctrl+X.
    ;(if (and (empty? lines) (not (string? exit)))
       [(dialog/picker-row :label (if exit "(no output)" "(no output yet)") :value bang :tone :muted)] [])
    ;(if (string? exit) [(dialog/picker-row :label (string "error: " exit) :value bang :tone :danger)] [])]
   (string " " (if exit (exit-words bang exit) "running") " · " (util/plural (+ omitted (length lines)) "line") " ")
   (if exit
     [["enter" "attach"] ["esc" "close"] ["↑↓" "scroll"]]
     [["ctrl+x" "stop"] ["esc" "close and stop"] ["↑↓" "scroll"]])
   (truthy? exit)])

(defn refresh-view
  "Re-read BANG into DIALOG, keeping the last row highlighted while the
  reader was already there.  True when the view moved."
  [model dialog bang]
  (def [rows context hints done] (view-parts bang))
  (when done
    # Ended: nothing moves any more, so the view stops asking for ticks.
    (put dialog :on-tick nil)
    (put dialog :on-delete nil))
  (unless (and (deep= (map |($ :label) rows) (map |($ :label) (dialog :rows)))
               (= context (dialog :context))
               (deep= hints (dialog :footer-hints)))
    (def at-tail (>= (or (dialog :selection) 0) (dec (length (dialog :rows)))))
    (put dialog :rows (array ;rows))
    (put dialog :context context)
    (put dialog :footer-hints hints)
    (dialog/forget-visible-memo dialog)
    (when at-tail (put dialog :selection (max 0 (dec (length rows)))))
    true))

(defn run-local-command
  "Enter on TEXT, a draft that starts with `!': run its command here and
  open the view on it.  => nil."
  [model text]
  (def line (draft-local-command text))
  (when (empty? line)
    (composer/show-status model "Type a command after ! to run it here" :error-p true)
    (break nil))
  (when-let [gone (m/shell-folder-gone)]
    (composer/show-status model gone :error-p true)
    (break nil))
  (history/note-submitted-prompt model text)
  (editor/reset (model :editor))
  (composer/show-status model nil)
  (def bang (start-local-command line))
  (var d nil)
  (set d (dialog/open-picker-dialog
           model "Command" []
           (fn [model bang]
             (if (nil? (bang :exit))
               # Enter on a running command keeps the view: what it wrote
               # so far is not yet what it says.
               (do (dialog/set-dialog model d) "Still running: Ctrl+X stops it")
               (do (composer/attach-composer-paste model (attachment bang))
                 (string "Attached: $ " (util/first-line (bang :line))))))
           :kind :local-command
           :subtitle (string "$ " (util/first-line line))
           :empty-label "No output yet"
           :on-cancel (fn [model] (stop-local-command bang))
           # No notice: the header says `stopped' once it has.
           :on-delete (fn [model bang] (stop-local-command bang) nil)
           :on-tick (fn [model dialog] (refresh-view model dialog bang))))
  (refresh-view model d bang)
  nil)
