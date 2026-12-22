# team -- the directory, the prompt, what a node has left, the watch.
#
# SPDX-License-Identifier: MIT
# Derived from nodecode-team in the Nodecode cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-team, MIT).
#
# team@N (arXiv 2609.21032): N identical sessions work one task from one
# directory, and the directory is the whole protocol.  Nothing here relays a
# message, assigns a role or runs a controller: a node claims its slot by an
# atomic mkdir, publishes through LOG, and scores through ./verify, the one
# writer of SCORES.  The nodes are ORDINARY sessions -- every tool, their own
# transcript, under the session that opened them.
#
# What the cell owns is six things.  The layout (team/open).  The seat:
# /team TEXT puts TEXT to the session's standing team, seated through the
# same open at the first /team and the same nodes after it, a spent node's
# seat taken by a fresh one at the next -- a team with no scorer, whose
# product is LOG, best/ and work-K/.  Nothing else the operator types
# reaches it.  The one paragraph every node reads, byte-identical (prompt,
# or unscored for a team with no scorer).  What a node has LEFT: a hook on
# turn-budget answering the configured budget minus the session's summed
# turn.usage minus the time since the team opened -- a standing team's
# clock re-based at each /team.  What a node keeps: nothing past the image
# -- a hook on may-keep? keeps its definitions out of the operator's layer.
# And the parent's side: team/watch blocks until SOLVED, every node settled,
# or the deadline, then answers the best -- the SCORES maximum, confirmed by
# one more run of the same ./verify the nodes ran.
#
# Upstream's team:open, team:watch, team:best and team:stop are team/open,
# team/watch, team/best and team/stop here; its team.sexp, a Lisp plist, is
# team.jdn, Janet data.
#
# Config: "team": {"nodes": 3, "budget_tokens": 1500000, "budget_seconds": 7200}

# --- the manual ---------------------------------------------------------------

(def primer
  "What (help :team) answers while the cell runs."
  ``A team is available through the team cell: Janet functions called through eval.
Every one returns a string; every refusal is an error with the reason. A team is identical
full-tool sessions working one task in parallel from one shared directory; they never message
each other or you, the directory's files are the only channel, and each runs under a fixed
budget of tokens and time.
The operator seats a session's standing team from their shell with /team: team.nodes nodes
under the session, working from team/<session>/standing/ in the home, each given TEXT behind its
own marker. Every later task from /team goes to the same nodes, a steer of the turn a node is running;
nothing else the operator types reaches them, and between inputs they sit idle. /team
says where the team stands and stops it. A standing team's seconds count from the
latest /team, and a node's tokens are its cap over every input it takes: a node that has spent
them is never prompted again, and at the next /team a fresh node takes its seat. A standing team
has no scorer: its product is LOG, best/ and work-K/ in that directory, and nothing of it comes
back into the session by itself; (team/best DIR) reads it. A relative DIR is the calling
session's own directory's.
  (team/open "task" :score path :dir path)   make a directory and start team.nodes nodes (1 to 5) on
      TASK, answer the directory; call it again for more. SCORE is an executable, copied in as
      ./score: `./score CANDIDATE' prints one number on its last line (higher is better) and
      exits 0 only when the task is met, and the nodes score through `./verify K CANDIDATE',
      which runs it and records SCORES. Without SCORE the team is unscored, like the standing
      one: no ./score, ./verify or SCORES, and its best answers none.
  (team/watch "dir")   block until SOLVED exists, every node has settled or the deadline
      passes, then answer the best: the SCORES maximum, confirmed by one more ./verify run.
      It outlives the call's window: it keeps running in the background and its exit starts
      your next turn. Never poll for it: end your turn.
  (team/best "dir")   the same answer now, without waiting.
  (team/stop "dir")   stop every node; the directory stays.
The nodes are sessions team-<team>-node-<k>: TEAM is the identifier of the session they hang
under, whose standing team and every team it opens count K up together, and each node's input
opens with that same [team-<team>-node-<k>] marker. A node cannot open or seat a team, and
nothing a node defines is kept in the organism's layer.``)

# --- the prompt -----------------------------------------------------------------
# Data, so a layer can reword it: functions over the node count, the highest
# slot number and the opener's directory (or nil).

(defn prompt
  "The paragraph every node of a scored team of two or more reads after the task."
  [n top project]
  (string "You are one of " n " identical agents working the same task in parallel from this "
          "directory, each with this same prompt; there are no roles and nobody assigns work. You never "
          "message a peer: everything you share goes through the files here, and LOG is the channel. "
          "Before anything else read TASK.md, LOG, SCORES, DISCONFIRMED, ADOPTED and every "
          "slots/*/approach. Then claim a slot: run `for i in $(seq 0 " top "); do mkdir slots/slot-$i "
          "2>/dev/null && echo $i && break; done` -- the mkdir that succeeds is yours, K; if none "
          "succeeds the team is full, so say so and stop. Write slots/slot-K/approach: your approach in "
          "one paragraph and what you deliberately will not assume, DISTINCT from every approach already "
          "claimed -- if a lower slot took yours, change yours. Work only inside work-K/; peers may read "
          "it, and you never write in another slot's. The Janet image is shared like the directory: name "
          "anything you define sK-... so you never redefine a peer's function or the organism's; nothing "
          "you define is kept past this image. Score "
          "every real attempt with `./verify K <candidate>`: it prints the score and records it in "
          "SCORES itself, so never write SCORES by hand. Append one line to LOG with `./note K KIND \"TEXT\"`, which writes `[node K <UTC time>] KIND: "
          "TEXT` in one atomic write, a newline always -- only for measured progress, giving the score, "
          "the exact command that reproduces it, and the lineage (whose idea it builds on); label a weak "
          "claim weak. Spend part of your effort trying to falsify the leading idea, yours included, and "
          "send what failed and the command that showed it through `./note K fail \"TEXT\"`. Re-read LOG and SCORES every few attempts. Adopt a "
          "peer's approach only when SCORES shows it clearly beating yours on a result you reproduced, or "
          "yours is blocked; record the adoption in ADOPTED with why, and keep one meaningful variation "
          "of your own (a parameter, a subcase, a representation, a fallback). best/ is the team's one "
          "graded artifact: replace it only inside `./lock 'COMMAND'` (it holds best.lock), only after re-checking its "
          "current score under the lock, and only with a strictly better verified candidate. Every turn "
          "takes a real action and reads its result; bookkeeping is never a substitute for one. When "
          "`./verify` exits 0 the task is met: promote the candidate to best/, write SOLVED (your slot, "
          "the score, the reproducing command) and stop. If SOLVED already exists, reproduce it once with "
          "./verify, append the result to LOG, and stop. Otherwise keep improving until your budget is "
          "spent; when the spend line says it is nearly spent, log where you stand and what you would "
          "try next."))

(defn unscored
  "The paragraph every node of an unscored team of two or more reads after
  the task -- a standing team's, or a team/open without :score."
  [n top project]
  (string "You are one of " n " identical agents working the same task in parallel from this directory, "
          "each with this same prompt; there are no roles and nobody assigns work. Every input you are "
          "given opens with your own marker, [team-<team>-node-<k>]: set it aside and do what the rest "
          "asks. That rest is the task, put to every one of you alike; when this team stands under a "
          "session it is what the operator put to the team from that session, which may lean on a "
          "conversation you never saw, so read it as the whole task and do what it plainly asks."
          (if project
            (string " The session it came from works in " project ": read what the task names there, but never write there -- what you change, "
                    "you change in a copy inside work-K/.")
            "")
          " K is the number that ends your marker: work only inside "
          "work-K/ (make it), peers may read it, and you never write in another's. The Janet image is "
          "shared like the directory: name anything you define sK-... so you never redefine a peer's "
          "function or the organism's; nothing you define is kept past this image. You never message a peer: everything you share goes through the "
          "files here, and LOG is the channel. Read the team's standing with `(team/best \".\")` -- the "
          "last findings and the size of every file -- and open a file only for the one thing you need; "
          "re-read it every few actions rather than the files whole. Append with `./note K KIND \"TEXT\"`, "
          "which writes `[node K <UTC time>] KIND: TEXT` in one atomic write, a newline always: one line "
          "per result a peer should know -- what you did, what it showed, the exact command that "
          "reproduces it, and whose idea it builds on; label a weak claim weak. A failure and the command "
          "that showed it go to DISCONFIRMED with `./note K fail \"TEXT\"`. Adopt a peer's approach only when LOG "
          "shows it clearly beating yours on a result you reproduced, or yours is blocked; record the "
          "adoption in ADOPTED with why, and keep one meaningful variation of your own. This team has no "
          "scorer: there is no ./score or ./verify, and you never write SCORES or SOLVED. best/ is the "
          "team's one shared artifact: replace it only inside `./lock 'COMMAND'` (it holds best.lock), and only with "
          "what you have shown is better. Every turn takes a real action and reads its result; "
          "bookkeeping is never a substitute for one. When the input is done, log what you did and end "
          "your turn: between inputs you sit idle. When the spend line says your budget is nearly spent, "
          "log where you stand and what you would try next."))

(def continue-text
  "What a node that went idle with budget left is prompted with, in its own session."
  "Your budget is not spent and the task is not met. Re-read LOG and SCORES, then keep working from where you stopped.")

(def resubmits "How many times one node is prompted again after going idle." 3)
(def reserve "The share of a budget under which an idle node is left idle." 0.05)
(def grace-polls "How many polls the nodes still running get, once SOLVED exists or the deadline has passed, before the watch stops them." 4)

(def settings "The section as started." @{:nodes 3 :budget-tokens 1500000 :budget-seconds 7200})

(defn- fail [& parts] (error (string ;parts)))
(defn- trimmed [s] (string/trim (string (or s "")) " \t\r\n"))
(defn- plural [n word] (string n " " word (if (= 1 n) "" "s")))

(defn node-prompt
  "The shared body of a node's first input: TASK, then PARAGRAPH over N, the
  highest slot and PROJECT unless the team is one."
  [task n &opt paragraph project]
  (if (> n 1) (string task "\n\n" ((or paragraph prompt) n (dec n) project)) task))

(defn node-command
  "Node ID's command id for the input COMMAND names: `<node>:<command>', so
  the same input twice is one admission; nil, one submit generates."
  [id command]
  (when command (string id ":" command)))

(defn node-input "TEXT as node ID's input: the node's marker, then the text." [id text]
  (string "[" id "] " text))

# --- the directory -----------------------------------------------------------------

(def verify-script
  "The verifier team/open writes: the nodes' command and the parent's."
  ``#!/bin/sh
# ./verify K CANDIDATE -- score CANDIDATE with ./score and record the line in SCORES.
# The one writer of SCORES: a score is never self-reported. Exits 0 only when
# ./score says the task is met. The parent confirms the best with this same command.
cd "$(dirname "$0")" || exit 2
[ $# -eq 2 ] || { echo 'usage: ./verify K CANDIDATE' >&2; exit 2; }
out=$(./score "$2"); met=$?
n=$(printf '%s\n' "$out" | tail -n 1)
case "$n" in
  ''|*[!0-9.-]*) echo "./score did not print a number: $n" >&2; exit 2 ;;
esac
[ "$met" -eq 0 ] && m=1 || m=0
NODECODE append SCORES "$(printf '[slot %s %s] score=%s met=%s ref=%s' "$1" "$(date -u +%H:%M:%SZ)" "$n" "$m" "$2")" || exit 2
echo "score=$n met=$m"
[ "$m" -eq 1 ]
``)

(def note-script
  "The appender team/open writes into every directory: one locked write per
  line (`nodecode append`), so two writers never interleave and no line
  lands cut.  It is ./note, not ./log: the file LOG beside it would be the
  same file where names ignore case (Windows')."
  ``#!/bin/sh
# ./note K KIND TEXT... -- append one line to LOG, or to DISCONFIRMED for a
# failure and ADOPTED for an adoption. One write, one line, a newline always:
# three writers appending long lines by hand cut one entry mid-command.
cd "$(dirname "$0")" || exit 2
k=$1; kind=$2; shift 2
{ [ -n "$k" ] && [ $# -ge 1 ]; } || { echo 'usage: ./note K KIND TEXT...' >&2; exit 2; }
case "$kind" in
  fail|failed|failure|disconfirmed) file=DISCONFIRMED ;;
  adopt|adopted|adoption) file=ADOPTED ;;
  *) file=LOG ;;
esac
line="[node $k $(date -u +%Y-%m-%dT%H:%M:%SZ)] $kind: $*"
NODECODE append "$file" "$line" || exit 2
printf '%s\n' "$line"
``)

(def lock-script
  "./lock: a command run while holding best.lock (`nodecode lock`), as
  `flock best.lock -c` ran it; MinGit, a Windows shell's home, has no
  flock(1)."
  ``#!/bin/sh
# ./lock 'COMMAND' -- run the shell command COMMAND while holding best.lock:
# one writer of best/ at a time, its score re-checked under the lock.
cd "$(dirname "$0")" || exit 2
[ $# -eq 1 ] || { echo "usage: ./lock 'COMMAND'" >&2; exit 2; }
exec NODECODE lock best.lock "$1"
``)

(defn- sh-quote "WORD as one sh word, single-quoted." [word]
  (string "'" (string/replace-all "'" "'\\''" (string word)) "'"))

(defn script-text
  "SCRIPT with NODECODE its command: this program's own argv, quoted, so
  its lock and append (file-lock.janet) serve the script everywhere."
  [script]
  (def argv (array/slice (or util/self-argv ["nodecode"])))
  # sh.exe takes a drive-lettered path with forward slashes; a path rooted
  # without a drive it reads against its own root, not the current drive's.
  (when (and util/windows? (util/file? (argv 0)))
    (put argv 0 (string/replace-all "\\" "/" (os/realpath (argv 0)))))
  (string/replace-all "NODECODE" (string/join (map sh-quote argv) " ") script))

(def shared-files
  "The append-only files and the lock every fresh directory holds, empty."
  ["LOG" "DISCONFIRMED" "ADOPTED" "best.lock"])

(defn- join [dir name] (string dir (if (string/has-suffix? "/" dir) "" "/") name))
(defn- exists? [p] (not (nil? (os/stat p))))
(defn- dir? [p] (= :directory (os/stat p :mode)))
(defn- session-exists? [sid] (not (nil? (session-info sid))))

(defn- mkdirs [dir]
  (var acc "")
  (each part (string/split "/" dir)
    (set acc (if (= acc "") (if (= part "") "/" part) (string acc (if (string/has-suffix? "/" acc) "" "/") part)))
    (unless (or (= acc "") (exists? acc)) (os/mkdir acc))))

(defn- write-file [path text &opt mode]
  (def tmp (string path ".tmp-" (os/getpid)))
  (spit tmp text)
  (when mode (os/chmod tmp mode))
  (util/rename-over tmp path))

(defn node-id
  "A node's session id: TEAM the id of the session the node hangs under, K
  the node's own number inside it, counted from zero."
  [team k]
  (string "team-" team "-node-" k))

(defn fresh-node-ids
  "COUNT node ids under OWNER, each the first no session holds."
  [owner count]
  (def out @[])
  (var k 0)
  (while (< (length out) count)
    (def id (node-id owner k))
    (unless (session-exists? id) (array/push out id))
    (++ k))
  out)

(defn- base36 [n]
  (def digits "0123456789abcdefghijklmnopqrstuvwxyz")
  (var n n)
  (def out @"")
  (while (pos? n) (buffer/push-byte out (digits (% n 36))) (set n (div n 36)))
  (string/reverse out))

(defn fresh-dir-tag
  "A short tag for one team's directory: no two teams of a session share one."
  []
  (var n 0)
  (var tag nil)
  (while (nil? tag)
    (def t (base36 (+ (os/time) n)))
    (unless (exists? (home-path "team" (or (session-id) "detached") t)) (set tag t))
    (++ n))
  tag)

(defn read-config
  "DIR's team.jdn, the table team/open wrote, or nil."
  [dir]
  (def p (join dir "team.jdn"))
  (when (exists? p) (parse (slurp p))))

(defn resolve-dir
  "DIR as a directory path, ending in /.  A relative one is under the
  calling session's own directory, as `sh' reads it."
  [dir]
  (def dir (string dir))
  (def cwd (when (session-id) (get (session-info (session-id)) "cwd")))
  (def merged (if (and cwd (not (util/absolute? dir))) (join cwd dir) dir))
  (def real (or (try (os/realpath merged) ([_] nil)) merged))
  (if (string/has-suffix? "/" real) real (string real "/")))

(defn team-directory
  "[directory config] for the team at DIR, or a refusal."
  [dir]
  (def directory (resolve-dir dir))
  (def config (try (read-config directory) ([_] nil)))
  (unless config (fail "no team at " dir ": (team/open ...) answers the directory of the one it made"))
  [directory config])

(defn write-config
  "CONFIG as DIR's team.jdn: one table, read back by read-config."
  [dir config]
  (write-file (join dir "team.jdn") (string/format "%j" config)))

(defn scored? "Whether the team at DIR has a scorer: ./score is the one mark of it." [dir]
  (exists? (join dir "score")))

(defn write-layout
  "The whole directory of a fresh team under DIR.  A scored team -- SCORE
  copied in, or a ./score already there -- also holds ./verify, SCORES and
  slots/; an unscored one holds none of them."
  [dir task score config]
  (mkdirs (join dir "best"))
  (write-file (join dir "TASK.md") task)
  (each name shared-files (write-file (join dir name) ""))
  (write-file (join dir "note") (script-text note-script) 8r755)
  (write-file (join dir "lock") (script-text lock-script) 8r755)
  (when score (write-file (join dir "score") (slurp score)))
  (when (scored? dir)
    (mkdirs (join dir "slots"))
    (write-file (join dir "SCORES") "")
    (write-file (join dir "verify") (script-text verify-script) 8r755)
    (os/chmod (join dir "score") 8r755))
  (write-config dir config))

# --- the seams ----------------------------------------------------------------------

(defn submit-prompt
  "PROMPT into SESSION; provenance: source kind `team', source id the
  opener.  STEER is the running turn PROMPT steers, or nil for a follow-up."
  [session text command origin &opt steer]
  (submit-turn session text :command-id command :source {"kind" "team" "id" origin} :steer steer))

(defn node-turns "How many turns node ID was ever admitted." [id]
  (length (filter |(= "turn.started" ($ "type")) (session-facts id))))

(defn node-active-turn "The id of node ID's running turn, or nil when idle." [id]
  (running-turn-id id))

# --- what a node has left -------------------------------------------------------------

(defn node-spend
  "What node ID has spent, summed over every turn it ran: {:input :output :reasoning}."
  [id]
  (def spend @{:input 0 :output 0 :reasoning 0})
  (each e (session-facts id)
    (when (= "turn.usage" (e "type"))
      (def p (e "payload"))
      (each [k f] [[:input "input-tokens"] [:output "output-tokens"] [:reasoning "reasoning-tokens"]]
        (when (int? (p f)) (+= (spend k) (p f))))))
  spend)

(defn node-left
  "[tokens seconds]: what node ID has left of CONFIG's budget, either zero or
  less once spent.  The tokens are the billable ones summed over the
  session; the clock is the team's."
  [id config &opt now]
  (def s (node-spend id))
  [(- (config :tokens) (s :input) (s :output) (s :reasoning))
   (- (config :seconds) (- (or now (os/time)) (config :opened-at)))])

(defn node-spent?
  "Whether node ID has a twentieth or less of either budget left."
  [id config &opt now]
  (def [tokens seconds] (node-left id config now))
  (or (<= tokens (* reserve (config :tokens))) (<= seconds (* reserve (config :seconds)))))

(defn node-config
  "The config of the team session ID is a node of, or nil."
  [id]
  (when (and (string? id) (string/has-prefix? "team-" id))
    (def cwd (get (session-info id) "cwd"))
    (def config (when cwd (try (read-config cwd) ([_] nil))))
    (when (and config (index-of id (config :nodes))) config)))

(defn- budget-hook
  "On turn-budget: a node's turn runs under what its session has left --
  a spent node's under one token and one second, so its first tool call is
  refused and it answers with where it stands; every other session is NEXT's."
  [next turn]
  (def id (turn :session-id))
  (if-let [config (node-config id)]
    (let [[tokens seconds] (node-left id config)]
      @{:tokens (max 1 tokens) :seconds (max 1 seconds)})
    (next turn)))

(defn- layer-hook
  "On may-keep?: a node's definitions are its task's scratch, live in the
  image and never kept in the operator's layer."
  [next ctx]
  (if (node-config (get ctx :session-id)) false (next ctx)))

# --- open ----------------------------------------------------------------------------------

(defn mint-nodes
  "Mint NODES as sessions working from DIR under ORIGIN: a parent link
  without an anchor, so they compose none of the opener's history, on the
  opener's model."
  [dir origin nodes]
  (def o (when (and origin (session-exists? origin)) (session-info origin)))
  (each id nodes
    (create-session :id id :cwd dir :parent (when o origin) :kind "team"
                    :target (when o {"provider" (o "provider") "model" (o "model") "effort" (o "effort")}))))

(defn start-nodes
  "Put TASK to freshly minted NODES as their first input."
  [dir origin nodes task n command]
  (def text (node-prompt task n (if (scored? dir) prompt unscored)
                         (when origin (get (session-info origin) "cwd"))))
  (each id nodes (submit-prompt id (node-input id text) (node-command id command) origin)))

(defn open-team
  "Write a fresh team's directory at DIR and start team.nodes nodes on TASK.
  => the node ids."
  [dir origin task &named score tag command]
  (def n (settings :nodes))
  (def nodes (fresh-node-ids (or origin "detached") n))
  # team.jdn lists every node before its first submit: the budget hook
  # reads it as the turn opens, so no first turn runs uncapped.
  (write-layout dir task score
                @{:tag tag :nodes nodes :tokens (settings :budget-tokens) :seconds (settings :budget-seconds)
                  :opened-at (os/time) :origin origin})
  (mint-nodes dir origin nodes)
  (start-nodes dir origin nodes task n command)
  nodes)

(defn open
  "Make a team's directory and start its nodes on TASK.  Answers the
  directory: each node is a session named team-<team>-node-<k>."
  [task &named score dir]
  (unless (and (string? task) (not= "" (trimmed task))) (fail "task must be a non-empty string"))
  (def origin (session-id))
  (when (node-config origin) (fail "a team node cannot open a team"))
  (def tag (fresh-dir-tag))
  (def dir (resolve-dir (or dir (home-path "team" (or origin "detached") tag))))
  (when (exists? (join dir "team.jdn")) (fail dir " already holds a team"))
  (when (and score (not (exists? score)))
    (fail ":score names the scorer, an executable file: `./score CANDIDATE' prints one number and exits 0 only when the task is met; there is no " score))
  (def nodes (open-team dir origin task :score score :tag tag :command "0"))
  (string "team " tag " opened in " dir ": " (plural (length nodes) "node") " (" (string/join nodes " ")
          "), each under " (settings :budget-tokens) " tokens and " (settings :budget-seconds) " s from now"
          (if (scored? dir) "" ", unscored") ". (team/watch " (string/format "%j" dir) ") waits for the result."))

# --- the seat ---------------------------------------------------------------------------

(defn standing-dir "SESSION-ID's standing team directory." [session-id]
  (string (home-path "team" session-id "standing") "/"))

(defn put-input
  "PROMPT to node ID: a steer of the turn it is running, a follow-up to a
  node running none."
  [id text command origin]
  (submit-prompt id (node-input id text) (node-command id command) origin (node-active-turn id)))

(defn seat
  "TEXT put to SESSION-ID's standing team: seated through open-team at the
  first /team, the same nodes at every later one, a spent node's seat taken
  by a fresh node.  => the node ids TEXT was put to."
  [session-id text command]
  (def dir (standing-dir session-id))
  (def config (read-config dir))
  (if (nil? config)
    (open-team dir session-id text :tag "standing" :command command)
    (do
      # The clock is the task's: it re-bases at every input.  The tokens stay
      # each node's lifetime cap; a spent node stays on the roster.
      (put config :opened-at (os/time))
      (def n (settings :nodes))
      (def roster (config :nodes))
      (def usable (filter |(not (node-spent? $ config)) roster))
      (def kept (array/slice usable 0 (min n (length usable))))
      (def fresh (fresh-node-ids session-id (- n (length kept))))
      (put config :nodes [;roster ;fresh])
      (write-config dir config)
      (each id kept (put-input id text command session-id))
      (mint-nodes dir session-id fresh)
      (start-nodes dir session-id fresh text n command)
      [;kept ;fresh])))

# --- best -----------------------------------------------------------------------------------

(def- number-peg '(* (? "-") (some :d) (? (* "." (some :d)))))

(def score-line
  "One SCORES line as ./verify writes it: the slot, the score, met, the candidate."
  (peg/compile ~(* "[slot " (<- (some (if-not (set " \t") 1))) " " (any (if-not "]" 1)) "] score="
                   (<- ,number-peg) " met=" (<- (set "01")) " ref=" (<- (some 1)) -1)))

(defn parse-score-line
  "A SCORES line as {:slot :score :met :ref}, or nil for a line ./verify did not write."
  [line]
  (when-let [m (peg/match score-line line)]
    {:slot (m 0) :score (scan-number (m 1)) :met (= "1" (m 2)) :ref (m 3)}))

(defn read-scores
  "Every line of DIR's SCORES that parses, oldest first."
  [dir]
  (def p (join dir "SCORES"))
  (if (exists? p) (filter identity (map parse-score-line (string/split "\n" (slurp p)))) @[]))

(defn run-verify
  "One run of DIR's ./verify on REF as slot `parent' => [score met], score
  nil when it printed none, an hour at most."
  [dir ref]
  # A shell script: on Windows Git for Windows' sh.exe runs it, as it runs
  # every command (util/shell-argv).  Elsewhere by its whole path: macOS's
  # posix_spawn finds a relative program from this process's directory, not
  # the one it is started in.
  (def r (run-bounded (if util/windows? [(util/windows-shell) "./verify" "parent" ref] [(join dir "verify") "parent" ref])
                      :directory dir :seconds 3600))
  (def m (peg/match ~(* (any (if-not "score=" 1)) "score=" (<- ,number-peg) " met=") (r :out)))
  [(when m (scan-number (m 0))) (= 0 (r :code))])

(def confirm-runs "How many candidates one team/best may run ./verify on." 5)

(defn confirm-best
  "The best of DIR's SCORES that a fresh ./verify run stands behind, as
  {:slot :score :met :ref :claimed}, or nil.  The maximum is only a claim
  until the verifier is run once more on its candidate."
  [dir]
  (def sorted (sort-by |(- ($ :score)) (filter |(not= "parent" ($ :slot)) (read-scores dir))))
  (def seen @{})
  (def claims (seq [c :in sorted :unless (seen (c :ref))] (put seen (c :ref) true) c))
  (var confirmed nil)
  (var runs 0)
  (each claim claims
    (when (and (< runs confirm-runs) (or (nil? confirmed) (> (claim :score) (confirmed :score))))
      (++ runs)
      (def [score met] (run-verify dir (claim :ref)))
      (when (and score (or (nil? confirmed) (> score (confirmed :score))))
        (set confirmed {:slot (claim :slot) :score score :met met :ref (claim :ref) :claimed (claim :score)}))))
  confirmed)

(defn result
  "The team's standing: {:dir :solved :best :nodes}; :best is :unscored for
  a team with no scorer, and :unasked unless CONFIRM, which runs ./verify."
  [dir config &opt confirm]
  (default confirm true)
  {:dir dir
   :solved (exists? (join dir "SOLVED"))
   :best (cond (not (scored? dir)) :unscored confirm (confirm-best dir) :unasked)
   :nodes (seq [id :in (config :nodes)]
            (def [tokens seconds] (node-left id config))
            {:id id :active (truthy? (node-active-turn id)) :turns (node-turns id)
             :spend (node-spend id) :left-tokens (max 0 tokens) :left-seconds (max 0 seconds)})})

(def digest-findings "How many of LOG's last findings a digest carries." 12)
(def digest-line-chars "How much of one LOG line a digest carries." 240)

(defn log-findings
  "The last LIMIT non-blank lines of DIR's LOG, trimmed, oldest first."
  [dir &opt limit]
  (def p (join dir "LOG"))
  (def lines (filter |(not= "" $) (map trimmed (string/split "\n" (if (exists? p) (slurp p) "")))))
  (def n (or limit digest-findings))
  (if (> (length lines) n) (array/slice lines (- (length lines) n)) lines))

(defn tree-bytes "How many bytes PATH holds, files under it summed." [path]
  (if (dir? path)
    (sum (map |(tree-bytes (join path $)) (os/dir path)))
    (or (os/stat path :size) 0)))

(defn- grouped [n]
  (def s (string n))
  (def out @"")
  (eachp [i c] s
    (when (and (pos? i) (zero? (% (- (length s) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(defn digest-inventory
  "What the team's directory holds, one line per file or directory, with sizes."
  [dir]
  [;(seq [name :in ["TASK.md" "LOG" "DISCONFIRMED" "ADOPTED"] :when (exists? (join dir name))]
      (string "  " name "  " (grouped (tree-bytes (join dir name))) " chars"))
   ;(seq [sub :in (sort (os/dir dir)) :when (dir? (join dir sub))]
      (def n (length (os/dir (join dir sub))))
      (string "  " sub "  " (grouped n) " file" (if (= 1 n) "" "s") "  " (grouped (tree-bytes (join dir sub))) " bytes"))])

(defn digest-text
  "The bounded read of an unscored team: its last findings, then what its
  directory holds, with sizes."
  [dir]
  (def findings (log-findings dir))
  (string "last " (plural (length findings) "finding") " of LOG" (if (empty? findings) " -- none yet" "") ":"
          ;(seq [l :in findings] (string "\n  " (if (> (length l) digest-line-chars) (string (string/slice l 0 digest-line-chars) "…") l)))
          "\nthe directory:"
          ;(seq [l :in (digest-inventory dir)] (string "\n" l))))

(defn result-text
  "RESULT as the lines a verb answers."
  [r]
  (def best (r :best))
  (string "team " (r :dir) ": " (if (r :solved) "SOLVED" "not solved") "\n"
          (cond
            (= best :unscored) (string "best: none -- the team has no scorer; its product is the files.\n" (digest-text (r :dir)))
            (= best :unasked) (string "best: (team/best " (string/format "%j" (r :dir)) ") confirms it with ./verify")
            best (string "best: score " (best :score) (if (best :met) " (task met)" "") " by slot " (best :slot)
                         ", artifact " (best :ref) ", confirmed by ./verify"
                         (if (not= (best :score) (best :claimed)) (string " (SCORES claimed " (best :claimed) ")") ""))
            "best: none -- no SCORES line was confirmed by ./verify")
          ;(seq [row :in (r :nodes) :let [s (row :spend)]]
             (string "\n" (row :id) "  " (if (row :active) "running" "idle") "  " (plural (row :turns) "turn")
                     "  spent " (grouped (s :input)) " in " (grouped (s :output)) " out " (grouped (s :reasoning))
                     " reasoning  left " (grouped (row :left-tokens)) " tokens " (grouped (row :left-seconds)) " s"))))

(defn best
  "The team's best now: the SCORES maximum, confirmed by one ./verify run."
  [dir]
  (def [d config] (team-directory dir))
  (result-text (result d config)))

# --- stop -----------------------------------------------------------------------------------

(defn stop-nodes
  "Ask every running node's turn to stop => how many were asked."
  [config]
  (var asked 0)
  (each id (config :nodes)
    (when-let [t (node-active-turn id)]
      (when (cancel-turn id t) (++ asked))))
  asked)

(defn stop
  "Stop every node of the team at DIR.  The directory stays as it is."
  [dir &opt reason]
  (def [d config] (team-directory dir))
  (def asked (stop-nodes config))
  (string (plural asked "node") " asked to stop; " d " is kept\n" (result-text (result d config false))))

# --- watch ---------------------------------------------------------------------------------

(defn node-resumable?
  "Whether idle node ID is prompted again: not spent, and fewer than
  resubmits promptings behind it."
  [id config now]
  (and (not (node-spent? id config now)) (<= (node-turns id) resubmits)))

(defn watch
  "Block until the team at DIR is done -- SOLVED exists, every node has
  settled, or the deadline passed -- then answer its best.  Stateless: what
  it knows it reads from the directory and the log on every poll.  An
  unscored team is never prompted again."
  [dir &named poll]
  (def [d config] (team-directory dir))
  (def deadline (+ (config :opened-at) (config :seconds)))
  (def nodes (config :nodes))
  (def scored (scored? d))
  (var ending 0)
  (var done false)
  (while (not done)
    (def now (os/time))
    (def closing (or (exists? (join d "SOLVED")) (>= now deadline)))
    (var idle (filter |(not (node-active-turn $)) nodes))
    (when (and scored (not closing))
      (each id idle
        (when (node-resumable? id config now)
          (submit-prompt id (node-input id continue-text) (node-command id (node-turns id)) (config :origin))
          (set idle (filter |(not= id $) idle)))))
    (cond
      (= (length idle) (length nodes)) (set done true)
      closing (if (>= ending grace-polls)
                (do (stop-nodes config) (set done true))
                (++ ending)))
    (unless done (ev/sleep (or poll 15))))
  (result-text (result d config)))

# --- /team ---------------------------------------------------------------------------------

(defn panel
  "The dialog bare /team answers, CONFIG the standing team's or nil."
  [config]
  (list-dialog
    :title "Team" :summary (if config "A standing team" "No standing team yet")
    :rows [(ask-row (if config "Put a task to the team" "Seat a team on a task") "Task" "/team"
                    :placeholder "the work, in words" :verb "send"
                    :detail (if config "a steer of the turn each node runs" "identical sessions, one shared directory"))
           ;(if config [(run-row "Stop the team" "/team stop" :detail "its nodes stop; a fresh one takes a seat next time")] [])]))

(defn run-slash
  "/team typed alone: where SESSION-ID's standing team stands, and its
  panel, whose rows run its lines -- status answers the same, TEXT seats
  the team with TEXT, `stop' stops it.  => the answer's text, and the
  panel."
  [args session-id]
  (unless (and session-id (session-exists? session-id)) (fail "this shell has no session to seat a team under"))
  (when (node-config session-id) (fail "a team node seats no team"))
  (def text (trimmed args))
  (def word (verbs/read-own-word "team" text ["status" "stop" "pause" "resume"] "task" :sentence true))
  (def bare (or (= text "") (= word "status")))
  (def dir (standing-dir session-id))
  (def config (try (read-config dir) ([_] nil)))
  (cond
    (and bare (nil? config)) ["team: no standing team yet" (panel nil)]
    bare [(result-text (result dir config false)) (panel config)]
    (= word "stop") (if config (stop dir "the operator stopped the team") "team: no standing team to stop")
    word (fail "a team cannot be paused or resumed: /team stop ends its turns, and /team with a task, in words, puts it to the team")
    (let [nodes (try (seat session-id text (string "c-" (string/join (map |(string/format "%02x" $) (os/cryptorand 6)) "")))
                  ([e] (fail "the standing team was not seated: " e)))]
      (string "team: " (plural (length nodes) "node") " took it (" (string/join nodes " ") "); /team says where they stand"))))

# --- the declaration --------------------------------------------------------------------

(define-cell team
  :section ["team"]
  :hook ['turn-budget "team" budget-hook]
  :hook ['may-keep? "team" layer-hook]
  :help [:team "team/open starts identical sessions on one task in parallel, scored or not; /team seats a standing team" primer]
  :verb ["team/open" open "(team/open \"task\" :score path :dir path): open a team on TASK; => its directory."]
  :verb ["team/watch" watch "(team/watch \"dir\" :poll 15): wait for the team, then its best."]
  :verb ["team/best" best "(team/best \"dir\"): the team's best now."]
  :verb ["team/stop" stop "(team/stop \"dir\"): stop every node; the directory stays."]
  :command ["team" run-slash "The session's standing team: put a task to it, read where it stands, or stop it"
            :args "[WORDS|status|stop]"]
  :start (fn [cfg]
           (def nodes (section-value cfg "team" "nodes" :integer :fallback 3 :min 1))
           (when (> nodes 5) (error (string "team.nodes is " nodes "; a team is 1 to 5 sessions")))
           (put settings :nodes nodes)
           (put settings :budget-tokens (section-value cfg "team" "budget_tokens" :integer :fallback 1500000 :min 1))
           (put settings :budget-seconds (section-value cfg "team" "budget_seconds" :integer :fallback 7200 :min 1))
           nil))
