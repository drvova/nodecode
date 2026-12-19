# fork.janet -- a turn forks itself: its independent tasks run at once,
# each in a fork of the session that holds its whole context.
#
# SPDX-License-Identifier: MIT
#
# Upstream: organism/fork.lisp.  (fork "task" ... :seconds N :from X :check C
# :keep NAME) forks the calling session at the turn running it, once per
# task, puts each task to its fork and waits for every fork's turn to end.
# A fork is an anchored child session (parent, anchor turn, log position):
# its history composes the parent's up to the call waiting on it, and it
# runs on the parent's model.
#
# :from an earlier turn -- -N for N turns back, or its id -- anchors the
# forks there: they hold what the session knew when that turn ended.
#
# :from a generation G, or an [old new] pair, with :check is the way back
# through the generations this home sealed: the check -- a form answering
# true, or a shell command exiting 0 -- is put to a few generations at once,
# each laid into a throwaway home of its own and asked in a fresh process of
# today's binary (the `trial' verb), so neither the live image nor the
# operator's home is touched; the search halts at the step where the check
# turned false, and says what moved in it.
#
# :keep NAME with :check races versions of NAME: each fork writes its own as
# fork-<n>/NAME; each version and what stands are put to the check in a
# fresh process laid at the newest generation; those that pass are timed on
# the image's own calls of NAME -- each live call served by one of them --
# and the fastest, 5% faster than what stands, goes in NAME's place held:
# kept after one clean run, put back if that run fails.
#
# A fork runs in the operator's own image, so it defines only names of its
# own (definition-fence) and nothing it defines is written to the layer
# (may-keep?); the parent keeps what it chooses.  A fork's turn runs under
# the call's seconds (the advice on turn-budget): past them its tools are
# refused and it answers where it stands, and one still running
# fork-grace-seconds later is cancelled.  The caller unwinding cancels
# every fork still running.  While the call waits, session_fork_progress
# frames tell the parent's shells how each fork stands.

(import ./util)
(import ./json)
(import ./config)
(import ./store)
(import ./organism)
(import ./registry)
(import ./evolve)
(import ./turn)
(import ./checkpoint)
(import ./generations)
(import ./git)
(import ./paths)
(import ./layer)
(import ./exec)

# ----------------------------------------------------------------- the words
# Data, so a layer can reword them.

(def words
  @{:task "[fork %d of %d] You are a fork of this session, made at the eval call above, which is your parent's and is still waiting on you -- that is why it shows no result. Do not run it again: a fork cannot fork. Your one task:\n%s\n%sMake no posts, messages or commits unless the task says to. Define only names of your own: you run in the operator's own image, so a form that defines or forgets a name that already answers is refused, and nothing you define is written to the layer -- the parent keeps what it chooses. Your answer goes back to that eval call, not to a person: lead with the result, then only the facts that back it."
    :earlier "[fork %d of %d] You are a fork of this session, taken back at an earlier turn of it: you hold what this session knew when that turn ended, and nothing after it happened in your record. A fork cannot fork. Your one task:\n%s\n%sMake no posts, messages or commits unless the task says to. Define only names of your own: you run in the operator's own image, so a form that defines or forgets a name that already answers is refused, and nothing you define is written to the layer -- the parent keeps what it chooses. Your answer goes back to the call that made you, not to a person: lead with the result, then only the facts that back it."
    :siblings "Other forks are working on the other tasks at this moment, in the same folder: change nothing another task could touch. "
    :keep "\n\nThis call races versions of %s. Write yours as %s: one defn taking every call %s takes today%s -- with any helper inside it, in its own body -- and leave %s itself alone. The parent puts your version to this check in a fresh process: %s. The versions that pass are timed on this image's own calls of %s, and the fastest goes live if it is 5%% faster than what stands. Answer with what your version does differently and why it is faster, and nothing else."
    :bisect "\n\nBefore you were made, this call went back through the generations this home sealed: %s"})

# ----------------------------------------------------------------- settings

(def limits
  "The forks one call may make; how many generations a way back asks at
  once; how long past its budget a fork's turn may run before it is
  cancelled; how long one fresh process may take to answer a check; how
  often the progress frames are read again."
  @{:most 4 :width 4 :grace-seconds 60 :probe-seconds 300 :progress-seconds 0.5
    :race-calls 20 :race-least 8 :race-seconds 300 :race-faster 0.05})

(def state
  "The forks calls are waiting on (child -> @{:seconds :acts}), the names
  forks claimed (name -> child), the names forks made (name -> true), and
  the running calls' progress (tool call id -> record).  :ask is how checks
  are put to fresh processes, (fn [jobs directory]) => a row a job; :trial
  runs one form in a fresh process under a home (launch.janet sets it)."
  @{:waiting @{} :owners @{} :made @{} :calls @{} :ask nil :trial nil})

(defn- fail [& parts] (error (string ;parts)))

(defn- fork-setting-seconds []
  (def v (config/get-in ["fork" "seconds"]))
  (if (and (int? v) (>= v 30)) v 900))

(defn- clip [s n]
  (def s (string s))
  (if (> (length s) n) (string (string/slice s 0 (dec n)) "…") s))

(defn- first-line [s] (or (first (filter |(not (util/blank? $)) (util/lines (string/trim (string s))))) ""))

# ------------------------------------------------------------------- sessions

(defn fork-session?
  "Whether SID is a fork a fork call made."
  [sid]
  # An eval with no open store (a route's, a test's) runs for no fork.
  (def s (when (string? sid) (try (turn/session sid) ([_] nil))))
  (truthy? (or (and (string? sid) (string/has-prefix? "fork-t-" sid))
               (and s (= "fork" (s "kind"))))))

(defn- st [] (organism/store))

(defn- own-events [sid] (store/session-events (st) sid))

(defn- terminal-event [sid turn-id]
  (find |(and (= turn-id ($ "turn_id")) (index-of ($ "type") store/terminal-kinds)) (own-events sid)))

(defn- turn-events [sid turn-id] (filter |(= turn-id ($ "turn_id")) (own-events sid)))

(defn- caller
  "[session turn] of the calling eval, or a refusal."
  []
  (def c (dyn :nc/ctx))
  (def sid (when c (c :session-id)))
  (def running (when sid (turn/running-turn sid)))
  (cond
    (fork-session? sid)
    (fail "a fork cannot fork: work your task here, and say in your answer what you would have forked")
    (not (and sid running))
    (fail "fork forks the turn running it: call it from a session's eval, inside a turn")
    [sid (running :id)]))

(defn- turn-from? [from] (or (string? from) (and (int? from) (neg? from))))

(defn- earlier-turn
  "FROM -- -N, or a turn's id -- as a turn of SESSION before TURN, or a refusal."
  [sid turn-id from]
  (def parents (checkpoint/composed-parents (st) sid))
  (if (int? from)
    (do
      (var at turn-id)
      (for back 0 (- from)
        (set at (get parents at))
        (unless at
          (fail ":from " from " goes back past this session's first turn: " back " turn"
                (if (= 1 back) "" "s") " came before this one")))
      at)
    (cond
      (= from turn-id) (fail ":from " from " is the turn running this call; leave :from out to fork here")
      (not (has-key? parents from)) (fail ":from " (string/format "%j" from) " is not a turn of this session")
      from)))

(defn- anchor-position
  "The log position a fork anchored at TURN-ID of SID composes up to: the
  turn's end when it ended, else now."
  [sid turn-id]
  (def ended (find |(and (= turn-id ($ "turn_id")) (index-of ($ "type") store/terminal-kinds))
                   (checkpoint/composed-events (st) sid)))
  (if ended (ended "seq") (store/cursor (st))))

# ------------------------------------------------------------------ keeping

(defn- keepable
  "NAME as the symbol a race keeps, or a refusal: a plain function of this
  image with no advice on it and no hold."
  [name]
  (def sym (symbol name))
  (def e (registry/entry sym))
  (cond
    (not (and e (function? (e :base))))
    (fail ":keep names a function of this image, and " (string/format "%j" name) " is none")
    (= :macro (e :kind)) (fail ":keep races calls, and " sym " is a macro")
    (not (empty? (or (e :hooks) {})))
    (fail ":keep serves the calls of a name past any advice on it, and " sym " carries "
          (string/join (map string (keys (e :hooks))) ", ") ": race a name with none")
    (e :probation)
    (fail sym " is HELD, waiting on its first clean call: let one pass, or (revert '" sym "), first")
    sym))

(defn- parse-arguments
  "[tasks seconds from check keep] of fork's ARGUMENTS, or a refusal."
  [arguments]
  (def at (or (find-index |(not (string? $)) arguments) (length arguments)))
  (def tasks (slice arguments 0 at))
  (def options (slice arguments at))
  (unless (and (even? (length options))
               (all |(index-of $ [:seconds :from :check :keep]) (seq [[i x] :pairs options :when (even? i)] x)))
    (fail "fork takes the tasks, strings, then :seconds N, :from X, :check C and :keep NAME; it was given "
          (string/format "%j" options)))
  (def o (table ;options))
  (def seconds (if (has-key? o :seconds) (o :seconds) (fork-setting-seconds)))
  (def from (o :from))
  (def check (o :check))
  (def keep (o :keep))
  (def back (and from (not (turn-from? from))))
  (cond
    (> (length tasks) (limits :most))
    (fail "fork makes at most " (limits :most) " forks a call; it was given " (length tasks) " tasks")
    (some |(util/blank? $) tasks) (fail "a task is words, and one was blank")
    (not (and (int? seconds) (pos? seconds)))
    (fail ":seconds is a whole number of seconds above zero, not " (string/format "%j" seconds))
    (and from (not (or (turn-from? from) (and (int? from) (pos? from))
                       (and (indexed? from) (= 2 (length from)) (all |(and (int? $) (pos? $)) from)))))
    (fail ":from is an earlier turn -- -N for N turns back, or its id -- or a generation G, or an [old new] pair of them; not "
          (string/format "%j" from))
    (and (or back keep) (nil? check))
    (fail "going back through generations and racing a name are judged by a check: give :check, a form answering true or a shell command exiting 0")
    (and check (not (or back keep)))
    (fail ":check judges a way back or a race: give :from G (a generation, or an [old new] pair) or :keep NAME beside it")
    (and (empty? tasks) (not back))
    (fail "fork needs a task: (fork \"task\" ...)" (if keep " -- a race needs versions, and each is a fork's" "")))
  [tasks seconds from check (when keep (keepable keep))])

# --------------------------------------------------- what a fork may define

(defn- standing? [name]
  (truthy? (or (registry/entry name) (get (evolve/env) name))))

(defn- fence
  "Before a fork's definition or forget of NAME: one that already answers in
  the image, or that a sibling claimed, is refused; a new name is claimed
  for the fork and noted for the call waiting on it."
  [next ctx name form]
  (def sid (ctx :session-id))
  (if (not (fork-session? sid))
    (next ctx name form)
    (let [owner (get-in state [:owners name])]
      (cond
        (= owner sid) nil
        owner (string name " is another fork's: give yours a name of its own. The form was not evaluated.")
        (standing? name)
        (string name " already answers in the operator's image, which every fork runs in, so a fork may not define or forget it: give yours a name of its own. The form was not evaluated.")
        (do (put-in state [:owners name] sid) nil))
      )))

(defn- record-act [sid name form]
  (put-in state [:made name] true)
  (when-let [w (get-in state [:waiting sid])]
    (array/insert (w :acts) 0 {:name name :form form})))

(registry/add-hook! 'definition-fence :fork
                    (fn [next ctx name form]
                      (def why (fence next ctx name form))
                      (when (and (nil? why) (fork-session? (ctx :session-id)))
                        (record-act (ctx :session-id) name form))
                      why))

(registry/add-hook! 'may-keep? :fork
                    (fn [next ctx] (if (fork-session? (ctx :session-id)) false (next ctx))))

(registry/add-hook! 'turn-budget :fork
                    (fn [next t]
                      (if-let [w (get-in state [:waiting (t :session-id)])]
                        @{:seconds (w :seconds)}
                        (next t))))

# --------------------------------------------------------------- the forks

(defn- fork-name [anchor n]
  (var id (string "fork-" anchor "-" n))
  (var k 1)
  (while (turn/session id) (set id (string "fork-" anchor "-" n "-" (++ k))))
  id)

(defn- start-fork
  "Fork SID at ANCHOR (composing up to POSITION) as its Nth fork and put TEXT
  to it. => the fork: @{:task :n :session :rival :steers :turn}, or, when its
  turn could not start, :status :failed and why."
  [sid anchor position n text task seconds rival]
  (def parent (turn/session sid))
  (def child (fork-name anchor n))
  (turn/new-session :id child :cwd (parent "cwd") :parent sid :kind "fork" :fork-cursor position
                    :anchor-turn-id anchor
                    :target {"provider" (parent "provider") "model" (parent "model") "effort" (parent "effort")})
  # Titled as it is made, so no model call names it.
  (store/append (st) child "session.titled" @{"title" (string "fork " n ": " (clip (first-line task) 60))})
  # Waited on before the submit: its turn's budget is read as it opens.
  (put-in state [:waiting child] @{:seconds seconds :acts @[]})
  (when rival (put-in state [:owners rival] child))
  (def [ok r] (try [true (turn/submit child (turn/content-of text) :kind "fork"
                                      :command-id (string "fork:" child) :source {"kind" "fork" "id" sid})]
                ([e] [false e])))
  (if ok
    @{:task task :n n :session child :rival rival :steers @[] :turn (r :turn_id)}
    @{:task task :n n :session child :rival rival :status :failed
      :answer (string "its turn could not start: " r)}))

(defn- release [child]
  (eachp [name owner] (state :owners)
    (when (= owner child) (put-in state [:owners name] nil))))

(defn- turn-kind [child turn-id]
  (when-let [e (terminal-event child turn-id)] (e "type")))

(defn- wait-kind [child turn-id deadline]
  (var kind (turn-kind child turn-id))
  (while (and (nil? kind) (< (util/monotonic) deadline))
    (ev/sleep 0.25)
    (set kind (turn-kind child turn-id)))
  kind)

(defn- await-fork
  "Wait for FORK's turn to end, or for DEADLINE (monotonic) to pass: its
  terminal kind, or :timeout once it has been asked to stop."
  [fork deadline seconds]
  (def child (fork :session))
  (def tid (fork :turn))
  (def kind (wait-kind child tid deadline))
  (if kind kind
    (do
      (when-let [running (turn/running-turn child)]
        (when (= tid (running :id))
          (put running :cancel-reason (string "the fork ran past its " seconds " seconds"))))
      (try (turn/cancel child tid) ([_] nil))
      # its last words land with its ending
      (wait-kind child tid (+ (util/monotonic) 10))
      :timeout)))

(defn- ran
  "The first line of each eval CHILD's TURN ran, in order, or the name of any
  other tool it called."
  [child turn-id]
  (seq [e :in (turn-events child turn-id) :when (= "turn.tool_call_started" (e "type"))]
    (def form (get-in e ["payload" "input" "form"]))
    (if (and (string? form) (not (util/blank? form)))
      (clip (string/trim (first-line form)) 120)
      (or (get-in e ["payload" "tool-name"]) "a tool"))))

(defn- steers [child turn-id]
  (seq [e :in (turn-events child turn-id)
        :when (and (= "turn.input_committed" (e "type")) (= "steered" (get-in e ["payload" "disposition"])))]
    (get-in e ["payload" "message"])))

(defn- ending [child turn-id]
  (when-let [e (find |(and (= turn-id ($ "turn_id")) (index-of ($ "type") ["turn.failed" "turn.cancelled"]))
                     (own-events child))]
    (def p (e "payload"))
    (def why (or (p "detail") (p "error") (p "reason")))
    (when (and (string? why) (not (util/blank? why))) why)))

(defn- answer [child turn-id]
  (def text (turn/final-text child turn-id))
  (if (util/blank? text) (ending child turn-id) text))

(defn- status-of [kind]
  (case kind
    :timeout :timeout
    "turn.completed" :completed
    "turn.failed" :failed
    :cancelled))

(defn- result [fork kind]
  (def child (fork :session))
  (def tid (fork :turn))
  (def status (fork :status))
  (def out @{:task (fork :task) :session child
             :status (or status (status-of kind))
             :answer (if status (fork :answer) (answer child tid))
             :ran (if status @[] (ran child tid))})
  (def s (if status @[] (steers child tid)))
  (unless (empty? s) (put out :steered s))
  out)

# ---------------------------------------------------------- live progress
# A fork works in a session of its own, so the parent's transcript holds
# only the call that made it: these frames tell the parent's shells, live,
# how each fork stands.  Live only; each fork's session keeps the truth.

(defn- progress-note [line]
  (def text (string/triml (or line "") "# "))
  (def m (peg/match ~(* "fork" (any " ") :d+ ":" (any " ") (<- (any 1))) text))
  (if m (m 0) text))

(defn- progress-answer [text]
  (when-let [line (find |(peg/find '(+ :w :d) $) (util/lines (or text "")))]
    (clip (string/trim (string/triml (string/replace-all "`" "" (string/replace-all "*" "" line)) "#->* ")) 200)))

(defn- progress-row [fork call now]
  (def n (fork :n))
  (def child (fork :session))
  (def tid (fork :turn))
  (def kind (cond (fork :status) "turn.failed" tid (turn-kind child tid)))
  (def r (if tid (ran child tid) @[]))
  (def ended (when kind (or (get-in call [:ended n])
                            (let [ms (math/round (* 1000 (- now (call :started))))]
                              (put-in call [:ended n] ms) ms))))
  (def row @{"n" n "session_id" child
             "label" (clip (first-line (or (fork :task) "")) 60)
             "status" (if kind (string (status-of kind)) "running")
             "calls" (length r)})
  (when tid (put row "turn_id" tid))
  (let [s (if tid (steers child tid) @[])] (unless (empty? s) (put row "steered" (length s))))
  (unless (empty? r) (put row "note" (progress-note (last r))))
  (when ended (put row "ms" ended))
  (when kind
    (when-let [a (progress-answer (or (fork :answer) (and tid (answer child tid))))] (put row "answer" a)))
  row)

(defn- publish-progress [id call]
  (def payload @{"type" "session_fork_progress" "session_id" (call :session) "tool_call_id" id
                 "forks" (map |(progress-row $ call (util/monotonic)) (call :forks))})
  (when (call :final) (put payload "done" true))
  (def text (json/encode payload))
  (unless (= text (call :sent))
    (put call :sent text)
    (organism/publish payload (call :session))))

(defn- call-id
  "The tool call id of the eval running this fork: the open eval call of SID's
  running turn whose form is this eval's text."
  [sid turn-id]
  (def c (dyn :nc/ctx))
  (def ev (when c (get-in exec/state [:evals (c :eval-id)])))
  (def text (when ev (ev :text)))
  (def answered (tabseq [e :in (turn-events sid turn-id) :when (= "turn.tool_result" (e "type"))]
                  (get-in e ["payload" "call-id"]) true))
  (def open (filter |(and (= "turn.tool_call_started" ($ "type"))
                          (= "eval" (get-in $ ["payload" "tool-name"]))
                          (not (answered (get-in $ ["payload" "call-id"]))))
                    (turn-events sid turn-id)))
  (get-in (or (find |(= text (get-in $ ["payload" "input" "form"])) open) (last open)) ["payload" "call-id"]))

(defn- progress-begin [id sid forks]
  (when id
    (def call @{:session sid :forks forks :started (util/monotonic) :ended @{} :sent nil})
    (put-in state [:calls id] call)
    (put call :watcher
         (ev/go (fn []
                  (try (while (not (call :final))
                         (publish-progress id call)
                         (ev/sleep (limits :progress-seconds)))
                    ([_] nil)))))))

(defn- progress-end [id]
  (when-let [call (and id (get-in state [:calls id]))]
    (put call :final true)
    (try (publish-progress id call) ([e] (eprint "fork progress: " e)))
    (put-in state [:calls id] nil)))

(defn progress-snapshots
  "The last frame of each of SID's fork calls still running, for a shell
  that attaches while they run."
  [sid]
  (seq [call :in (values (state :calls)) :when (and (= sid (call :session)) (call :sent))]
    (json/decode (call :sent))))

(defn- run-forks
  "Fork SID at ANCHOR once per task, put each its WORDS, and wait for every
  fork's turn to end. => [results forks]."
  [sid anchor position tasks texts seconds rivals]
  (def forks @[])
  (def id (call-id sid ((turn/running-turn sid) :id)))
  (defer (do (progress-end id)
           (each f forks
             (def child (f :session))
             (put-in state [:waiting child] nil)
             (release child)
             (when (and (f :turn) (nil? (turn-kind child (f :turn))))
               (when-let [running (turn/running-turn child)]
                 (put running :cancel-reason "the call waiting on it stopped"))
               (try (turn/cancel child (f :turn)) ([_] nil)))))
    (eachp [i task] tasks
      (array/push forks (start-fork sid anchor position (inc i) (texts i) task seconds (get rivals i))))
    (progress-begin id sid forks)
    (def deadline (+ (util/monotonic) seconds (limits :grace-seconds)))
    (def results (seq [f :in forks]
                   (result f (when (nil? (f :status)) (await-fork f deadline seconds)))))
    [results (seq [f :in forks]
               {:n (f :n) :session (f :session) :rival (f :rival)
                :acts (get-in state [:waiting (f :session) :acts] @[])})]))

# --------------------------------------------------- a check, in a fresh process

(defn- check-said [check]
  (if (string? check)
    (string "the shell command " (string/format "%j" check) " exits 0")
    (string (string/format "%j" check) " answers true")))

(defn- check-form
  "What a fresh process answers for CHECK, VERSION -- a defn -- evaluated
  first: 1 when it passes, 0 when it does not, -1 when it raises. A string
  is a shell command, run in DIRECTORY, that passes by exiting 0."
  [check directory &opt version]
  (def test (if (string? check)
              (let [line (string "cd " (string/format "%j" directory) " && " check)
                    # the shell a command string runs through: sh, on
                    # Windows Git for Windows' sh.exe (util/shell-argv)
                    argv (try (util/shell-argv line) ([_] ["sh" "-c" line]))]
                ~(if (= 0 (os/execute ,argv :p)) 1 0))
              ~(if ,check 1 0)))
  ~(try (do ,;(if version [version] []) ,test) ([_] -1)))

(defn- answer-words [a]
  (case (a :score)
    0 "the check answered false"
    -1 "the check signalled"
    (string "the check could not be asked: " (or (a :detail) "no answer"))))

(defn- in-scratch [f]
  (def dir (paths/home (string "tmp/fork-" (string/ascii-lower (util/random-id "" 10)))))
  (util/mkdirp dir)
  (defer (util/rm-rf dir) (f dir)))

(defn lay-generation
  "Generation N's cell folders laid under CELLS, each at the head N recorded.
  => the notes: folders that could not be laid."
  [n cells]
  (def g (or (generations/find-gen n) (fail "no generation " n)))
  (util/mkdirp cells)
  (def notes @[])
  (eachp [name sha] (g "heads")
    (def src (util/path-join (paths/cells-dir) name))
    (def dest (util/path-join cells name))
    (def r (git/git cells "clone" "--quiet" "--no-checkout" src dest))
    (if (and (zero? (r :code)) (zero? ((git/git dest "checkout" "--quiet" sha) :code)))
      nil
      (array/push notes (string name ": its history at " (string/slice sha 0 (min 7 (length sha))) " is gone"))))
  notes)

(defn- ask-at-once
  "Each job, [generation text]: generation laid into a throwaway home of its
  own under DIRECTORY, then every text asked at once, each in a fresh process
  under its home. => a row a job: @{:score :detail :notes :seconds}."
  [jobs directory]
  (def trial (or (state :trial) (fail "no fresh process can be started here")))
  (def began (util/monotonic))
  (def laid (seq [[k [generation]] :pairs jobs]
              (def home (util/path-join directory (string (inc k) "-g" generation)))
              (try @{:home home :notes (lay-generation generation (util/path-join home "cells"))}
                ([e] @{:home home :failed (string "generation " generation " could not be laid: " e)}))))
  (def rows (array/new-filled (length jobs)))
  (def ch (ev/chan (length jobs)))
  (eachp [k [_ text]] jobs
    (def lay (laid k))
    (ev/go (fn []
             (put rows k
                  (if (lay :failed) @{:score nil :detail (lay :failed) :seconds 0 :notes @[]}
                    (let [[score detail] (try (trial text :home (lay :home) :seconds (limits :probe-seconds))
                                           ([e] [nil (string e)]))]
                      @{:score score :detail detail :seconds (- (util/monotonic) began) :notes (lay :notes)})))
             (ev/give ch k))))
  (for _ 0 (length jobs) (ev/take ch))
  rows)

(put state :ask ask-at-once)

# ------------------------------------------------------------- the way back

(defn- spread [items width]
  (def n (length items))
  (if (<= n width) items
    (seq [k :range-to [1 width]] (items (math/floor (/ (* k n) (inc width)))))))

(defn bisect
  "Where NUMBERS -- generations, ascending, two at least -- turn from passing
  to failing. ASK takes some of them and answers a row each, asked at once:
  @{:score S}, S 1 passing, 0 or -1 failing, nil unanswered. Both ends go
  first, then up to WIDTH numbers between the newest pass and the oldest
  failure, a round at a time; the step found is asked again, both its ends.
  => @{:verdict :good :bad :rounds :tested :again}: :found, :unsteady when
  the step's second answers differ, :clean when the newest passes, :program
  when the oldest fails too, :unanswered when an end answered nothing."
  [numbers ask &opt width]
  (def width (or width (limits :width)))
  (def all (tuple ;numbers))
  (def rows @{})
  (var rounds 0)
  (defn ask! [indices]
    (++ rounds)
    (def answers (ask (map |(all $) indices)))
    (eachp [k index] indices (put rows index (merge @{:number (all index)} (answers k)))))
  (defn score [i] (get-in rows [i :score]))
  (defn passed [i] (= 1 (score i)))
  (defn failed [i] (truthy? (index-of (score i) [0 -1])))
  (defn answer [verdict good bad]
    @{:verdict verdict :good (when good (all good)) :bad (when bad (all bad)) :rounds rounds
      :tested (sort-by |($ :number) (values rows))})
  (def last-i (dec (length all)))
  (ask! [0 last-i])
  (cond
    (passed last-i) (answer :clean last-i nil)
    (failed 0) (answer :program nil 0)
    (not (and (passed 0) (failed last-i))) (answer :unanswered nil nil)
    (do
      (var good 0)
      (var bad last-i)
      (var between (filter |(not (has-key? rows $)) (range (inc good) bad)))
      (while (not (empty? between))
        (ask! (spread between width))
        (when-let [f (find failed (range (inc good) bad))] (set bad f))
        (when-let [p (find passed (reverse (range (inc good) bad)))] (set good p))
        (set between (filter |(not (has-key? rows $)) (range (inc good) bad))))
      (++ rounds)
      (def again-answers (ask [(all good) (all bad)]))
      (def again @[(merge @{:number (all good)} (again-answers 0)) (merge @{:number (all bad)} (again-answers 1))])
      (merge (answer (if (and (= 1 ((again 0) :score)) (index-of ((again 1) :score) [0 -1])) :found :unsteady) good bad)
             @{:again again}))))

(defn- sealed-span
  "The generations FROM spans, ascending: G to the newest, or an [old new]
  pair; a refusal when they are fewer than two."
  [from]
  (def sealed (sort (map |($ "n") (generations/all))))
  (def old (if (indexed? from) (min ;from) from))
  (def new (if (indexed? from) (max ;from) (last sealed)))
  (def numbers (filter |(and new (<= old $ new)) sealed))
  (when (< (length numbers) 2)
    (fail "a way back needs two sealed generations to tell apart, and " (string/format "%j" from)
          " spans " (length numbers) " of this home's " (length sealed)))
  numbers)

(defn generation-changes
  "What moved from generation GOOD to BAD, a line each: the binary, a folder
  added or taken away, a folder's head and the commits between."
  [good bad]
  (def a (generations/find-gen good))
  (def b (generations/find-gen bad))
  (def out @[])
  (unless (= (a "version") (b "version"))
    (array/push out (string "the binary " (a "version") " -> " (b "version"))))
  (def ha (or (a "heads") {}))
  (def hb (or (b "heads") {}))
  (each name (sort (distinct [;(keys ha) ;(keys hb)]))
    (def from (ha name))
    (def to (hb name))
    (cond
      (nil? from) (array/push out (string name " added"))
      (nil? to) (array/push out (string name " taken away"))
      (not= from to)
      (let [r (git/git (util/path-join (paths/cells-dir) name) "log" "--format=%h %s" (string from ".." to))
            subjects (if (zero? (r :code)) (map |(clip $ 98) (filter |(not (util/blank? $)) (util/lines (r :out)))) @[])]
        (array/push out (string name " " (string/slice from 0 7) " -> " (string/slice to 0 7)
                                (if (empty? subjects) "" (string ": " (string/join subjects "; "))))))))
  out)

(defn- bisect-report [numbers found check]
  (def verdict (found :verdict))
  (def good (found :good))
  (def bad (found :bad))
  (def tested (found :tested))
  (def changes (if (= verdict :found) (generation-changes good bad) @[]))
  (def silent (seq [r :in tested :when (nil? (r :score))] (r :number)))
  (def ends (filter |(index-of $ [(first numbers) (last numbers)]) silent))
  (def said (check-said check))
  (def between (filter |(< good $ bad) silent))
  @{:verdict verdict :range [(first numbers) (last numbers)] :good good :bad bad :changes changes
    :rounds (found :rounds) :tested tested :again (found :again)
    :says
    (case verdict
      :found (string said ": it held at generation " good ", and had gone by " bad ", both asked twice"
                     (if (empty? between) "" (string " (" (string/join (map string between) ", ") " between could not be asked)"))
                     ". "
                     (if (empty? changes)
                       "No folder moved in that step, so the break is outside what a generation records."
                       (string "What moved: " (string/join changes "; ") ".")))
      :unsteady (string said " held at generation " good " and had gone by " bad
                        ", but asked again a fresh boot of them answered "
                        (string/join (map |(string ($ :number) ": " ($ :score)) (found :again)) " and ")
                        ": the check does not answer the same way twice, so no step is named. A check that reads what a boot evaluates -- a layer variable fetched at load, the network -- answers that way; check what a boot cannot vary.")
      :clean (string said " holds at the newest generation, " good
                     ": nothing this home sealed explains the break, so it lies outside what a generation records -- the box, a secret, the world the work runs in.")
      :program (string said " fails as far back as generation " bad
                       ", the oldest asked: every generation ran on today's binary, so no change this home sealed explains it, and the program itself is to blame. Rebuilding old binaries is not built yet.")
      :unanswered (string "generation" (if (= 1 (length ends)) "" "s") " " (string/join (map string ends) " and ")
                          " answered nothing (" (get (find |(= (first ends) ($ :number)) tested) :detail)
                          "), and a way back needs both ends to answer: give a range whose ends boot."))})

(defn- way-back [from check sid]
  (def numbers (sealed-span from))
  (def text (string/format "%j" (check-form check ((turn/session sid) "cwd"))))
  (def found (in-scratch (fn [scratch]
                           (bisect numbers (fn [batch] ((state :ask) (map |[$ text] batch) scratch))))))
  (bisect-report numbers found check))

# ------------------------------------------------------------------ the race

(defn- rival-name [n keep] (symbol "fork-" n "/" keep))

(defn- params-of [f]
  (def d (disasm f))
  [(d :min-arity) (d :max-arity) (d :vararg)])

(defn- keep-words [keep rival check]
  (def e (registry/entry keep))
  (def params (when-let [v (last (or (e :versions) []))]
                (when-let [form (v :form)] (when (tuple? form) (find |(= :brackets (tuple/type $)) (filter tuple? form))))))
  (string/format (words :keep) (string keep) (string rival) (string keep)
                 (if params (string " -- its parameters are " (string/format "%j" params)) "")
                 (string keep) (check-said check) (string keep)))

(defn- defn-form? [form name]
  (and (tuple? form) (index-of (get form 0) ['defn 'defn-]) (= name (get form 1))))

(defn- replace-symbol [form from to]
  (cond
    (= form from) to
    (tuple? form) (let [t (tuple/slice (map |(replace-symbol $ from to) form))]
                    (if (= :brackets (tuple/type form)) (tuple/brackets ;t) t))
    (array? form) (map |(replace-symbol $ from to) form)
    form))

(defn- fork-version [fork keep]
  (def rival (fork :rival))
  (def act (find |(and (= rival ($ :name)) (defn-form? ($ :form) rival)) (fork :acts)))
  (when act
    @{:label (string "fork " (fork :n)) :source (fork :session) :form (replace-symbol (act :form) rival keep)}))

(defn- generation-version
  "KEEP as GENERATION's layer had it, read from that generation's copy of
  the layer file that defines KEEP today, or nil."
  [generation keep]
  (in-scratch
    (fn [scratch]
      (def cells (util/path-join scratch "cells"))
      (lay-generation generation cells)
      (def file (util/path-join cells (paths/identity-name) (string (layer/file-stem keep) ".janet")))
      (def text (util/slurp-or file))
      (def forms (when text (try (parse-all (string text)) ([_] nil))))
      (def form (when forms (find |(defn-form? $ keep) forms)))
      (when form
        @{:label (string "generation " generation) :source (string "generation " generation "'s layer") :form form}))))

(defn- version-function
  "FORM, a defn of KEEP, as a function bound to no name -- its own calls of
  KEEP its own -- or nil when it does not compile in this image."
  [form keep]
  (def [_ _ & rest] form)
  (def body (if (string? (first rest)) (slice rest 1) rest))
  (def f (try (evolve/eval-form ~(fn ,keep ,;body)) ([_] nil)))
  (when (function? f) f))

(defn- misfit
  "Why FORM cannot stand in for STANDING -- it is no defn, or it does not take
  every call STANDING takes -- or nil."
  [form standing keep]
  (def f (when (defn-form? form keep) (version-function form keep)))
  (cond
    (not (defn-form? form keep)) "it is not a defn"
    (nil? f) "it does not compile in this image"
    (let [[omin omax ovar] (params-of standing) [nmin nmax nvar] (params-of f)]
      (unless (and (<= nmin omin) (or nvar (and (not ovar) (>= nmax omax))))
        (string "it takes " nmin (if nvar " or more" (if (= nmin nmax) "" (string " to " nmax)))
                " arguments where every call of it today takes " omin
                (if ovar " or more" (if (= omin omax) "" (string " to " omax))))))))

(defn- median [xs]
  (def s (sort (array ;xs)))
  (def n (length s))
  (if (odd? n) (s (div n 2)) (/ (+ (s (dec (div n 2))) (s (div n 2))) 2)))

(var- serving false)

(defn race-live
  "Serve KEEP's live calls among ENTRANTS -- @{:label :function}, or @{:label
  :standing true} for what stands -- one entrant a call in turn, each call
  timed, until each has race-calls calls or race-seconds pass. A version
  that raises is out, and that call is served again by what stands. => a
  record an entrant: @{:label :standing :calls :median-us :broken}."
  [keep entrants]
  (def records (map |(merge @{:calls 0 :times @[] :broken nil} $) entrants))
  (var tick 0)
  (def deadline (+ (util/monotonic) (limits :race-seconds)))
  (defn open? [r] (and (not (r :broken)) (< (r :calls) (limits :race-calls))))
  (defn pick []
    (var out nil)
    (for _ 0 (length records)
      (def r (records (% (++ tick) (length records))))
      (when (and (nil? out) (open? r)) (set out r)))
    out)
  (defn timed [r thunk]
    (def t0 (util/monotonic))
    (set serving true)
    (def v (defer (set serving false) (thunk)))
    (when (< (r :calls) (limits :race-calls))
      (++ (r :calls))
      (array/push (r :times) (* 1e6 (- (util/monotonic) t0))))
    v)
  (registry/add-hook! keep :fork-race
                      (fn [next & args]
                        (def r (unless serving (pick)))
                        (cond
                          (nil? r) (next ;args)
                          (r :standing) (timed r (fn [] (next ;args)))
                          (let [[ok v] (try [true (timed r (fn [] ((r :function) ;args)))]
                                         ([e] (if (= e registry/cancel-signal) (error e) [false e])))]
                            (if ok v
                              (do (put r :broken (string v)) (next ;args)))))))
  (defer (registry/remove-hook! keep :fork-race)
    (while (and (< (util/monotonic) deadline) (some open? records))
      (ev/sleep 0.1)))
  (seq [r :in records]
    @{:label (r :label) :standing (r :standing) :calls (r :calls)
      :median-us (unless (empty? (r :times)) (median (r :times))) :broken (r :broken)}))

(defn- timed-records [records]
  (filter |(and (not ($ :broken)) (>= ($ :calls) (limits :race-least))) records))

(defn- fastest [records]
  (first (sort-by |($ :median-us) (filter |(not ($ :standing)) (timed-records records)))))

(defn- choose [standing-passed passing records]
  (def standing (find |($ :standing) (timed-records records)))
  (def best (fastest records))
  (cond
    standing-passed (when (and best standing
                               (< (best :median-us) (* (- 1 (limits :race-faster)) (standing :median-us))))
                      (best :label))
    best (best :label)
    (find |(not (get (find (fn [r] (= $ (r :label))) records) :broken)) passing)))

(defn- swap
  "FORM, a defn of KEEP, live in KEEP's place and held: kept after one clean
  run, the definition it displaced put back if that run fails."
  [keep form]
  (def text (string/format "%j" form))
  (def ctx @{:session-id (get (dyn :nc/ctx) :session-id) :receipts @[] :calls @[]})
  (with-dyns [:nc/ctx ctx] (evolve/eval-form (evolve/rewrite form text ctx)))
  text)

(defn- us [r] (if (and r (r :median-us)) (string/format "%.1f us" (r :median-us)) "untimed"))

(defn- race-says [keep standing-passed passing records winner]
  (def name (string keep))
  (def won (find |(= winner ($ :label)) records))
  (def standing (find |($ :standing) records))
  (def best (fastest records))
  (def broken (seq [r :in records :when (r :broken)] (r :label)))
  (def calls (sum (map |($ :calls) records)))
  (cond
    (and winner standing-passed)
    (string winner "'s version is live in " name "'s place, HELD: " (us won) " a call against " (us standing)
            " for what stands, over " (won :calls) " and " (standing :calls) " live calls. One clean call writes it to the layer; (revert '"
            name ") puts the old one back until then.")
    winner
    (string "what stands fails the check and " winner "'s version passes it, so it is live in " name "'s place, HELD"
            (if (and won (won :median-us)) (string " (" (us won) " a call)") "")
            ". One clean call writes it to the layer; (revert '" name ") puts the old one back until then.")
    (empty? passing)
    (string "no version passed the check" (if standing-passed "" ", and what stands fails it too") ", so " name " stays as it was.")
    (and best standing (>= (standing :calls) (limits :race-least)))
    (string "nothing beat what stands by " (math/round (* 100 (limits :race-faster))) "%: it takes " (us standing)
            " a call and the best version, " (best :label) ", " (us best) ", so " name " stays as it was.")
    (string name " was called " calls " time" (if (= 1 calls) "" "s") " while the race listened (" (limits :race-seconds)
            " s), too few to time " (length passing) " version" (if (= 1 (length passing)) "" "s")
            " against what stands, " (limits :race-least) " calls each at least"
            (if (empty? broken) "" (string "; " (string/join broken ", ") " signalled on a live call"))
            ", so it stays as it was.")))

(defn- race [keep versions check sid generation]
  (def standing ((registry/entry keep) :base))
  (def directory ((turn/session sid) "cwd"))
  (def shaped (seq [v :in versions] (if-let [why (misfit (v :form) standing keep)] (merge v @{:out why}) v)))
  (def fit (filter |(nil? ($ :out)) shaped))
  (def answers (when (not (empty? versions))
                 (in-scratch (fn [scratch]
                               ((state :ask) (seq [v :in [nil ;(map |($ :form) fit)]]
                                               [generation (string/format "%j" (check-form check directory v))])
                                scratch)))))
  (def standing-passed (and answers (= 1 ((answers 0) :score))))
  (def tried (seq [[i row] :pairs fit]
               (def a (answers (inc i)))
               (if (= 1 (a :score))
                 (merge row @{:function (version-function (row :form) keep)})
                 (merge row @{:out (answer-words a)}))))
  (def passing (seq [r :in tried :when (nil? (r :out))] (r :label)))
  (def entrants [;(if standing-passed [@{:label "what stands" :standing true}] [])
                 ;(seq [r :in tried :when (nil? (r :out))] @{:label (r :label) :function (r :function)})])
  (def records (if (and (not (empty? passing)) (or standing-passed (> (length passing) 1)))
                 (race-live keep entrants) @[]))
  (def winner (when (not (empty? passing)) (choose standing-passed passing records)))
  (def form (when winner (get (find |(= winner ($ :label)) tried) :form)))
  (when form (swap keep form))
  (def srec (find |($ :standing) records))
  @{:keep keep
    :standing @{:passed standing-passed
                :detail (when (and answers (not standing-passed)) (answer-words (answers 0)))
                :calls (when srec (srec :calls)) :median-us (when srec (srec :median-us))}
    :versions (seq [row :in [;(filter |($ :out) shaped) ;tried]]
                (def rec (find |(= (row :label) ($ :label)) records))
                @{:label (row :label) :source (row :source) :passed (truthy? (index-of (row :label) passing))
                  :out (row :out) :calls (when rec (rec :calls)) :median-us (when rec (rec :median-us))
                  :broken (when rec (rec :broken))})
    :winner (when form winner)
    :says (if (empty? versions)
            (string "no version of " keep " was written to race, so it stays as it was")
            (race-says keep standing-passed passing records (when form winner)))})

(defn- newest-generation []
  (def ns (map |($ "n") (generations/all)))
  (if (empty? ns) (fail "this home has sealed no generation to try a version in") (max ;ns)))

# ------------------------------------------------------------------- the verb

(defn fork
  "(fork \"task\" ... :seconds N :from X :check C :keep NAME) -- fork the
  calling session at the turn running it, once per task (at most 4), and
  wait for every fork's turn to end: taken back to an earlier turn (:from
  -N, or a turn's id), after a way back through the generations (:from G,
  or an [old new] pair, with :check), racing the versions of a name the
  forks write (:keep NAME, with :check), or both. A fork's turn runs under
  :seconds (fork.seconds, 900): past them its tools are refused and it
  answers where it stands. => one table a task, in order: @{:task :session
  :status :answer :ran} (:steered when a person steered it); with a way
  back or a race, @{:bisect REPORT :forks RESULTS :race REPORT}, each there
  when the call made it."
  [& arguments]
  (def [tasks seconds from check keep] (parse-arguments arguments))
  (def [sid turn-id] (caller))
  (def anchor (if (turn-from? from) (earlier-turn sid turn-id from) turn-id))
  (def position (if (= anchor turn-id) (store/cursor (st)) (anchor-position sid anchor)))
  (def report (when (and from (not (turn-from? from))) (way-back from check sid)))
  (def rivals (when keep (seq [n :range-to [1 (length tasks)]] (rival-name n keep))))
  (def texts (seq [[i task] :pairs tasks]
               (string (string/format (if (= anchor turn-id) (words :task) (words :earlier))
                                      (inc i) (length tasks) task (if (> (length tasks) 1) (words :siblings) ""))
                       (if report (string/format (words :bisect) (report :says)) "")
                       (if keep (keep-words keep (rivals i) check) ""))))
  (if (not (or report keep))
    ((run-forks sid anchor position tasks texts seconds nil) 0)
    (defer (each r (or rivals []) (try (registry/forget! r) ([_] nil)))
      (def [results forks] (if (empty? tasks) [nil nil] (run-forks sid anchor position tasks texts seconds rivals)))
      (def out @{})
      (when report (put out :bisect report))
      (when results (put out :forks results))
      (when keep
        (def versions [;(filter identity (map |(fork-version $ keep) (or forks [])))
                       ;(if (and report (= :found (report :verdict)))
                          (filter identity [(generation-version (report :good) keep)]) [])])
        (put out :race (race keep versions check sid (newest-generation))))
      out)))

(evolve/expose 'fork fork (get (dyn 'fork) :doc))
