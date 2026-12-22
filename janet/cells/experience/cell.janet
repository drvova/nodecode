# experience -- the backward pass: a fork reflects on each turn, the recap back.
#
# SPDX-License-Identifier: MIT
# Derived from nodecode-experience in the Nodecode cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-experience, MIT).
#
# After an operator turn a fork of the session reflects on it -- one request
# behind the origin's history, with tools: it records sightings with verbatim
# quotes in the use ledger (usage.jsonl under the home), keeps memories and
# skills as definitions, and answers a recap that is recorded back into the
# session as its own note.
#
# When an operator turn ends, a fact listener queues it and pokes the one
# reflector fiber (upstream's :frame observer and reflector thread).  The
# reflector FORKS the session at that turn -- a session with the origin as
# parent and the turn as anchor, which composes the origin's chain up to it --
# and submits the reflection's request into the child.  The child's answer
# goes back into the origin as one recorded exchange (record-exchange), only
# while the origin is idle and no operator turn arrived since; either way the
# child's own log keeps one experience.recap fact: landed, or dropped and why.
#
# A reflection is fenced: a hook on the tool point holds a session this cell
# made to eval, and its eval to the cell's verbs, help and index, the
# definitions it keeps (defn, defmacro, define-memory, define-skill), and
# edit or forget over plain values.  A hook on turn-budget caps it, a hook on
# name-session leaves it unnamed.
#
# Upstream's experience:sight, experience:sightings, experience:attention and
# experience:reflect are experience/sight, experience/sightings,
# experience/attention and experience/reflect here.  What this port does not
# carry: upstream's index RANKS definitions by the ledger (helped +1, harm -1,
# a keep, a view, a call); Janet's (index) does not rank, so a sighting is
# recorded and read back but moves no rank yet.  Upstream lists the
# definitions a turn read through help (the ledger's view lines); Janet writes
# no view lines, so the reflection's request names none.  A marked recap is
# posted to every attached client as a notice -- Janet has no room to post it
# in -- and the recap's exchange carries no usage facts of the child's turn:
# record-exchange takes none.
#
# Config: "experience": {"reflect": "tools", "recap": true, "recap_lines": 1}

# --- the vocabulary ----------------------------------------------------------------

(def kinds
  "helped: a definition of the index was read or followed, and a moment of
  the turn shows it paid. harm: following one caused damage. confounded: it
  was in play, but the turn cannot tell its part from the rest. no-effect:
  read or followed, and nothing in the turn changed because of it. call: a
  definition of the organism's own ran and did its job. verification: an
  evidence check over a target, with a status and, unless it passed, the
  smallest next step."
  ["helped" "harm" "confounded" "no-effect" "call" "verification"])

(def kind-recap
  "The kind of the one fact a settled reflection leaves in its own session's
  log: what became of its recap."
  "experience.recap")

(def turn-ends "The facts that end a turn." ["turn.completed" "turn.failed" "turn.cancelled"])

(def settings "The section as started; nil while the cell is stopped." @{})
(def state
  "The live tables, rebuilt empty at every start: :children child -> [origin
  turn]; :recorded the turn ids this cell recorded (the recaps); :announced
  the children whose recap is marked; :reflections those in flight;
  :pending [origin turn kind] waiting for the reflector, one per origin."
  @{:children @{} :recorded @{} :announced @{} :reflections @[] :pending @[] :chan nil})

(defn- fail [& parts] (error (string ;parts)))
(defn- one-line [s] (string/join (filter |(not= "" $) (string/split "\n" (string/replace-all "\r" "" (string s)))) " "))
(defn- clip [s n] (def s (string s)) (if (> (length s) n) (string (string/slice s 0 (max 0 (- n 1))) "…") s))
(defn- trimmed [s] (string/trim (string (or s ""))))
(defn- plural [n word] (string n " " word (if (= 1 n) "" "s")))

(defn ours?
  "True for a session this cell created: a reflection."
  [session-id]
  (and (string? session-id) (string/has-prefix? "experience-" session-id)))

# --- the ledger ------------------------------------------------------------------------
# A sighting is one line of the use ledger, usage.jsonl under the home, in the
# core's line shape: at, name (downcased), kind, session, and the sighting's
# own members -- turn, quote, note, status, next.

(defn ledger-path "The use ledger." [] (home-path "usage.jsonl"))

(defn- iso-now []
  (def d (os/date (os/time)))
  (string/format "%04d-%02d-%02dT%02d:%02d:%02dZ" (d :year) (inc (d :month)) (inc (d :month-day))
                 (d :hours) (d :minutes) (d :seconds)))

(defn note-use
  "Append one line to the use ledger: NAME (downcased), KIND, SESSION and
  EXTRA's members where a value is given.  => the line's table."
  [name kind session extra]
  (def line @{"at" (iso-now) "name" (string/ascii-lower (string name)) "kind" kind "session" session})
  (eachp [k v] extra (unless (nil? v) (put line k v)))
  (def f (file/open (ledger-path) :ab))
  (file/write f (string (json-encode line) "\n"))
  (file/close f)
  line)

(defn ledger-lines
  "The ledger's lines as tables, oldest first; a line that does not read is skipped."
  []
  (def p (ledger-path))
  (if (os/stat p)
    (seq [l :in (string/split "\n" (string (slurp p)))
          :when (not= "" (trimmed l))
          :let [v (try (json-decode l) ([_] nil))]
          :when (dictionary? v)]
      v)
    @[]))

(defn experience-lines
  "The ledger's sightings -- its lines of kinds that carry a quote -- oldest
  first, about NAME when given."
  [&opt name]
  (filter |(and (index-of ($ "kind") kinds) ($ "quote") (or (nil? name) (= name ($ "name"))))
          (ledger-lines)))

# --- the log, read -------------------------------------------------------------------------

(defn- turn-facts-of [session turn &opt types]
  (filter |(and (= turn ($ "turn_id")) (or (nil? types) (index-of ($ "type") types))) (session-facts session)))

(defn session-source-kind
  "The source kind of SESSION's first turn, or nil."
  [session]
  (when-let [e (find |(= "turn.started" ($ "type")) (session-facts session))]
    (get-in e ["payload" "source" "kind"])))

(defn turn-facts
  "[source disposition tool-calls] of TURN in ORIGIN, from the log: the
  source kind its start carries (`in_process' for none, the kernel's default
  provenance), `recorded' for a recorded exchange, and how many tool calls it
  made."
  [origin turn]
  (def fs (turn-facts-of origin turn))
  (def started (get (find |(= "turn.started" ($ "type")) fs) "payload"))
  [(or (get-in started ["source" "kind"]) "in_process")
   (if (= "exchange" (get started "kind")) "recorded"
     (get (get (find |(= "turn.input_committed" ($ "type")) fs) "payload") "disposition"))
   (length (filter |(= "turn.tool_call_started" ($ "type")) fs))])

(defn attributed-source
  "The source kind a turn of ORIGIN admitted under SOURCE is judged by:
  SOURCE, unless it is `in_process' -- a turn that carries no source of its
  own -- which continues the work of whoever founded ORIGIN.  A team node's
  wake is the team's, never the operator's."
  [origin source]
  (if (= source "in_process") (or (session-source-kind origin) source) source))

(defn reflect-decision
  "Whether a turn is reflected on: :reflect, or why not -- :recorded (a recap
  this cell wrote), :off, :source (not an operator's turn), :limited (the
  provider refused the turn for a limit), :quiet (under `reflect: tools', a
  completed turn that ran no tool)."
  [cfg kind source disposition tool-calls &named by-hand limited]
  (cond
    (= disposition "recorded") :recorded
    by-hand :reflect
    (= (cfg :reflect) "off") :off
    (not (index-of source (cfg :sources))) :source
    limited :limited
    (and (= (cfg :reflect) "tools") (= kind "turn.completed") (zero? tool-calls)) :quiet
    :reflect))

(defn turn-limited?
  "Whether the provider refused TURN of ORIGIN for a limit: a retry or the
  failure itself carries HTTP 429."
  [origin turn]
  (truthy? (find |(= 429 (get-in $ ["payload" "status"]))
                 (turn-facts-of origin turn ["turn.provider_retry" "turn.failed"]))))

(defn newest-completed-turn
  "The newest turn of SESSION that completed and was not a recorded
  exchange, or nil."
  [session]
  (def done (reverse (filter |(= "turn.completed" ($ "type")) (session-facts session))))
  (var found nil)
  (each e (array/slice done 0 (min 8 (length done)))
    (when (and (nil? found) (not= "recorded" ((turn-facts session (e "turn_id")) 1)))
      (set found (e "turn_id"))))
  found)

(defn turn-definitions
  "The names TURN of ORIGIN kept, lowercased and distinct: the receipts its
  eval results carry ([layer: kept NAME], [knowledge: kept KIND NAME])."
  [origin turn]
  (def names @[])
  (each e (turn-facts-of origin turn ["turn.tool_result"])
    (def text (string (or (get-in e ["payload" "result"]) "")))
    (each m (or (peg/match ~(any (+ (* "[layer: kept " (<- (some (if-not (set "] \n") 1))) "]")
                                    (* "[knowledge: kept " (some (if-not (set " ]") 1)) " " (<- (some (if-not (set "] \n") 1))) "]")
                                    1))
                           text) [])
      (def n (string/ascii-lower m))
      (unless (index-of n names) (array/push names n))))
  names)

(defn answer-text "The text blocks of an assistant message fact's PAYLOAD." [payload]
  (string/join (seq [b :in (or (get payload "blocks") []) :when (= "text" (get b "type"))] (get b "text")) ""))

# --- the request ---------------------------------------------------------------------------

(defn reflection-prompt
  "The reflection's request, over the names the turn kept (a list or nil),
  the repair-attempt bound, the origin's directory (or nil), the names the
  turn read (a list or nil) and the recap's line count.  Data, so a layer can
  reword it."
  [kept repairs project read recap-lines]
  (string "[experience] The turn above just ended. You are the same assistant, reflecting before the next request; nothing you say here reaches the operator except your final answer - your recap, recorded in the session as your note to yourself and posted to them only when you mark it (step 4). Do these in order, each through eval, then answer."
          "\n1. Sightings. For each memory or skill of the index that mattered in the turn above, and for each definition of your own that did its job - one you kept this turn"
          (if (empty? (or kept [])) "" (string ": " (string/join kept ", ")))
          ", or one an earlier session kept - call (experience/sight \"kind\" \"name\" :quote \"...\") with :quote a verbatim line from the turn above, and :note when a word helps - no quote, no sighting. kind is helped (read or followed, and the quote is the moment it changed what happened for the better), harm (following it caused damage), call (a definition of yours ran and did its job; :quote the call or its result), confounded (it was in play, but the turn cannot tell its part from the rest: several things changed at once, or one good or bad outcome is all that speaks for it) or no-effect (you read or followed it expecting it to matter, and nothing in the turn changed because of it). A turn that went well is not a moment: a definition in it is helped only when a quote shows it paid, and confounded otherwise - an invented credit misleads every later session. name is the definition's name as (index) lists it. Nothing stood out: call nothing."
          "\n2. Verification. If the turn changed code, config, data, a live surface, or made a claim, reconstruct the intended user-visible invariant and check the narrowest evidence available in the turn, durable facts, or existing safe verbs. For each target, call (experience/sight \"verification\" \"target\" :status \"passed|failed|blocked|skipped\" :next \"...\" :quote \"...\" :note \"...\"). A passed check names the evidence. A failed, blocked or skipped check names its smallest next step. A write receipt is not proof: read the result back. If evidence fails and the requested change is clear, make at most "
          (plural repairs "bounded repair attempt")
          " per target through existing safe definitions, then verify again. If repair needs a new permission, a broad rewrite, or an unknown external effect, mark it blocked and name the next action. Never invent a command or claim a check ran."
          "\n3. Keeps. Keep what the next session would otherwise rediscover, as definitions, each one eval of the form itself: a standing preference or correction the operator stated in so many words - (define-memory name \"one declarative sentence\" :type :feedback), :type :user for who they are; "
          (if project (string "a fact about this project - (define-memory name \"in " project " ...\" :type :project); ") "")
          "a procedure this turn worked out that no definition of yours covers and a later session would repeat - (define-skill name \"one sentence\" \"when to use\\nthe steps, one per line\"); a procedure this image can run is a defn, not prose. A procedure or lesson rests on this turn's evidence, carried in its text: when (a skill's when-to-use line) - the shape of situation it applies to, the pattern and not this task's facts: too generic ('be thorough') changes nothing, too specific never fires again; evidence - the moment in the turn above that shows it, what went wrong before it and what worked after, quoted; confidence - high or medium, and why. When one good outcome or several changes at once are all that stand behind it, narrow it to what the turn does show, or keep nothing. A fact true only of this folder - a path, a mapping, a value - is written as a fact of it (in this project ...), never as a general rule; procedure is written for any later task it fits. A definition you read this turn"
          (if (empty? (or read [])) "" (string " (" (string/join read ", ") ")"))
          " that was wrong or incomplete: (edit its file old new) - (help 'name) names the file; one that misled you: (forget name). (index \"text\") first: extend what is there before adding a second. Never keep an environment failure, a claim that a tool does not work, an error that resolved, a one-off task, or a method that never worked. Every keep is one commit under this reflection's session, undone with git; nothing to keep is a fine answer."
          "\n4. The recap. Answer with the recap alone: one line - at most " (plural recap-lines "line")
          " - in your own voice, what you would tell yourself before the next request: what was asked, what was done, what is open, what to carry forward, compressed into that line. No preamble, no headings, no line breaks. It is silent - a note to yourself, never posted. If, and only if, it demands the operator's attention (something broke they would act on, a decision only they can make, a risk), call (experience/attention) before you answer and make that one line a straightforward call-to-action - what they should know or do - since it is then posted to them as one notice."))

# --- the fork -------------------------------------------------------------------------------

(defn- unused-name [base]
  (var name base)
  (var n 1)
  (while (session-info name) (++ n) (set name (string base "-" n)))
  name)

(defn find-reflection "The reflection in flight in CHILD, or nil." [child]
  (find |(and (= child ($ :child)) (nil? ($ :status))) (state :reflections)))

(defn fork-reflection
  "Fork ORIGIN at TURN and put the reflection's request into the child.
  => the child session id."
  [origin turn]
  (def o (or (session-info origin) (fail "no session " origin)))
  (def child (unused-name (string "experience-" origin "-" turn)))
  (def command-id (string "experience:" child ":reflect"))
  (def reflection @{:origin origin :turn turn :child child :command-id command-id
                    :started (os/time) :answer nil :status nil :child-turn nil})
  # The create carries the origin's model, or the section's own; an anchored
  # fork composes the origin's chain up to TURN.
  (create-session :id child :cwd (o "cwd") :parent origin :kind "experience"
                  :fork-cursor (log-head) :anchor-turn-id turn
                  :target (if (and (settings :provider) (settings :model))
                            {"provider" (settings :provider) "model" (settings :model)}
                            {"provider" (o "provider") "model" (o "model") "effort" (o "effort")}))
  (put (state :children) child [origin turn])
  # On the list before the submit: a turn that dies inside the submit still finds its record.
  (array/push (state :reflections) reflection)
  (try
    (submit-turn child (reflection-prompt (turn-definitions origin turn) (settings :repairs)
                                          (o "cwd") nil (settings :recap-lines))
                 :command-id command-id :source {"kind" "experience" "id" origin})
    ([e]
      (put state :reflections (filter |(not= reflection $) (state :reflections)))
      (put (state :children) child nil)
      (error e)))
  child)

(defn reflect-turn
  "Reflect on TURN of ORIGIN when the settings say so.  => [decision child],
  CHILD the reflection session when one was forked."
  [origin turn kind &named by-hand]
  (def [source disposition calls] (turn-facts origin turn))
  (def decision (reflect-decision settings kind (attributed-source origin source) disposition calls
                                  :by-hand by-hand :limited (turn-limited? origin turn)))
  (if (= decision :reflect) [:reflect (fork-reflection origin turn)] [decision nil]))

# --- the fence and the budget -----------------------------------------------------------------

(var budget
  "The limits a reflection runs under when the experience section names none:
  nil, the cap every other turn runs under.  Data, so a layer can set one:
  @{:seconds N :calls N :tokens N}, each key optional."
  nil)

(defn reflection-budget "The limits the section names, or nil when none is set." []
  (def out @{})
  (each [k s] [[:seconds :budget-seconds] [:calls :budget-calls] [:tokens :budget-tokens]]
    (when (settings s) (put out k (settings s))))
  (when (not (empty? out)) out))

(def read-verbs "The core's verbs a reflection may call: the ones that read what is kept." ['help 'index])
(def cell-verbs "The verbs of this cell a reflection may call."
  ['experience/sight 'experience/sightings 'experience/attention 'experience/reflect])
(def kept-operators "What a reflection keeps, whole: a definition is written to its folder."
  ['defn 'defmacro 'define-memory 'define-skill])
(def act-operators "What a reflection may do to a definition it read: change its file, or forget it."
  ['edit 'forget])

(defn verb? [sym] (and (symbol? sym) (truthy? (or (index-of sym read-verbs) (index-of sym cell-verbs)))))

(defn value-offender
  "The first subform of FORM that acts, or nil when FORM only computes a
  value: a literal or a symbol, a quoted datum, a string of the call's own
  ($ \"name\"), a bracket tuple, array, struct or table of such, a do of
  such, a verb called on such."
  [form]
  (cond
    (or (array? form) (and (tuple? form) (= :brackets (tuple/type form))))
    (some value-offender form)
    (dictionary? form) (or (some value-offender (keys form)) (some value-offender (values form)))
    (not (tuple? form)) nil
    (empty? form) nil
    (= 'quote (form 0)) (if (= 2 (length form)) nil form)
    (= '$ (form 0)) (if (all |(not (or (tuple? $) (array? $) (dictionary? $))) (slice form 1)) nil form)
    (or (= 'do (form 0)) (verb? (form 0))) (some value-offender (slice form 1))
    form))

(defn snippet-offender
  "The first subform of top-level FORM a reflection may not evaluate, or nil."
  [form]
  (cond
    (and (tuple? form) (index-of (get form 0) kept-operators) (symbol? (get form 1))) nil
    (and (tuple? form) (index-of (get form 0) act-operators)) (some value-offender (slice form 1))
    (value-offender form)))

(defn fence-refusal
  "The refusal a reflection gets for calling tool NAME with ARGUMENTS, or
  nil when the call may run.  A snippet that does not read passes: the eval
  tool reports the reader's verdict and runs none of it."
  [name arguments]
  (if (not= name "eval")
    (string "refused by nodecode-experience: a reflection works through eval alone, so " name " did not run")
    (let [text (get arguments "form")
          forms (if (string? text) (try (snippet-forms text) ([_] @[])) @[])
          offender (try (some snippet-offender forms) ([_] (first forms)))]
      (when offender
        (string "refused by nodecode-experience: a reflection calls its verbs (experience/sight, "
                "experience/attention, help, index), keeps definitions (defn, defmacro, define-memory, "
                "define-skill) and edits or forgets them (edit, forget), nothing else; "
                (clip (one-line (string/format "%j" (if (and (tuple? offender) (not (empty? offender))) (offender 0) offender))) 80)
                " is neither, so the snippet did not run")))))

(defn- fence-hook
  "On the tool point: hold a session this cell made to its verbs; every other
  session's call passes through untouched."
  [next op]
  (def refusal (and (ours? (op :session-id)) (fence-refusal (op :name) (op :arguments))))
  (if refusal [refusal true] (next op)))

(defn- budget-hook
  "On turn-budget: a reflection runs under the section's budget, else
  `budget', else the cap every other turn runs under."
  [next turn]
  (if (ours? (turn :session-id))
    (or (reflection-budget) budget (next turn))
    (next turn)))

(defn- naming-hook
  "On name-session: a reflection is never named; every other session is NEXT's."
  [next session-id text]
  (unless (ours? session-id) (next session-id text)))

# --- the recap ----------------------------------------------------------------------------------

(def recap-input
  "The user half of the recorded exchange when it lands right under the turn it recaps."
  "[experience] recap of the turn above, by a reflection of this session")

(defn recap-input-behind
  "The user half when turns nobody asked for landed between the recapped
  turn and this one: over the turn's number, the first words of its request,
  and how many turns came between."
  [n words since]
  (string "[experience] recap of turn " n ", " (string/format "%j" words)
          ", by a reflection of this session; " (plural since "turn") " since, none the operator's"))

(defn turns-since
  "[[turn source recorded?] ...]: every turn ORIGIN admitted after TURN
  completed, oldest first; nil when nothing came after."
  [origin turn]
  (when-let [done (find |(and (= turn ($ "turn_id")) (= "turn.completed" ($ "type"))) (session-facts origin))]
    (seq [e :in (session-facts origin (done "seq")) :when (= "turn.started" (e "type"))]
      [(e "turn_id") (or (get-in e ["payload" "source" "kind"]) "in_process")
       (= "exchange" (get-in e ["payload" "kind"]))])))

(defn operator-turn?
  "Whether a turn of SOURCE is the operator's own: a reflected source kind,
  and not a recorded exchange."
  [source recorded]
  (and (index-of source (settings :sources)) (not recorded)))

(defn recap-user-half "The user half over the turns SINCE." [origin turn since]
  (if (empty? (or since []))
    recap-input
    (let [done (find |(and (= turn ($ "turn_id")) (= "turn.completed" ($ "type"))) (session-facts origin))
          committed (find |(and (= turn ($ "turn_id")) (= "turn.input_committed" ($ "type"))) (session-facts origin))]
      (recap-input-behind (get-in done ["payload" "turn-number"])
                          (clip (one-line (or (get-in committed ["payload" "message"]) "")) 60)
                          (length since)))))

(defn record-recap
  "Record the child's answer into the origin as one settled exchange, only
  while the origin is idle and no operator turn arrived since the reflected
  one.  => [turn-id reason since]."
  [reflection]
  (def origin (reflection :origin))
  (def turn (reflection :turn))
  (def lines (filter |(not= "" (trimmed $)) (string/split "\n" (or (reflection :answer) ""))))
  (def answer (clip (string/join (array/slice lines 0 (min (length lines) (settings :recap-lines))) "\n") 1500))
  (def announce ((state :announced) (reflection :child)))
  (cond
    (= "" answer) [nil "empty-answer" nil]
    (nil? (session-info origin)) [nil "origin-gone" nil]
    (running-turn-id origin) [nil "not-idle" nil]
    (let [since (or (turns-since origin turn) @[])]
      (if (find |(operator-turn? ($ 1) ($ 2)) since)
        [nil "operator-turn-since" (length since)]
        (let [tid (record-exchange origin (recap-user-half origin turn since) answer
                                   :command-id (string "experience:" (reflection :child) ":recap")
                                   :source {"kind" "experience" "id" (reflection :child)})]
          (if tid
            (do (put (state :recorded) tid true)
              (when announce (notice answer :key nil))
              [tid nil (length since)])
            [nil "not-recorded" (length since)]))))))

(defn note-recap-outcome
  "Append the experience.recap fact of REFLECTION, whose recap landed as
  RECAP-TURN or was dropped for REASON, into the reflection's own log."
  [reflection recap-turn reason &opt since]
  (when (session-info (reflection :child))
    (try
      (record-fact (reflection :child) kind-recap
                   (merge @{"origin" (reflection :origin) "turn" (reflection :turn)
                            "outcome" (if recap-turn "landed" "dropped")}
                          (if reason {"reason" reason} {})
                          (if recap-turn {"recap-turn" recap-turn} {})
                          (if since {"since" since} {})
                          (if ((state :announced) (reflection :child)) {"announced" true} {})
                          (if (reflection :status) {"status" (reflection :status)} {})))
      ([e] (eprint "experience: what became of reflection " (reflection :child) "'s recap is not recorded: " e) nil))))

(defn settle-reflection
  "The child's turn ended: record the recap, or drop it, and leave one
  experience.recap fact in the child's log saying which and why.  => true
  when a recap was recorded."
  [reflection]
  (def [recap-turn reason since]
    (cond
      (empty? settings) [nil "stopped"]
      (= "turn.cancelled" (reflection :status)) [nil "cancelled"]
      (not= "turn.completed" (reflection :status)) [nil "failed"]
      (not (settings :recap)) [nil "recap-off"]
      (nil? (reflection :answer)) [nil "empty-answer"]
      (try (record-recap reflection)
        ([e] (note-recap-outcome reflection nil "error") (error e)))))
  (note-recap-outcome reflection recap-turn reason since)
  (truthy? recap-turn))

# --- the observer and the reflector ----------------------------------------------------------

(defn poke "Wake the reflector: something queued, settled or ended." []
  (when-let [ch (state :chan)]
    (when (zero? (ev/count ch)) (ev/give ch :poke))))

(defn observe
  "Fold one appended fact: a child's newest answer and its end, or an
  operator turn's end.  Tables and a poke, no I/O."
  [e]
  (def session (e "session_id"))
  (def type (e "type"))
  (def turn (e "turn_id"))
  (when (and (string? session) type)
    (if-let [r (find-reflection session)]
      (do
        (when (and turn (nil? (r :child-turn))) (put r :child-turn turn))
        (cond
          (= type "turn.assistant_message_completed")
          (let [text (answer-text (e "payload"))] (unless (= "" text) (put r :answer text)))
          (index-of type turn-ends) (do (put r :status type) (poke))))
      (when (and (index-of type turn-ends) (string? turn) (not (ours? session))
                 (not ((state :recorded) turn)))
        # Queued, replacing an older queued turn of the same origin.
        (put state :pending @[[session turn type] ;(filter |(not= session ($ 0)) (state :pending))])
        (poke)))))

(defn tick
  "One pass of the reflector: fork what is queued, record what settled."
  []
  (def busy (seq [r :in (state :reflections) :unless (r :status)] (r :origin)))
  (def ready (filter |(not (index-of ($ 0) busy)) (state :pending)))
  (put state :pending (filter |(not (index-of $ ready)) (state :pending)))
  (each [origin turn kind] (reverse ready)
    (try (reflect-turn origin turn kind)
      ([e] (eprint "experience: turn " turn " of " origin " not reflected on: " e))))
  (def done (filter |($ :status) (state :reflections)))
  (put state :reflections (filter |(nil? ($ :status)) (state :reflections)))
  (each r done
    (try (settle-reflection r)
      ([e] (eprint "experience: reflection " (r :child) " not settled: " e)))
    # The mark served its settling; a stale one must not announce the next.
    (put (state :announced) (r :child) nil)))

# --- the verbs ----------------------------------------------------------------------------------

(defn defined?
  "Whether NAME is a definition the session reads: a kept memory or skill,
  or a definition of the image that (help 'name) documents."
  [name]
  (def n (string/ascii-lower name))
  (or (truthy? (find |(= n (string/ascii-lower (string ($ :name)))) (index)))
      (truthy? (try (help (symbol name)) ([_] nil)))))

(defn origin-of
  "[origin turn]: the session and turn a sighting from SESSION is about -- a
  reflection's origin and reflected turn, else SESSION and its running turn,
  else its newest completed one."
  [session]
  (if-let [entry (and session ((state :children) session))]
    entry
    [session (when session (or (running-turn-id session) (newest-completed-turn session)))]))

(defn sight
  "Record one sighting about the turn this session reflects on: KIND one of
  helped, harm, confounded, no-effect, call or verification; NAME the
  definition as (index) lists it, or for a verification the target checked,
  with :status passed, failed, blocked or skipped and, unless it passed,
  :next its smallest follow-up; :quote a verbatim line from that turn
  (required).  => one line naming the sighting."
  [kind name &named status next quote note]
  (def kind (when (string? kind) (string/ascii-lower (trimmed kind))))
  (unless (index-of kind kinds)
    (fail "kind must be one of " (string/join kinds ", ") ", not " (string/format "%j" kind)))
  (def quote (when (string? quote) (one-line quote)))
  (unless (and quote (>= (length quote) 8))
    (fail "a sighting needs :quote, a verbatim line from the turn it is about (at least 8 characters); no quote, no sighting"))
  (def quote (clip quote 400))
  (def name (when (or (string? name) (symbol? name) (keyword? name)) (trimmed (string name))))
  (unless (and name (pos? (length name)))
    (fail "a sighting names the definition it is about, as the index lists it, or a verification's target"))
  (def name (clip (one-line name) 160))
  (def status (when status (string/ascii-lower (trimmed (string status)))))
  (def next (when next (clip (one-line (string next)) 300)))
  (if (= kind "verification")
    (do
      (unless (index-of status ["passed" "failed" "blocked" "skipped"])
        (fail "a verification :status is passed, failed, blocked or skipped"))
      (when (and (index-of status ["failed" "blocked" "skipped"]) (or (nil? next) (= "" next)))
        (fail "a " status " verification names :next, its smallest follow-up check")))
    (when (or status next) (fail ":status and :next belong only to verification sightings")))
  (unless (or (nil? note) (string? note)) (fail "note must be a string, not " (string/format "%j" note)))
  (def [origin turn] (origin-of (session-id)))
  (unless origin (fail "no session to attribute the sighting to; call this inside a turn"))
  (unless (or (= kind "verification") (defined? name))
    (fail "no definition named " name " in the index; (index \"text\") finds one"))
  (note-use (if (= kind "verification") name (string/ascii-lower name)) kind origin
            {"turn" turn "quote" quote "note" (when note (clip (one-line note) 300)) "status" status "next" next})
  (string "sighted " kind " " name " for " origin (if status (string " (" status ")") "") (if next (string " -> " next) "")))

(defn sightings
  "The sightings in the ledger, newest first: about NAME when given, at most LIMIT lines."
  [&named name limit]
  (def limit (or limit 20))
  (unless (and (int? limit) (pos? limit)) (fail "limit must be a whole number of at least 1"))
  (def rows (reverse (experience-lines (when name (string/ascii-lower (string name))))))
  (if (empty? rows)
    "no sightings yet"
    (string/join
      (seq [l :in (array/slice rows 0 (min limit (length rows)))]
        (string (string/slice (or (l "at") "") 0 (min 10 (length (or (l "at") "")))) " " (l "kind") " " (l "name")
                (if (l "status") (string "/" (l "status")) "") " " (l "session") ": "
                (string/format "%j" (clip (l "quote") 160))
                (if (l "note") (string " (" (l "note") ")") "") (if (l "next") (string " -> " (l "next")) "")))
      "\n")))

(defn reflect
  "Reflect on TURN of SESSION now -- this session and its newest completed
  turn by default -- in a fork of it: its sightings land as it goes, its
  recap is recorded only if the session is idle at that turn when it ends."
  [&named session turn]
  (def session (or session (session-id) (fail "no session here; pass :session")))
  (def turn (or turn (newest-completed-turn session) (fail "session " session " has no completed turn yet")))
  (def [decision child] (reflect-turn session turn "turn.completed" :by-hand true))
  (if child
    (string "reflecting on turn " turn " of " session " in session " child "; its sightings land as it goes, "
            "the recap only if " session " is idle at that turn when it ends")
    (string "turn " turn " of " session " is not reflected on: " decision)))

(defn attention
  "Mark this reflection's recap as demanding the operator's attention: it is
  then posted to them as one notice, instead of staying the silent note to
  yourself it is by default.  => one line saying so; a refusal when no
  reflection is in flight."
  []
  (def session (session-id))
  (unless (and session (find-reflection session))
    (fail "no reflection is in flight for this session; attention marks a reflection's recap"))
  (put (state :announced) session true)
  (string "marked: the recap will reach the operator as a note (" session ")"))

# --- /experience -----------------------------------------------------------------------------------

(defn recap-outcomes
  "[landed dropped reasons]: the recaps the log says landed and were dropped,
  REASONS [[reason count] ...] of the dropped ones, the most first."
  []
  (var landed 0)
  (var dropped 0)
  (def counts @{})
  (def order @[])
  (each e (facts-of-type kind-recap)
    (def p (e "payload"))
    (if (= "landed" (p "outcome"))
      (++ landed)
      (let [r (or (p "reason") "unknown")]
        (++ dropped)
        (unless (counts r) (array/push order r))
        (put counts r (inc (or (counts r) 0))))))
  [landed dropped (sort-by |(- ($ 1)) (map |[$ (counts $)] order))])

(defn summary-line []
  (def lines (experience-lines))
  (defn n [k] (length (filter |(= k ($ "kind")) lines)))
  (def [landed dropped reasons] (recap-outcomes))
  (string "experience: " (plural (length lines) "sighting") " (helped " (n "helped") " · harm " (n "harm")
          " · confounded " (n "confounded") " · no-effect " (n "no-effect") " · call " (n "call")
          " · checks " (n "verification") ") · reflect " (settings :reflect) " · recaps " landed " landed, "
          dropped " dropped" (if (empty? reasons) "" (string " (" (string/join (map |(string ($ 0) " " ($ 1)) reasons) ", ") ")"))
          " · " (ledger-path)))

(defn panel [summary]
  (list-dialog :title "Experience" :summary summary
               :rows [(run-row "Reflect on the last turn now" "/experience reflect"
                               :detail "a fork of this session looks back on its newest completed turn")]))

(def- choices "The words /experience takes." ["reflect"])

(defn run-slash
  "The answer to one /experience: typed alone, its sightings and its panel.
  A word it does not take is raised (verbs/read-choice)."
  [args session-id]
  (case (first (verbs/read-choice "experience" args choices))
    nil (let [line (summary-line)] [line (panel line)])
    "reflect" (with-dyns [:nc/ctx @{:session-id session-id}] (reflect :session session-id))))

# --- the manual -----------------------------------------------------------------------------------

(def primer
  "What (help :experience) answers while the cell runs."
  "The experience cell reflects on this session. After a turn that ran a tool or was stopped, a fork of this session reflects on that turn: it records sightings - memories and skills of the index that helped or did harm, definitions of your own that did their job, verification checks - each with a verbatim quote, in the use ledger (usage.jsonl under the home); it keeps what the next session would otherwise rediscover as definitions (define-memory, define-skill), one commit each; and it answers a recap. That recap is recorded here as a recorded exchange: a user line beginning `[experience] recap' - of the turn above, or of an earlier turn by number when turns nobody asked for landed in between - and under it the recap in your own voice, written by that reflection; read it as your own note to yourself, never as something the operator said. A recorded exchange is silent; only a recap the reflection marked (experience/attention), one that demands the operator's attention, is posted to them as one notice. Verbs, in eval, every one a string, every refusal an error with the reason:
  (experience/sight \"kind\" \"name\" :status s :next s :quote s :note s)   one sighting about the turn being reflected on; kind helped|harm|confounded|no-effect|call|verification; name the definition as the index lists it, or a verification's target, which takes :status and (unless passed) :next; :quote is required and verbatim
  (experience/sightings :name n :limit n)   the sightings in the ledger, newest first
  (experience/attention)   mark this reflection's recap as demanding the operator's attention; only a marked recap is posted to them, as one notice
  (experience/reflect :session s :turn t)   reflect on a turn now (this session's newest completed one by default)")

# --- the declaration -------------------------------------------------------------------------------

(defn- read-settings [cfg]
  (def reflect (section-value cfg "experience" "reflect" :string :fallback "tools"))
  (unless (index-of reflect ["tools" "every" "off"])
    (error (string "experience.reflect is " (string/format "%j" reflect) "; tools, every or off")))
  (def sources (section-value cfg "experience" "sources" :array :fallback []))
  @{:reflect reflect
    :recap (section-value cfg "experience" "recap" :boolean :fallback true)
    :recap-lines (section-value cfg "experience" "recap_lines" :integer :fallback 1 :min 1)
    :sources (if (empty? sources) ["gateway" "in_process"] sources)
    :provider (section-value cfg "experience" "provider" :string)
    :model (section-value cfg "experience" "model" :string)
    :repairs (section-value cfg "experience" "verification_repair_attempts" :integer :fallback 1 :min 0)
    :budget-seconds (section-value cfg "experience" "budget_seconds" :integer :min 1)
    :budget-calls (section-value cfg "experience" "budget_calls" :integer :min 0)
    :budget-tokens (section-value cfg "experience" "budget_tokens" :integer :min 1)})

(define-cell experience
  :section ["experience"]
  :hook ['tool-call "experience" fence-hook]
  :hook ['turn-budget "experience" budget-hook]
  :hook ['name-session "experience" naming-hook]
  :help [:experience "a fork reflects on each turn that ran a tool; an [experience] recap row is your own note, never the operator's words" primer]
  :verb ["experience/sight" sight "(experience/sight \"kind\" \"name\" :quote \"...\"): one sighting about the turn reflected on."]
  :verb ["experience/sightings" sightings "(experience/sightings :name n :limit n): the sightings, newest first."]
  :verb ["experience/attention" attention "(experience/attention): post this reflection's recap to the operator."]
  :verb ["experience/reflect" reflect "(experience/reflect :session s :turn t): reflect on a turn now."]
  :command ["experience" run-slash "Experience across sessions: the sightings, and a reflection now"
            :args (verbs/choices-usage choices)]
  :start (fn [cfg]
           (def s (read-settings cfg))
           (table/clear settings)
           (merge-into settings s)
           (each k [:children :recorded :announced] (put state k @{}))
           (each k [:reflections :pending] (put state k @[]))
           (def ch (ev/chan 1))
           (put state :chan ch)
           (def unlisten (on-fact observe))
           (def run @{:going true})
           (ev/go (fn []
                    (while (run :going)
                      (try (tick) ([e] (eprint "experience: " e)))
                      (try (ev/with-deadline 60 (ev/take ch)) ([_] nil)))))
           (fn []
             (unlisten)
             (put run :going false)
             (put state :chan nil)
             (table/clear settings)
             (each k [:children :recorded :announced] (put state k @{}))
             (each k [:reflections :pending] (put state k @[]))
             (when (zero? (ev/count ch)) (ev/give ch :stop)))))
