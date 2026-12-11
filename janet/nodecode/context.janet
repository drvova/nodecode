# context.janet -- what the model sees: the system prompt, the instruction
# files, and the conversation rebuilt from the log.
#
# SPDX-License-Identifier: MIT
#
# The log is the source of truth; the context is a view of it.  Old turns
# leave the window whole -- never rewritten into a summary -- by a
# context.evicted fact naming them; (recall-entry N) reads any fact back
# word for word.

(import ./util)
(import ./json)
(import ./store)
(import ./paths)
(import ./config)
(import ./registry)
(import ./layer)
(import ./checkpoint)

(def project-files ["AGENTS.md" "CLAUDE.md" ".cursorrules"])

(defn instruction-files
  "Project instruction files from the farthest folder above CWD to CWD itself."
  [cwd]
  (def found @[])
  (var dir (util/resolve-path cwd))
  (var steps 0)
  (while (and dir (< steps 64))
    (var taken false)
    (each name project-files
      (unless taken
        (def p (util/path-join dir name))
        (when (util/file? p) (set taken true)
          (def text (util/slurp-or p ""))
          (unless (util/blank? text) (array/insert found 0 [p text])))))
    (def parent (util/dirname dir))
    (set dir (if (= parent dir) nil parent))
    (++ steps))
  # The home's own AGENTS.md is the operator's rules, read once elsewhere.
  (filter |(not= (util/path-join (paths/home) "AGENTS.md") ($ 0)) found))

(def base-prompt
  ``You are Nodecode, a living agent: one long-running Janet process that rewrites itself.

You have one tool, `eval`. It evaluates Janet forms inside the running organism and returns one `=>` line per form. Everything is a form in an eval call: a shell command is (sh "cmd"), a file edit is (edit path old new), a new capability is a (defn ...).

What you define at top level -- defn, def, var, defmacro, define-hook -- goes live at once, in every attached client, and is kept in your layer: one file per definition, committed with git, loaded at every start. Redefining a shipped function replaces it through its binding, so code already running calls the new one. A redefinition of a function that is running right now is held until it returns once; if that first run fails the old one is restored.

Helpers inside eval: (sh cmd) (sh ["argv" ...]) (edit path old new) (write-file path text) (read-file path) (look image-path) ($ "name") for the call's `strings`, (help), (recall-entry N), (fork "task" ...), (define-memory name "one sentence" :type :feedback "detail"), (define-skill name "one sentence" "procedure"), (index "text"), (cells), (generations), (held-definitions), (revert 'name), (forget name), (define-tool name description schema fn), (notice text).

Use `strings` for text with quotes, backslashes or newlines. A form that runs past yield_time_ms continues in the background; you are told when it exits. Keep forms short and the work visible. Write in plain words to the operator.``)

(registry/defl system-prompt
  "The base prompt: ~/.nodecode/SYSTEM.md while it is there and not blank, else the shipped one."
  []
  (def text (util/slurp-or (paths/home "SYSTEM.md")))
  (if (util/blank? text) base-prompt text))

(def harness-lines
  "Topic -> one line a running cell puts in every session's harness: what it
  offers and where (help :topic) explains it."
  @{})

(registry/defl compose-system
  "The whole system message for SESSION (a session table)."
  [session &opt extra]
  (def cwd (or (get session "cwd") (os/cwd)))
  # A guest sees none of the operator's kept memories, skills or home.
  (def guest (= "guest" (get session "kind")))
  (def knowledge (if guest [] (layer/knowledge)))
  (string (system-prompt)
          "\n\n<harness>\nSession folder: " cwd
          "\nSession: " (get session :id)
          "\nToday: " (string/slice (util/iso-time) 0 10)
          (if guest "\nThis is a guest session: eval runs in an isolated worker and nothing is kept." (string "\nHome: " (paths/home)))
          (if (empty? knowledge) ""
            (string "\n\nindex (kept memories and skills; (help 'name) reads one):\n"
                    (string/join (map |(string "- " ($ :name) " [" ($ :kind) (if ($ :type) (string " " ($ :type)) "") "]: " ($ :summary)) knowledge) "\n")))
          (if (empty? harness-lines) ""
            (string "\n\ncells (each (help :topic) explains its own):\n"
                    (string/join (seq [[t line] :in (sort (pairs harness-lines))] (string "- (help " t ") " line)) "\n")))
          (or extra "")
          "\n</harness>"))

(defn preamble
  "The harness blocks that ride ahead of the first prompt: the operator's
  rules and the project's instruction files."
  [cwd]
  (def out @[])
  (def rules (util/slurp-or (paths/home "AGENTS.md")))
  (unless (util/blank? rules)
    (array/push out (string "<harness name=\"operator-rules\">\nFrom " (paths/home "AGENTS.md") ":\n" rules "\n</harness>")))
  (def files (instruction-files cwd))
  (unless (empty? files)
    (array/push out (string "<harness name=\"instructions\">\n"
                            (string/join (map (fn [[p t]] (string "From " p ":\n" t)) files) "\n\n")
                            "\n</harness>")))
  (string/join out "\n\n"))

# ------------------------------------------------------------ the replay

(defn- evicted-turns [events]
  (def out @{})
  (each e events
    (when (= "context.evicted" (e "type"))
      (each t (or (get-in e ["payload" "turns"]) []) (put out t (e "seq")))))
  out)

(defn turn-order [events]
  (distinct (seq [e :in events :when (and (e "turn_id") (= "turn.started" (e "type")))] (e "turn_id"))))

(defn messages
  "The conversation of SID as canonical messages."
  [st sid &opt opts]
  (def opts (or opts {}))
  # A fork sees its parent's conversation up to the fork point, then its
  # own; of the turn tree, only the head's chain (checkpoint.janet).
  (def all-events (checkpoint/composed-events st sid))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def evicted (evicted-turns all-events))
  (def msgs @[])
  (def stubbed @{})
  (def open-calls @{})
  (defn push [role blocks]
    (if (and (not (empty? msgs)) (= role ((last msgs) "role")) (not= role "assistant"))
      (array/concat ((last msgs) "content") blocks)
      (array/push msgs @{"role" role "content" (array ;blocks)})))
  (defn close-open-calls []
    (unless (empty? open-calls)
      (push "tool" (seq [[id name] :pairs open-calls]
                     @{"type" "tool_result" "id" id "name" name "text" "[no result: the turn ended before this call finished]" "is_error" true}))
      (table/clear open-calls)))
  (each e all-events
    (def t (e "turn_id"))
    (def p (e "payload"))
    (cond
      (and t (not (visible t))) nil
      (and t (evicted t))
      (unless (stubbed t)
        (put stubbed t true)
        (push "user" [@{"type" "text" "text" (string "[turn " t " left the context; (recall-entry " (e "seq") ") and later positions read it back]")}]))
      (case (e "type")
        "turn.input_committed" (do (close-open-calls) (push "user" (or (p "content") [])))
        "turn.assistant_message_completed"
        (let [blocks (or (p "blocks") [])]
          (close-open-calls)
          (array/push msgs @{"role" "assistant" "content" (array ;blocks)})
          (each b blocks (when (= "tool_call" (b "type")) (put open-calls (b "id") (b "name")))))
        "turn.tool_result"
        (do (put open-calls (p "call-id") nil)
          (push "tool" [@{"type" "tool_result" "id" (p "call-id") "name" (p "tool-name") "text" (p "result") "is_error" (p "failed")}]))
        nil)))
  (close-open-calls)
  msgs)

(defn estimate-tokens [x]
  (math/ceil (/ (length (json/encode x)) 4)))

(defn window [] (or (config/get-in ["context" "window"]) 200000))

(registry/defl evict-for-budget
  "Turns of SID to evict so the context fits the window: oldest first,
  never the running one. Returns the turn ids."
  [st sid running-turn budget]
  (def events (store/session-events st sid))
  (def evicted (evicted-turns events))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def order (filter |(and (not= $ running-turn) (not (evicted $)) (visible $)) (turn-order events)))
  (def sizes @{})
  (each e events
    (when-let [t (e "turn_id")]
      (when (visible t)
        (put sizes t (+ (or (sizes t) 0) (estimate-tokens (e "payload")))))))
  (var total (sum (map |(or (sizes $) 0) (keys sizes))))
  (def out @[])
  (each t order
    (when (> total budget)
      (array/push out t)
      (-= total (or (sizes t) 0))))
  out)

(defn recall-entry
  "The fact at log position N, whole."
  [st n]
  (def e (store/event st n))
  (unless e (error (string "no fact at position " n)))
  (def p (e "payload"))
  (case (e "type")
    "turn.input_committed" (string/join (seq [b :in (p "content") :when (b "text")] (b "text")) "\n")
    "turn.assistant_message_completed" (string/join (seq [b :in (or (p "blocks") [])]
                                                      (case (b "type")
                                                        "text" (b "text")
                                                        "tool_call" (string "[eval]\n" (get-in b ["input" "form"] (json/encode (b "input"))))
                                                        "")) "\n")
    "turn.tool_result" (p "result")
    (json/encode e 2)))
