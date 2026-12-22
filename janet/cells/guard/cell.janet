# guard -- rule data and one hook on the tool point.
#
# SPDX-License-Identifier: MIT
# Derived from nodecode-guard in the Nodecode cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-guard, MIT).
#
# A pre-tool-call guard: the engine is the text rules (textrules.janet), the
# interception is one hook on the tool point (turn/tool-call), and the
# durable denial record is the ordinary turn.tool_result fact the refusal
# journals as, recorded failed.
#
# NOT a security boundary: eval has full host authority, and containment is
# eval isolation (a capability-dropped worker) -- this is a speed bump.
#
# WHAT THE RULES READ.  The organism works through one tool, eval: its form
# carries file-edit payloads, comments and test strings beside the commands
# it runs.  A call is READ, not grepped: the spawn calls -- (sh ...),
# (os/execute ...), (os/spawn ...), (os/shell ...) -- are found in the form,
# each one's command is taken from its literal arguments (a string, a
# ($ "name") the strings object resolves, or a tuple or array of strings),
# and only that text meets the shell rules.  A command the form cannot show
# -- built from a variable, or the spawner passed as a function -- falls back
# to the whole call, read loosely.
#
# A shell command is cut into the commands it runs (an unquoted ; & | or
# newline separates them) and each command starts a line, so a rule reads a
# command's own words and never its arguments': `rg -n sudo src' passes,
# `cd x && sudo ls' does not.
#
# ASK.  With `ask' on, a matched call is not refused outright: the person at
# a surface that answers questions is asked Allow once or Deny
# (ask-operator, questions.janet), and the call runs only on Allow once.
# Nobody there to ask, Deny, or no answer within `ask_seconds' is the
# refusal as before, saying which it was.
#
#   "guard": {"deny":  [{"id": "...", "pattern": "...", "reason": "...", "gated": false}],
#             "allow": ["..."], "ask": false, "ask_seconds": 120}
# `gated' means the rule reads the commands the call runs (the built-in
# family's reading); an ungated rule reads the whole call.  `allow' exempts
# only the region it matches.

# --- what a call runs ---------------------------------------------------------

(def spawn-operators
  "The heads whose argument is a command the call runs."
  ["sh" "os/execute" "os/spawn" "os/shell"])

(defn operator-name
  "X's symbol name, lowercased, or nil."
  [x]
  (when (symbol? x) (string/ascii-lower (string x))))

(defn spawn-operator? [x]
  (def name (operator-name x))
  (and name (or (index-of name spawn-operators) (string/has-suffix? "/sh" name))))

(defn dollar-name
  "The strings-object name a ($ \"name\") form reads, or nil."
  [x]
  (and (tuple? x) (= (tuple/type x) :parens) (= "$" (operator-name (get x 0)))
       (string? (get x 1)) (get x 1)))

(defn literal-command
  "The text X alone names as a command, or nil when X hides it."
  [x strings]
  (cond
    (string? x) x
    (dollar-name x) (and strings (get strings (dollar-name x)))
    (or (and (tuple? x) (= :brackets (tuple/type x))) (array? x)
        (and (tuple? x) (index-of (operator-name (get x 0)) ["tuple" "array" "quote"])))
    # ["rm" "-rf" "/"] is argv: what separates a command from its flag there
    # is a quote, not whitespace.
    (let [items (cond (or (array? x) (= :brackets (tuple/type x))) x
                      (= "quote" (operator-name (get x 0))) (get x 1)
                      (slice x 1))]
      (when (and (indexed? items) (not (empty? items))
                 (all |(or (string? $) (dollar-name $)) items))
        (string/join (map |(if (string? $) $ (or (and strings (get strings (dollar-name $))) (dollar-name $)))
                          items) " ")))
    nil))

(defn spawn-call-command
  "CALL's command text, or nil when one of its arguments hides it."
  [call strings]
  (def parts @[])
  (var hidden false)
  (var i 1)
  (while (< i (length call))
    (def x (call i))
    (if (keyword? x)
      (+= i 2) # a keyword and its value are settings
      (do (if-let [t (literal-command x strings)] (array/push parts t) (set hidden true))
        (++ i))))
  (when (and (not hidden) (not (empty? parts)))
    (string/join parts " ")))

(defn read-forms
  "TEXT's forms, or nil when it will not read."
  [text]
  (try (parse-all text) ([_] nil)))

(defn call-commands
  "The commands FORM-TEXT runs, and how to read them: [TEXT MODE], MODE
  :command when the form shows them, :loose when one is hidden behind a
  variable or a function, [nil nil] when the form runs nothing."
  [form-text strings]
  (def commands @[])
  (var hidden false)
  (var saw false)
  (defn walk [x]
    (cond
      (and (tuple? x) (= :parens (tuple/type x)) (not (empty? x)) (spawn-operator? (x 0)))
      (do (set saw true)
        (if-let [c (spawn-call-command x strings)] (array/push commands c) (set hidden true))
        (each y (slice x 1) (walk y)))
      (indexed? x) (each y x (walk y))
      (dictionary? x) (eachp [k v] x (walk k) (walk v))
      # The spawner passed as a function: its command is hidden.
      (spawn-operator? x) (do (set saw true) (set hidden true))))
  (when (string? form-text)
    (each f (or (read-forms form-text) []) (walk f)))
  (cond (and saw (not hidden)) [(string/join commands "\n") :command]
        saw [form-text :loose]
        [nil nil]))

(def- quote-chars "\"'")
(def- command-breaks ";|&")
(def- token-breaks " \t\n\r\"'()[]{};|&,")

(defn command-lines
  "TEXT's commands, one per line and trimmed: an unquoted ; & | or newline
  starts the next one, and a quoted one is part of the word it sits in."
  [text]
  (def lines @[])
  (def n (length text))
  (var start 0)
  (var i 0)
  (var q nil)
  (while (< i n)
    (def c (text i))
    (cond
      (= c (chr "\\")) (+= i 2)
      q (do (when (= c q) (set q nil)) (++ i))
      (string/find (string/from-bytes c) quote-chars) (do (set q c) (++ i))
      (or (string/find (string/from-bytes c) command-breaks) (= c 10))
      (do (array/push lines (string/slice text start i)) (set start (inc i)) (++ i))
      (++ i)))
  (array/push lines (string/slice text (min start n)))
  (string/join (filter |(not= "" $) (map |(string/trim $ " \t\r") lines)) "\n"))

(defn loose-lines
  "TEXT tokenized broadly, every token on its own line: the reading a call
  gets when its command is hidden."
  [text]
  (string/join (map |(if (string/find (string/from-bytes $) token-breaks) "\n" (string/from-bytes $))
                    (string text))))

(defn printed-forms
  "TEXT's forms printed back with their comments gone, or TEXT itself when it
  will not read."
  [text]
  (if-let [forms (read-forms text)]
    (try (string/join (map |(string/format "%j" $) forms) " ") ([_] text))
    text))

(defn carried-strings
  "Every value STRINGS carries, space separated, or the empty string."
  [strings]
  (if (dictionary? strings) (string/join (map |(string " " $) (values strings))) ""))

(defn whole-call-text
  "FORM-TEXT with its comments gone, plus every string the call carries: what
  an ungated rule reads."
  [form-text strings]
  (string (printed-forms form-text) (carried-strings strings)))

# --- the rule family -----------------------------------------------------------
# Every pattern starts at a command's first word: (?<![^\n]) is "the start
# of the text or a line", so an argument that happens to spell a dangerous
# word is never at a position a rule looks at.  A known wrapper is stepped
# over (env sudo rm), and so is a leading assignment.

(def command-start ``(?<![^\n])``)
(def wrapper-prefix
  ``(?:(?:sudo|doas|env|nohup|exec|command|nice|time)\s+|timeout\s+\S+\s+|\w+=\S+\s+)*``)
(def device ``(?:sd|nvme|disk|mmcblk|vd|xvd|hd)\w*``)
# A critical path is what Claude Code refuses to remove in any mode: the
# filesystem root, a top-level folder, home, and the directory a session
# runs in or its parents -- never the scratch folder beside it.
(def critical-target
  (string ``(?:\$\{?HOME\}?/?\*?|~/?\*?|/(?:\*|\.\.?)?|``
          ``/(?:home|root|usr|etc|var|opt|srv|boot|data|tmp|lib|bin|sbin)(?:/\*|/\.\.?)?|``
          ``/home/[\w.@%-]+/?|\.\.?(?:/\.\.?)*(?:/\*)?|\*/?)``))
(def git-options ``(?:\s+-[\w-]+(?:=\S+|\s+\S+)?)*``)

(defn anchored
  "BODY as a rule that reads a command's first word."
  [body]
  (string command-start wrapper-prefix body))

(defn git-command
  "BODY as a rule about a command of git's, its own options stepped over."
  [body]
  (anchored (string ``git\b`` git-options ``\s+`` body)))

(def shell-rules
  "The built-in family, read against the commands a call runs."
  [{:id "rm-critical"
    :reason "deletion of a critical path (the root, a top-level folder, home, or a parent directory)"
    :pattern (anchored (string ``(?:sudo\s+|doas\s+)?(?:rm|rmdir)\b(?:\s+-[\w-]+)*\s+(?:`` critical-target ``)(?=\s|$)``))}
   {:id "privilege" :reason "privilege escalation" :pattern (anchored ``(?:sudo|doas)\b``)}
   {:id "world-writable" :reason "world-writable permissions" :pattern (anchored ``(?:chmod|chown)\b[^\n]*\b777\b``)}
   {:id "mkfs" :reason "filesystem creation" :pattern (anchored ``mkfs(?:\.[\w-]+)?\b``)}
   {:id "dd-to-device" :reason "dd onto a device node" :pattern (anchored (string ``dd\b[^\n]*\bof=/dev/`` device))}
   {:id "redirect-device" :reason "redirect onto a device node" :pattern (string ``>\s*/dev/`` device)}
   {:id "curl-pipe-shell" :reason "download piped straight into a shell"
    :pattern (anchored (string ``(?:curl|wget)\b[^\n]*\n\s*``
                               ``(?:(?:sudo|doas|env|nohup|exec|command|nice|time)\s+)*``
                               ``(?:ba|z)?sh\b``))}
   {:id "host-power" :reason "host power state"
    :pattern (anchored ``(?:shutdown|reboot|halt|poweroff)\b|systemctl\s+(?:poweroff|reboot|halt|shutdown)\b``)}
   {:id "git-reset-hard" :reason "discards uncommitted work"
    :pattern (git-command ``reset\s+--?(?:[\w-]+\s+)*(?:hard|keep)\b``)}
   {:id "git-clean" :reason "discards untracked files" :pattern (git-command ``clean\s+-[\w-]*f[\w-]*\b``)}
   {:id "git-push-force" :reason "force push"
    :pattern (git-command ``push\b[^\n]*(?:--force\b|--force-with-lease\b|\s-f\b|\s+\+\S)``)}
   {:id "git-discard" :reason "discards working-tree changes"
    :pattern (git-command ``(?:checkout|restore)\b(?:\s+--)?\s+\.(?=\s|$)``)}])

(def fork-bomb-rule
  "Read against the whole call: its own separators are what it is made of."
  {:id "fork-bomb" :reason "fork bomb" :pattern ``:\(\)\s*\{.*\|.*&.*\}\s*;\s*:``})

# --- the settings ----------------------------------------------------------------
# The compiled engines are settings: one compile per start, and the hook
# reads them off the running cell rather than closing over them.

(var settings @{})

(defn setting [k] (settings k))

(defn- config-string [entry key]
  (def v (get entry key))
  (when (and (not (nil? v)) (not (string? v)))
    (error (string "guard.deny entry's " key " is " (string/format "%j" v) "; a string is wanted")))
  v)

(defn compile-rules
  "The two rule sets the hook consults: :spawn reads the commands a call
  runs, :anywhere reads the whole call. `deny' entries join the set their
  `gated' names."
  [cfg]
  (def gated @[])
  (def ungated @[])
  (def allow (or (get cfg "allow") []))
  (unless (indexed? allow) (error "guard.allow is a list of patterns"))
  (each entry (or (get cfg "deny") [])
    (when (dictionary? entry)
      (def spec {:id (config-string entry "id") :pattern (config-string entry "pattern")
                 :reason (config-string entry "reason")})
      (array/push (if (= true (get entry "gated")) gated ungated) spec)))
  @{:spawn (compile-text-rules :rules [;shell-rules ;gated] :allow allow)
    :anywhere (compile-text-rules :rules [fork-bomb-rule ;ungated] :allow allow)
    :allow allow
    :ask (= true (get cfg "ask"))
    :ask-seconds (let [s (get cfg "ask_seconds")] (if (int? s) s 120))})

# --- the hook ---------------------------------------------------------------------

(def allow-once "Allow once")
(def deny "Deny")

(defn spawn-refusal
  "The refusal the commands a call runs earn, or nil."
  [form-text strings]
  (def [text mode] (call-commands form-text strings))
  (when text
    (text-rules-refusal (setting :spawn) (if (= mode :command) (command-lines text) (loose-lines text)))))

(defn call-shown
  "What the question shows of a call, whole: Allow once runs all of it.  A
  call that only runs one command shows that command; any other shows its
  form as written, then each of the strings it carries."
  [form-text strings]
  (def forms (or (read-forms form-text) []))
  (def call (first forms))
  (or (and (= 1 (length forms)) (tuple? call) (spawn-operator? (get call 0))
           # A setting beside the command (:dir) is part of the call too.
           (not (find keyword? call))
           (spawn-call-command call strings))
      (string/join [form-text
                    ;(seq [[name text] :pairs (if (dictionary? strings) strings {})]
                       (string "\n($ \"" name "\"):\n" text))]
                   "\n")))

(defn ask-before-run
  "With `ask' on, ask whether the call REFUSAL matched may run once, on the
  question board of the call's session SESSION-ID: the hook runs outside
  the eval, so no context names it.
  => [answer why]: why :off, :nobody, :timeout or :answered."
  [refusal form-text strings session-id]
  (if (not (setting :ask))
    [nil :off]
    # The rule and its reason; the command itself is the detail beneath.
    (ask-operator (string "The guard stopped a call: "
                          (string/slice refusal 0 (or (string/find " matched \"" refusal) (length refusal))))
                  :detail (call-shown form-text strings)
                  :choices [allow-once deny]
                  :session-id session-id
                  :seconds (max 5 (or (setting :ask-seconds) 120)))))

(defn refusal-text
  "The model's words for a call that did not run."
  [refusal answer why]
  (cond
    (= answer deny)
    (string "ERROR: refused by nodecode-guard: " refusal "; the operator was asked and chose Deny; the call did not run -- do not retry it or work around it: ask them what they want instead")
    (= why :timeout)
    (string "ERROR: refused by nodecode-guard: " refusal "; the operator was asked and did not answer in time; the call did not run -- give the operator the command to run themselves")
    # The command is theirs to run.
    (string "ERROR: refused by nodecode-guard: " refusal "; the call did not run -- give the operator the command to run themselves")))

(defn refuse-or-run
  "The tool point: a matched rule answers a refusal, the call's failure, and
  NEXT never runs."
  [next op]
  (def arguments (op :arguments))
  (def form (and (dictionary? arguments) (get arguments "form")))
  (def strings (and (dictionary? arguments) (get arguments "strings")))
  (def text (if (string? form) form (string/format "%j" form)))
  (def refusal (or (spawn-refusal text strings)
                   (text-rules-refusal (setting :anywhere) (whole-call-text text strings))))
  (if refusal
    (let [[answer why] (ask-before-run refusal text strings (op :session-id))]
      (if (= answer allow-once)
        (next op)
        [(refusal-text refusal answer why) true]))
    (next op)))

(define-cell guard
  :section ["guard"]
  :hook ['tool-call "guard" refuse-or-run]
  :start (fn [cfg]
           (set settings (compile-rules cfg))
           (fn [] (set settings @{}))))
