# channel-setup.janet -- /gateway setup: a channel set up step by step,
# over the organism's own control surface. Any UI drives it.
#
# SPDX-License-Identifier: MIT
#
# Ported from src/tui/channel-setup.lisp, its full-screen sheet left out:
# what is here is the sheet's state and its steps, transport-agnostic, and a
# line-mode driver the shell (/gateway setup [CHANNEL]) and the CLI
# (nodecode gateway setup [CHANNEL]) run. Every step is a call on the
# control surface the channel kit serves -- the same calls the upstream web
# page and /settings make: the channel's cell switched on (POST
# /api/gateway/cells), the pasted token kept in the section's 0600 file
# (POST /api/gateway/config {secret}) and checked against the platform
# (/config/probe), a wait while the platform has nothing to pick from (a
# bot in no chat yet), each field picked from what the token sees
# (/config/probe {field}) and written (/config {path, value}), the channels
# started again (/api/channels?op=restart). A finished step stands as one
# line; only the open one is shown whole. This module reads and writes no
# file itself; every refusal is the organism's, in its words.
#
# A setup is a table: :step (:loading :channel :token :check :wait :pick
# :input :start :done :launch-failed), :channel, :cells [[id row] ...], :done [[text ok]
# ...], :section, :path, :fields, :field, :choices [[id label] ...],
# :defaults, :picked, :check (lines), :summary, :wait, :round, :said
# [text tone], :secret-at (which of the section's secrets the :token step
# asks), :failure (why the channel did not connect). CALL, (fn [method path body]) => the decoded answer, raises
# a refusal's text.

(import ./util)
(import ./term/terminal)
(import ./verbs)

(def poll-seconds
  "How long a setup waits between asks while the platform has nothing to
  pick from yet."
  3)

(def cell-prefix "The prefix of a channel adapter cell's name." "channel-")
(def kit-cell "The kit's own cell, which is no channel." "channel-kit")
(def offered
  "The chat channels a person is offered, in the order every list shows
  them, each [id what it is]: /gateway's menu, the setup's own picker, the
  bare `/gateway telegram`. A channel cell not named here follows them."
  [["telegram" "a bot that answers you in Telegram"]
   ["slack" "an app that answers you in Slack"]
   ["discord" "a bot that answers you in Discord"]])

# ------------------------------------------------------------ the choices

(defn choice-name
  "What a choice's TEXT, its label, calls it: the label up to its first two
  spaces -- the `#general' of `#general  Home'."
  [text]
  (def text (string text))
  (string/slice text 0 (or (string/find "  " text) (length text))))

(defn- bare-name [name] (string/triml (string/trim (string name) " \t") "#@"))

(defn named
  "The id of the first of CHOICES ([id label] ...) whose name is TEXT, case
  aside and a leading # or @ optional on either side, or nil."
  [text choices]
  (def wanted (string/ascii-lower (bare-name text)))
  (unless (empty? wanted)
    (get (find |(= wanted (string/ascii-lower (bare-name (choice-name ($ 1))))) choices) 0)))

(defn picks
  "The ids REPLY names, each once, in its order: `all' (or *) every one of
  CHOICES; else each comma-separated entry a choice's name, or words each a
  1-based number into CHOICES, a range of them (2-5), a name, or an id as
  typed."
  [reply choices]
  (defn number-in [text]
    (when (and (not (empty? text)) (all |(<= 48 $ 57) text))
      (def n (scan-number text))
      (when (<= 1 n (length choices)) n)))
  (if (index-of (string/ascii-lower (string/trim reply " \t")) ["all" "*"])
    (map first choices)
    (let [out @[]]
      (defn add [id] (unless (index-of id out) (array/push out id)))
      (each entry (string/split "," reply)
        (if-let [id (named entry choices)]
          (add id)
          (each word (util/words (string/replace-all "\t" " " entry))
            (def dash (when (> (length word) 1) (string/find "-" word 1)))
            (def from (and dash (number-in (string/slice word 0 dash))))
            (def to (and dash (number-in (string/slice word (inc dash)))))
            (def n (number-in word))
            (cond (and from to (<= from to)) (each c (slice choices (dec from) to) (add (c 0)))
                  n (add ((choices (dec n)) 0))
                  (add (or (named word choices) word))))))
      out)))

(defn names
  "IDS as their names among CHOICES, the first SHOWN (3) of them and how
  many more, `all N: ' first when they are every one of more than SHOWN."
  [ids choices &opt shown]
  (def shown (or shown 3))
  (def ns (map (fn [id] (if-let [c (find |(= id ($ 0)) choices)] (choice-name (c 1)) id)) ids))
  (string (if (and (> (length ids) shown) (= (length ids) (length choices))) (string "all " (length ids) ": ") "")
          (string/join (slice ns 0 (min shown (length ns))) ", ")
          (if (> (length ns) shown) (string ", +" (- (length ns) shown) " more") "")))

(defn toggle-pick
  "PICKED with the CURSOR row of the checklist over CHOICES flipped: the all
  row (0) ticks every one, or none when every one is ticked."
  [choices picked cursor]
  (if (zero? cursor)
    (if (all |(index-of ($ 0) picked) choices) @[] (map first choices))
    (let [id ((choices (dec cursor)) 0)]
      (if (index-of id picked) (filter |(not= id $) picked) @[;picked id]))))

(defn display-label
  "A channel's or a field's name as a person reads it."
  [name]
  (def name (string name))
  (cond
    (string/has-suffix? "_env" name) (string (display-label (string/slice name 0 -5)) " variable")
    (string/has-suffix? "_file" name) (string (display-label (string/slice name 0 -6)) " file")
    (empty? name) name
    (let [s (string/replace-all "_" " " (string/replace-all "-" " " name))]
      (util/capitalized s))))

(defn channel-id
  "The channel NAMED names: slack for slack, channel-slack or nodecode-channel-slack."
  [named]
  (var w (string/ascii-lower (string named)))
  (each prefix ["nodecode-" "channel-"]
    (when (string/has-prefix? prefix w) (set w (string/slice w (length prefix)))))
  w)

# ------------------------------------------------------------ the setup

(defn new-setup
  "A setup over CALL, (fn [method path body]) => the decoded answer; CHANNEL
  the one named, or nil to ask which."
  [call &opt channel]
  @{:step :loading :channel (and channel (channel-id channel)) :cells @[] :call call
    :done @[] :section nil :path nil :fields @[] :field nil :choices @[] :defaults @[]
    :picked @[] :check @[] :summary nil :wait nil :round 0 :said nil})

(defn- say [setup text &opt tone] (put setup :said [text (or tone :danger)]))

(defn- fold
  "Fold the open step into one line: TEXT, a check before it when OK."
  [setup text &opt ok]
  (array/push (setup :done) [text (if (nil? ok) true ok)])
  (put setup :said nil))

(defn- ask
  "Run THUNK; THEN with what it answered. A refusal is said under the step
  instead, in the organism's words."
  [setup thunk then]
  (def [ok v] (try [true (thunk)] ([e] [false e])))
  (if ok (then v) (say setup (if (string? v) v (string v)))))

(defn channel-label [setup] (if (setup :channel) (display-label (setup :channel)) "a channel"))

(defn- call
  "METHOD PATH BODY asked of the organism; :doing is [what that is, in
  words, since when], for a UI to show while it waits."
  [setup method path &opt body]
  (put setup :doing
       [(case path
          "/api/gateway/cells" (cond (nil? body) "Reading the channels…"
                                     (string "Turning " (if (body "on") "on " "off ") (channel-label setup) "…"))
          "/api/gateway/config" (if body "Saving…" "Reading the settings…")
          "/api/gateway/config/probe" (if (body "field") (string "Asking " (channel-label setup) "…") "Checking the token…")
          "/api/channels" (string "Waiting for " (channel-label setup) " to connect…")
          "Starting the channels…")
        (os/clock :monotonic)])
  ((setup :call) method path body))

(defn- save
  "Write BODY to the config, then THEN; :unsaved says it was refused, and
  what was typed is kept nowhere."
  [setup body then]
  (put setup :unsaved true)
  (ask setup (fn [] (call setup "POST" "/api/gateway/config" body))
       (fn [_] (put setup :unsaved nil) (then))))

(defn- field-label [field] (string/replace-all "_" " " (field "name")))

(defn- on-cells
  "The cells on now, by name: a set.  Raises when they cannot be read."
  [setup]
  (tabseq [row :in (or (get (call setup "GET" "/api/gateway/cells") "cells") []) :when (row "on")] (row "name") true))

(defn- brought-on
  "The cells on now that were not BEFORE SETUP switched its channel's on:
  that cell, then the ones that came on with it (the kit it requires)."
  [setup before]
  (def cell (string cell-prefix (setup :channel)))
  (def new (filter |(not (before $)) (sort (keys (on-cells setup)))))
  [;(filter |(= cell $) new) ;(filter |(not= cell $) new)])

(var- read-section nil)
(var- fields nil)
(var- check nil)
(var- install nil)

(defn start
  "Read the channel cells on offer, then set up the one named, or ask which."
  [setup]
  (ask setup (fn [] (call setup "GET" "/api/gateway/cells"))
       (fn [answer]
         (put setup :cells
              (seq [row :in (or (get answer "cells") [])
                    :let [name (row "name")]
                    :when (and (string? name) (string/has-prefix? cell-prefix name) (not= name kit-cell))]
                [(string/slice name (length cell-prefix)) row]))
         (sort-by |(or (find-index (fn [[id _]] (= id ($ 0))) offered) (length offered)) (setup :cells))
         # The channel named in any case, or begun (`tel'), as every
         # command's choice is read.
         (def [named near] (verbs/resolve-choice (setup :channel) (map first (setup :cells))))
         (cond
           (empty? (setup :cells))
           (do (put setup :step :done) (say setup "No channel adapter is on offer here."))
           named
           (do (put setup :channel named) (install setup))
           (do (when (setup :channel)
                 # Kept, with its near names, for a UI that refuses the word
                 # where it was typed rather than asking.
                 (put setup :unknown [(setup :channel) near])
                 (say setup (verbs/no-such-text "channel" (setup :channel) "pick one" :near near) :system)
                 (put setup :channel nil))
             (put setup :step :channel))))))

(defn choose-channel
  "Set up the channel ID among the cells on offer."
  [setup id]
  (put setup :channel id)
  (put setup :said nil)
  (fold setup (string "channel: " id))
  (install setup))

(defn- read-config
  "THEN with what the config reads as.  One that does not parse saves
  nothing: said instead, before a cell is switched on or a token asked for."
  [setup then]
  (ask setup (fn [] (call setup "GET" "/api/gateway/config"))
       (fn [answer]
         (if-let [why (get answer "error")]
           (say setup (string "Nothing can be saved until this is mended: " why))
           (then answer)))))

(var- switch-cell-on nil)

(set install
  (fn [setup]
    (def row (get (find |(= (setup :channel) ($ 0)) (setup :cells)) 1))
    (put setup :step :loading)
    (if (get row "on") (read-section setup)
      (read-config setup (fn [_] (switch-cell-on setup))))))

(set switch-cell-on
  (fn [setup]
    (def cell (string cell-prefix (setup :channel)))
    (ask setup (fn []
                 # The cells on before, so the ones this switch brings on
                 # with it are known: leaving turns them off too.  Kept
                 # while the switch has no answer: it may still come.
                 (put setup :asked-over (on-cells setup))
                 (call setup "POST" "/api/gateway/cells" @{"name" cell "on" true}))
         (fn [answer]
           # On to read its settings, not yet to keep: leaving before
           # anything is saved turns it off again (abandon).
           (def brought (try (brought-on setup (setup :asked-over)) ([_] [])))
           (put setup :turned-on [cell ;(filter |(not= cell $) brought)])
           (put setup :asked-over nil)
           (fold setup (string cell " is on while you set it up; leaving before you save turns it off"))
           (read-section setup)))))

(defn may-be-on
  "What is said of a cell SETUP switched on when nobody could turn it off."
  [setup]
  (string (channel-label setup) " may be on: /cells shows it, and turns it off"))

(defn abandon
  "Leave SETUP: a channel cell it switched on, and the cells that came on
  with it (the kit), with the channel not yet complete, go off again -- the kit
  stays while another channel still needs it.  Returns the words to say,
  or nil; :still-on says a cell of its own could not be turned off."
  [setup]
  (when-let [before (and (not (setup :kept)) (setup :asked-over))]
    # The switch was never answered: whether it happened is asked now.
    (put setup :asked-over nil)
    (def [ok brought] (try [true (brought-on setup before)] ([_] [false])))
    (unless ok
      (put setup :still-on true)
      (break (may-be-on setup)))
    (unless (empty? brought) (put setup :turned-on brought)))
  # A cell on before the setup stays on; what was kept for an unfinished
  # channel is said, and where to finish it.
  (when (and (not (setup :kept)) (setup :wrote) (not (setup :turned-on)))
    (put setup :wrote nil)
    (def key (string "channels." (setup :channel)))
    (def section (try (find |(= key ($ "key")) (or (get (call setup "GET" "/api/gateway/config") "sections") []))
                   ([_] nil)))
    (unless (= "complete" (get section "needs"))
      (break (string (channel-label setup) " is not finished: what you entered is kept; /gateway setup "
                     (setup :channel) " finishes it"))))
  (when-let [cells (and (not (setup :kept)) (setup :turned-on))]
    (put setup :turned-on nil)
    (put setup :refused nil)
    (def off @[])
    (def stayed @[])
    (each cell cells
      (def needed (and (= cell kit-cell)
                       (some |(and (string/has-prefix? cell-prefix $) (not= $ kit-cell)) (keys (try (on-cells setup) ([_] {}))))))
      (def [ok _] (if needed [false nil]
                    (try [true (call setup "POST" "/api/gateway/cells" @{"name" cell "on" false})] ([e] [false e]))))
      (unless (or ok needed) (put setup :still-on true))
      (array/push (if ok off stayed) cell))
    # Something written but the channel not complete: what was typed is
    # kept for the next setup, and the channel goes off till then.  What
    # went off comes first, the channel by its name (Discord): a narrow
    # window's one status row cuts the sentence's end.
    (def tail (if (setup :wrote) "not finished, what you entered is kept" "nothing saved"))
    (defn named [cells] (string/join (map |(if (= $ (string cell-prefix (setup :channel))) (channel-label setup) $) cells) " and "))
    (break (cond
      (empty? stayed) (string (named off) " " (if (= 1 (length off)) "is" "are") " off again: " tail)
      (empty? off) (string (named stayed) (if (= 1 (length stayed)) " stays on: /cells turns it off; " " stay on: /cells turns them off; ") tail)
      (string (named off) " off again, " (named stayed) " stays on for the channels that use it: " tail))))
  # Its cell on before, nothing kept: a token the check refused is all
  # there was, and leaving says so once.
  (when-let [noun (and (not (setup :kept)) (not (setup :wrote)) (setup :refused))]
    (put setup :refused nil)
    (string (channel-label setup) ": nothing saved (the " noun " was refused)")))

(defn secrets
  "The secrets SECTION takes by reference, in its order, each {noun env
  file}: Slack's bot token and app token, Telegram's one token."
  [section]
  (or (get section "secrets") (if-let [s (get section "secret")] [s] [])))

(defn secret
  "The secret the :token step asks (the AT-th of the section's, when given),
  as [NOUN ENV FILE SET HINT], SET the member that names it now, HINT the
  prefix its doc names (xapp-), or nil."
  [setup &opt at]
  (when-let [s (get (secrets (setup :section)) (or at (setup :secret-at) 0))]
    (def env (s "env"))
    (def file (s "file"))
    (def fs (or (get (setup :section) "fields") []))
    (def words (get (find |(= file ($ "name")) fs) "doc" ""))
    [(or (s "noun") "secret") env file
     (get (find |(and (index-of ($ "name") [env file]) ($ "set")) fs) "name")
     (get (peg/match '(any (+ (* "(" (<- (* (some (range "az" "AZ" "09")) "-")) ")") 1)) words) 0)]))

(defn guide-steps
  "The steps SETUP's section says to take on the channel's side before its
  first secret is pasted (its guide, split at each ;): none past the first."
  [setup]
  (if (pos? (or (setup :secret-at) 0)) @[]
    (filter |(not (empty? $)) (map string/trim (string/split ";" (or (get (setup :section) "guide") ""))))))

(set read-section
  (fn [setup &opt then]
    (read-config setup
                 (fn [answer]
                   (def key (string "channels." (setup :channel)))
                   (def section (find |(= key ($ "key")) (or (get answer "sections") [])))
                   (if (nil? section)
                     (do (put setup :step :done)
                       (say setup (string cell-prefix (setup :channel) " declares no " key " section to set up.")))
                     (do (put setup :section section)
                       (put setup :path (section "path"))
                       (cond then (then setup)
                             (not (empty? (secrets section))) (do (put setup :secret-at 0) (put setup :step :token))
                             (fields setup))))))))

(var- after-secret nil)

(defn token
  "Keep TEXT, pasted, as the section's secret, then check it; nothing
  pasted keeps the one set."
  [setup text]
  (def text (string/trim (or text "")))
  (def [noun _ file has hint] (secret setup))
  # Another of the section's secrets, by the prefix its doc names (Slack's
  # app token pasted where the bot token goes).
  (def other (find |(and (get $ 4) (string/has-prefix? (get $ 4) text))
                   (seq [i :range [0 (length (secrets (setup :section)))] :when (not= i (or (setup :secret-at) 0))]
                     (secret setup i))))
  (def body @{"path" (setup :path) "secret" text})
  # The first secret is the section's own; a later one (Slack's app token)
  # is named by its file member.
  (when (pos? (or (setup :secret-at) 0)) (put body "field" file))
  (cond
    # A secret whose doc names its prefix is refused without it, before it
    # is kept: the platform's check waits for the rest.
    (and hint (not (empty? text)) (not (string/has-prefix? hint text)))
    (say setup (if other
                 (string "That looks like the " (other 0) " (" (other 4) "); the " noun " starts with " hint ".")
                 (string "That is not a " noun ": a " noun " starts with " hint "."))
         :system)
    (not (empty? text))
    (save setup body
         (fn []
           # A paste into a section the config did not have makes it: a
           # refused token then takes the section back with it.
           (unless (get (setup :section) "present") (put setup :created true))
           (put setup :refused nil)
           (put setup :wrote true)
           # Which of the section's secrets this walk pasted: one the check
           # then refuses is taken back (forget-refused).
           (put setup :pasted (put (or (setup :pasted) @{}) (or (setup :secret-at) 0) true))
           (read-section setup after-secret)))
    has (after-secret setup)
    (say setup (string "Paste the " (get (secret setup) 0) " first.") :system)))

(defn asked-fields
  "The fields of SECTION the setup asks for, in its order: the essential
  ones and the owner, every secret's own pair aside (each is pasted at the
  :token step)."
  [section]
  (def pair (mapcat |[($ "env") ($ "file")] (secrets section)))
  (filter |(and (not (index-of ($ "name") pair)) (or ($ "essential") (= "owner" ($ "name"))))
          (or (get section "fields") [])))

(defn- forget-refused
  "Take back the AT-th secret when this walk pasted it and the check refused
  it: a token the platform refused is not kept, its member and its file
  gone, so nothing reads the channel as set up with it.  The section goes
  too when this walk made it for that token and wrote nothing else to it:
  an empty section would read as a channel half set up.  Whether it went."
  [setup at]
  (when (get-in setup [:pasted at])
    (def file (get (get (secrets (setup :section)) at) "file"))
    (def whole (and (setup :created) (not (setup :wrote-field)) (deep= @[at] (keys (setup :pasted)))))
    # The member first: its removal takes the 0600 file with it.
    (def [ok _] (try [true (call setup "POST" "/api/gateway/config" @{"path" [;(setup :path) file] "remove" true})
                      (when whole (call setup "POST" "/api/gateway/config" @{"path" (setup :path) "remove" true}))]
                  ([e] [false e])))
    (when ok
      (when whole (put setup :created nil))
      (put setup :refused (get (get (secrets (setup :section)) at) "noun" "token"))
      (put (setup :pasted) at nil)
      (put setup :wrote (or (setup :wrote-field) (not (empty? (setup :pasted)))))
      # The token step asks again with no token said to be kept.
      (read-section setup (fn [_] nil))
      true)))

(set check
  (fn [setup]
    (if (not (get (setup :section) "check"))
      (do (fold setup (string (get (secret setup) 0) " kept"))
        (fields setup))
      (let [[ok answer] (try [true (call setup "POST" "/api/gateway/config/probe" @{"path" (setup :path)})] ([e] [false e]))
            unset (filter |(not ($ "set")) (asked-fields (setup :section)))]
        (cond
          ok (let [text (or (get answer "text") "")]
               (def nouns (map |(get $ "noun" "token") (secrets (setup :section))))
               (put setup :check (string/split "\n" text))
               # A probe that names a secret without "ok" refused it (a 401):
               # the step then offers only another paste, of that secret.
               (def refused (find-index (fn [noun] (find |(and (string/has-prefix? (string noun ": ") $)
                                                               (not (string/has-prefix? (string noun ": ok") $)))
                                                            (setup :check)))
                                        nouns))
               (put setup :check-failed (truthy? refused))
               (when refused
                 (put setup :secret-at refused)
                 # The line that said it was kept now says it was refused.
                 (def noun (get nouns refused))
                 (def dropped (forget-refused setup refused))
                 (def done (setup :done))
                 (for i 0 (length done)
                   (when (string/has-prefix? (string noun " kept") (get-in done [i 0]))
                     (put done i [(string noun " refused by the check" (if dropped ", not kept" "")) :refused]))))
               (put setup :summary (or (get answer "summary") (first (util/lines text))))
               (put setup :step :check))
          # The check needs what is still to be asked (Slack's app token):
          # on to those fields, the check left for when they are in.
          (not (empty? unset))
          (do (fold setup (string (get (secret setup) 0) " kept; checked once the rest is in") false)
            (fields setup))
          (say setup (if (string? answer) answer (string answer))))))))

(set after-secret
  (fn [setup]
    # Every secret the section takes is pasted in turn, each masked and kept
    # in its 0600 file; the check reads them once the last is in.
    (def at (or (setup :secret-at) 0))
    (if (< (inc at) (length (secrets (setup :section))))
      (do (fold setup (string (get (secret setup) 0) " kept"
                              (if (get (setup :section) "check") "; checked once the rest is in" "")))
        (put setup :secret-at (inc at))
        (put setup :step :token))
      (check setup))))

(defn another-token
  "Back to the token step, to paste another."
  [setup]
  (put setup :step :token))

(defn check-accepted
  "Go on with the token the check read."
  [setup]
  (if (setup :check-failed) (another-token setup)
    (do (fold setup (or (setup :summary) "token kept"))
      (fields setup))))



(var- next-field nil)

(set fields
  (fn [setup]
    (put setup :round (inc (setup :round)))
    (read-section setup (fn [setup]
                          (put setup :fields (array/slice (asked-fields (setup :section))))
                          (next-field setup)))))

(defn current
  "The ids FIELD names now, a list field's value; nil when it is unset."
  [field]
  (when (field "set")
    (def v (field "value"))
    (if (indexed? v) (array/slice v) (if (nil? v) @[] @[v]))))

(var- round-end nil)

(defn offer
  "Ask the platform what the open field may name. While it says to wait,
  the step is :wait, and the driver asks AGAIN after poll-seconds; once it
  offers choices, the checklist, ticked as the field stands or with its
  default."
  [setup &opt again]
  (def field (setup :field))
  (ask setup (fn [] (call setup "POST" "/api/gateway/config/probe" @{"path" (setup :path) "field" (field "name")}))
       (fn [answer]
         (def choices (seq [c :in (or (get answer "choices") [])] [(c "id") (c "label")]))
         (def wait (get answer "wait"))
         (if (and (empty? choices) wait)
           (do (put setup :wait wait) (put setup :step :wait))
           (do (when (= :wait (setup :step)) (fold setup (or (get answer "found") "there now")))
             (def defaults (array/slice (or (get answer "default") [])))
             (put setup :choices choices)
             (put setup :defaults defaults)
             (put setup :picked (or (current field) defaults))
             (put setup :step (if (empty? choices) :input :pick)))))))

(set next-field
  (fn [setup]
    (def fs (setup :fields))
    (def field (when (not (empty? fs)) (let [f (fs 0)] (array/remove fs 0) f)))
    (put setup :field field)
    (cond (nil? field) (round-end setup)
          (field "choices") (offer setup)
          (put setup :step :input))))

(defn- write [setup value summary]
  (def name ((setup :field) "name"))
  (save setup @{"path" [;(setup :path) name] "value" value}
       (fn [] (put setup :wrote true) (put setup :wrote-field true) (fold setup summary) (next-field setup))))

(defn keep-field
  "Leave the open field as it stands, folded into what it says."
  [setup]
  (def field (setup :field))
  (def now (and (field "set") (field "text")))
  (fold setup (string (field-label field) ": " (or now "none")) (truthy? now))
  (next-field setup))

(defn pick
  "Write the ticked ids -- PICKED, or the setup's own ticks -- to the open
  field, in the choices' order, the ids it named that the platform did not
  offer kept; nothing changed keeps it."
  [setup &opt picked]
  (when picked (put setup :picked picked))
  (def field (setup :field))
  (def offered (map first (setup :choices)))
  (def picked (setup :picked))
  (def ps @[;(filter |(index-of $ picked) offered) ;(filter |(not (index-of $ offered)) picked)])
  (def now (current field))
  (if (or (deep= ps (or now @[])) (and (empty? ps) (nil? now)))
    (keep-field setup)
    (write setup ps (string (field-label field) ": " (if (empty? ps) "none" (names ps (setup :choices)))))))

(defn typed
  "Write what was typed to the open field: ids, comma-separated, for a list."
  [setup text]
  (def text (string/trim (or text "") " \t"))
  (if (empty? text)
    (keep-field setup)
    (write setup (if (= "list" ((setup :field) "type")) (picks text []) text)
           (string (field-label (setup :field)) ": " text))))

(var- switch-on nil)

(set round-end
  (fn [setup]
    (read-section setup
                  (fn [setup]
                    (def needs ((setup :section) "needs"))
                    (cond (= needs "complete") (do (put setup :kept true) (switch-on setup))
                          (< (setup :round) 3)
                          (do (fold setup (string (channel-label setup) " still needs " needs) false)
                            (fields setup))
                          (do (fold setup (string (channel-label setup) " is not started: " needs) false)
                            (put setup :step :done)))))))

(defn lane
  "The channel's row of GET /api/channels once it is running and connected,
  or has settled anywhere else, after at most SECONDS (30)."
  [setup &opt seconds]
  (def deadline (+ (os/clock) (or seconds 30)))
  (prompt :found
    (forever
      (def answer (call setup "GET" "/api/channels"))
      (def row (find |(= (setup :channel) ($ "id")) (or (get answer "channels") [])))
      (def state (and row (row "state")))
      (when (or (and (= state "running") (row "connected"))
                (index-of state ["refused" "failed" "unconfigured" "stopped" "done" "degraded"])
                (>= (os/clock) deadline))
        (return :found row))
      (ev/sleep 0.5))))

(defn- launch [setup]
  (put setup :step :start)
  (ask setup (fn [] (call setup "POST" "/api/channels?op=restart") (lane setup))
       (fn [row]
         (def state (and row (row "state")))
         (def detail (and row (or (row "detail") (row "last_rejection"))))
         (if (and (= state "running") (row "connected"))
           (do (fold setup (string (setup :channel) " is connected" (if detail (string ": " detail) "")))
             (put setup :step :done))
           # Not connected is no end: the step says why, and offers to go
           # back to the token and the fields.
           (do (put setup :failure (string (or state "no lane") (if detail (string " - " detail) "")))
             (put setup :step :launch-failed))))))

(defn fix-it
  "Back from a launch that did not connect to the secrets and the fields,
  each as it stands, to put right what the channel refused."
  [setup]
  (put setup :failure nil)
  (put setup :round 0)
  (read-section setup))

(set switch-on
  (fn [setup]
    # A section that says "enabled": false -- the veto an import leaves on a
    # bot that was off or held in its home -- is switched on first: setting
    # the channel up is asking for it.
    (if (not= false ((setup :section) "enabled"))
      (launch setup)
      (ask setup (fn [] (call setup "POST" "/api/gateway/config" @{"path" [;(setup :path) "enabled"] "value" true}))
           (fn [_]
             (fold setup (string ((setup :section) "key") " was off (\"enabled\": false): on now"))
             (launch setup))))))

# ------------------------------------------------------------ the line view

(defn view
  "The open step as text: what it asks, its choices, and what a reply does."
  [setup]
  (def out @[])
  (defn line [& parts] (array/push out (string ;parts)))
  (case (setup :step)
    :loading (line "(Enter tries again; q closes)")
    :channel (do (line "Which channel?")
               (eachp [i [id row]] (setup :cells)
                 (line "  " (inc i) ". " (display-label id) "  " (if (row "on") "on" "not installed")))
               (line "(a number or a name; q closes)"))
    :token (let [[noun _ _ set hint] (secret setup)
                 steps (guide-steps setup)]
             (unless (empty? steps)
               (line "On " (channel-label setup) "'s side first:")
               (eachp [i s] steps (line "  " (inc i) ". " s)))
             (line (display-label noun) ": " (if set "set -- Enter keeps it, or paste a new one"
                                                (string "paste it here" (if hint (string " (" hint "…)") "") "; it is kept in a 0600 file, never shown")))
             (line "(q closes)"))
    :check (do (line "What the token sees:")
             (each l (setup :check) (line "  " l))
             (line "(Enter goes on; e pastes another token; q closes)"))
    :wait (do (line (string/replace-all "\n" " " (or (setup :wait) "")))
            (line "Waiting: asking again every " poll-seconds " s (q closes)."))
    :pick (let [field (setup :field)]
            (line (field-label field) ": " (or (field "doc") ""))
            (line "  " (if (and (not (empty? (setup :choices))) (all |(index-of ($ 0) (setup :picked)) (setup :choices))) "[x]" "[ ]")
                  " all " (length (setup :choices)))
            (eachp [i [id lbl]] (setup :choices)
              (def cut (string/find "  " lbl))
              (line "  " (if (index-of id (setup :picked)) "[x]" "[ ]") " " (inc i) ". " (choice-name lbl)
                    (if cut (string "  " (string/slice lbl (+ cut 2))) "") "  " id))
            (line "(numbers, ranges (2-5), names or ids, comma-separated, or all; Enter saves the ticked ones; - keeps it as it is; q closes)"))
    :input (let [field (setup :field)]
             (line (field-label field) ": " (or (field "doc") ""))
             (line (if (= "list" (field "type")) "(ids, comma-separated; Enter keeps it; q closes)" "(Enter keeps it; q closes)")))
    :start (line "Starting the channels…")
    :launch-failed (do (line (channel-label setup) " did not connect: " (setup :failure))
                     (line "(f goes back to fix it; Enter or q closes)"))
    :done (when (setup :channel)
            (line "Change it any time: /gateway setup " (setup :channel) ", or /channels.")))
  (when-let [[text _] (setup :said)] (line text))
  (string/join out "\n"))

(defn folded
  "The finished steps from index FROM on, a line each."
  [setup &opt from]
  (string/join (seq [[text ok] :in (slice (setup :done) (or from 0))] (string (case ok :refused "✗ " false "- " nil "- " "✓ ") text)) "\n"))

(defn reply
  "Act on one line LINE typed at the open step. Returns :closed when the
  setup is to close."
  [setup line]
  (def text (string/trim (string line) " \t\r\n"))
  (put setup :said nil)
  (cond
    (= text "q") :closed
    (case (setup :step)
      :loading (start setup)
      :channel (let [n (scan-number text)
                     row (cond (and n (int? n) (<= 1 n (length (setup :cells)))) ((setup :cells) (dec n))
                               (find |(= (channel-id text) ($ 0)) (setup :cells)))]
                 (if row (choose-channel setup (row 0)) (say setup "No such channel; a number or a name from the list." :system)))
      :token (token setup text)
      :check (cond (empty? text) (check-accepted setup)
                   (= text "e") (another-token setup))
      :pick (cond (empty? text) (pick setup)
                  (= text "-") (keep-field setup)
                  (pick setup (picks text (setup :choices))))
      :input (if (= text "-") (keep-field setup) (typed setup text))
      :launch-failed (if (= text "f") (fix-it setup) :closed)
      :done :closed
      nil)))

(defn tty-echo
  "Turn the terminal's echo ON or off (termios on /dev/tty; the console's echo
  bit on Windows): while a token is pasted at the :token step the line shell
  types nothing back. Answers whether the terminal took it."
  [on]
  (terminal/set-echo on))

(defn masked
  "TEXT as the line shell shows a pasted secret: a dot a character."
  [text]
  (string/repeat "•" (length (string/trim (string text)))))

(defn run
  "Drive SETUP in line mode: OUT prints text; READ-LINE, (fn [&opt
  timeout-seconds]) => a line, :eof, or nil once the timeout passed.  Left
  unfinished, what it switched on goes off again, and OUT says so.  ECHO,
  (fn [on]) => whether the terminal took it, turns the terminal's echo off
  while the :token step reads, so a pasted token is never shown: the line
  then reads back as dots. Returns the last folded line, [text ok], or nil."
  [setup out read-line &opt echo]
  (out (string "Set up " (channel-label setup)))
  (start setup)
  (var shown 0)
  (prompt :end
    (forever
      (when (> (length (setup :done)) shown)
        (out (folded setup shown))
        (set shown (length (setup :done))))
      (when (= :done (setup :step))
        (def v (view setup))
        (unless (empty? v) (out v))
        (return :end nil))
      (out (view setup))
      (if (= :wait (setup :step))
        (let [l (read-line poll-seconds)]
          (cond (= l :eof) (return :end nil)
                (and (string? l) (= "q" (string/trim l))) (return :end nil)
                (offer setup true)))
        (let [secret (and echo (= :token (setup :step)) (echo false))
              l (if secret (defer (echo true) (read-line)) (read-line))]
          (when (and secret (string? l)) (out (masked l)))
          (when (= l :eof) (return :end nil))
          (when (= :closed (reply setup l)) (return :end nil))))))
  (when-let [left (abandon setup)] (out left))
  (last (setup :done)))
