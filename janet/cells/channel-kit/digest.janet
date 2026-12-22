# channel-kit/digest.janet -- one turn's delivery state and its card.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (digest.lisp). The digest folds a
# lane's turn as its facts and deltas arrive -- phase, steps (one per tool
# call), thinking, the words said on the way, the answer -- and decides,
# purely, when the room's status card is posted, edited or left alone
# (digest-status-plan). A card is data (digest-card) each platform draws
# its own way -- Telegram's rich HTML, Slack's blocks, Discord's components
# -- with card-text the plain lines every platform can fall back on; its
# Details and a step's Output press answer from digest-details.

(def digest-status-refresh-ms "Minimum interval between card deliveries for a running turn." 2000)
(def digest-earn-ms "How long a turn that has called no tool thinks or writes before it earns a card." 8000)
(def digest-stall-ms "How long a running turn may show nothing before the card says it waits on the provider." 20000)
(def digest-note-cap 300)
(def digest-note-rows 6)
(def digest-thinking-cap 1200)
(def digest-step-cap 80)
(def digest-steps-kept 240)
(def digest-output-lines 3)
(def digest-said-kept 40)
(def card-said-cap 1200)
(def digest-writing-cursor " ▉")
(def card-steps 4)
(def digest-pending-cap 80)
(def digest-pending-rows 5)
(def thought-headline-cap 100)
(def ended-turns-kept 16)
(def edit-hold-first-ms 30000)
(def edit-hold-max-ms 600000)
(def step-output-chars "Characters of a call's answer a step keeps for its Output press." 1500)
(def steps-with-output "The newest steps that keep step-output-chars." 8)
(def step-press-prefix "What a step's Output press data begins with." "nck:step:")
(def card-images "Pictures a card shows: the newest the turn looked at." 4)

(def board-card-lines
  "A lane's session id -> the score row its card shows while it works on a
  team's board (team.janet's board-verify writes it)."
  @{})

(defn board-card-line
  "The score row SESSION-ID's card carries, or nil."
  [session-id]
  (and session-id (board-card-lines session-id)))

(defn step-press
  "The data a step's Output press carries: its card's room and its number."
  [session-id number]
  (string step-press-prefix session-id ":" number))

(defn make-turn-digest
  "A fresh digest: the delivery state of one turn on one lane."
  [&named started-at-ms session-id turn-id]
  @{:turn-id turn-id :session-id session-id :started-at-ms (or started-at-ms 0)
    :tool-calls 0 :answer nil :thinking nil :phase :running :queue-position 0
    :detail nil :ended-at-ms 0 :status-id nil :posted-card nil :posted-at-ms 0
    :refused-state nil :edit-held-until-ms 0 :edit-hold-ms 0 :ask-id nil :posted-media @[]
    :pending @[] :pending-changed false :steps @[] :visible-at-ms 0 :usage @{}
    :task nil :fallback-text nil :said @[] :writing nil :evicted 0 :evicted-to-fit false
    :round @{}})

(defn- clip [text cap]
  (def t (string text))
  (if (<= (length t) cap) t (string (string/slice t 0 (max 0 (- cap 3))) "…")))

(defn- one-line [text] (string/join (util/words (string/replace-all "\n" " " (string text))) " "))

(defn elapsed-label
  "MS as a card says a time: \"12s\", \"2m05s\"."
  [ms]
  (def seconds (max 0 (math/trunc (/ ms 1000))))
  (if (< seconds 120)
    (string seconds "s")
    (string/format "%dm%02ds" (div seconds 60) (mod seconds 60))))

(defn digest-seen-ms [d] (max (d :started-at-ms) (d :visible-at-ms)))

(defn digest-open-step [d] (find |(zero? ($ :ended-ms)) (reverse (d :steps))))

(defn- step-words
  "The words a call reads as on a card: its tool's name, sentence-cased, and
  the first short string argument it names (a path, a command)."
  [name arguments]
  (def args (when (string? arguments) (try (json/decode arguments) ([_] nil))))
  (def hint (when (dictionary? args)
              (some |(let [v (args $)] (when (and (string? v) (not (empty? v))) v))
                    ["path" "file_path" "command" "pattern" "url" "query" "name"])))
  (def head (util/capitalized (string/replace-all "_" " " (or name "tool"))))
  (if hint (string head " " (one-line hint)) head))

(defn digest-note-said [d text]
  (when (and (string? text) (not (util/blank? text)))
    (array/push (d :said) text)
    (while (> (length (d :said)) digest-said-kept) (array/remove (d :said) 0)))
  d)

(defn digest-note-writing [d text]
  (when (and (string? text) (not (empty? text)))
    (put d :writing (string (or (d :writing) "") text)))
  d)

(defn digest-note-written [d text called]
  (put d :writing nil)
  (when called (digest-note-said d text))
  d)

(defn digest-note-streamed [d chars now]
  (def r (d :round))
  (unless (r :first-ms) (put r :first-ms now))
  (put r :chars (+ (max 0 chars) (or (r :chars) 0)))
  d)

(defn digest-note-round-over [d] (put d :round @{:provider ((d :round) :provider)}) d)

(defn digest-note-provider [d provider] (put (d :round) :provider provider) d)

(defn- format-tokens [n]
  (if (>= n 1000) (string/format "%.1fk" (/ n 1000)) (string n)))

(defn round-flow
  "What the round in flight has streamed by NOW: \"~1.8k tokens · 40 tok/s\"."
  [d now]
  (def r (d :round))
  (def first (r :first-ms))
  (def chars (or (r :chars) 0))
  (when (and first (pos? chars))
    (def tokens (math/ceil (/ chars 4)))
    (def seconds (/ (- now first) 1000))
    (string "~" (format-tokens tokens) " token" (if (= tokens 1) "" "s")
            (if (>= seconds 1) (string " · " (math/round (/ tokens seconds)) " tok/s") ""))))

(defn waiting-headline [d now]
  (string "Waiting on " (or ((d :round) :provider) ((d :usage) :provider) "the provider")
          " · no reply for " (elapsed-label (- now (digest-seen-ms d)))))

(defn- flowing-headline [verb d now]
  (if-let [flow (round-flow d now)] (string verb " · " flow) verb))

(defn digest-forget-activity [d]
  (when d
    (merge-into d @{:steps @[] :visible-at-ms 0 :usage @{} :fallback-text nil :said @[]
                    :writing nil :evicted 0 :evicted-to-fit false}))
  d)

(defn digest-note-tool-call [d] (put d :tool-calls (inc (d :tool-calls))) d)

(defn digest-note-evicted [d turns reason]
  (when (and (int? turns) (pos? turns))
    (put d :evicted (+ (d :evicted) turns))
    (when (index-of reason ["budget_fill" "provider_rejected" "budget" "room_budget"])
      (put d :evicted-to-fit true)))
  d)

(defn digest-evicted-line [d]
  (def n (d :evicted))
  (when (pos? n)
    (string "dropped " n " earlier turn" (if (= n 1) "" "s") " from the model's context"
            (if (d :evicted-to-fit) " to fit its window" ""))))

(defn note-join [& notes]
  (def said (filter |(and $ (not= "" $)) notes))
  (unless (empty? said) (string/join said "\n")))

(defn digest-owes-a-card? [d] (or (pos? (d :evicted)) (truthy? (d :fallback-text))))

(defn settled-note [d]
  (note-join (d :detail) (unless (= :failed (d :phase)) (d :fallback-text)) (digest-evicted-line d)))

(defn- thinking-tail [text]
  (if (> (length text) digest-thinking-cap) (string/slice text (- (length text) digest-thinking-cap)) text))

(defn digest-note-thinking [d text]
  (when (and (string? text) (not (empty? text)))
    (put d :thinking (thinking-tail (string (or (d :thinking) "") text))))
  d)

(defn digest-note-round
  "One assistant round committed: TEXT becomes the answer candidate."
  [d text &opt reasoning]
  (cond (and (string? text) (not (empty? text))) (do (put d :answer text) (put d :thinking nil))
        (and (string? reasoning) (not (empty? reasoning)))
        (put d :thinking (thinking-tail (string (string/trimr reasoning "\n") "\n"))))
  d)

(defn digest-note-reset
  "The attempt streaming was cut off: the next one's words are not joined to
  its own."
  [d]
  (put d :writing nil)
  (digest-note-round d nil (d :thinking))
  (digest-note-round-over d))

(defn digest-note-terminal [d phase detail now]
  (put d :phase phase) (put d :detail detail) (put d :ended-at-ms now) d)

(defn digest-note-queued [d position]
  (put d :phase :queued) (put d :queue-position (max 0 position)) d)

(defn digest-note-admitted [d now]
  (put d :phase :running) (put d :queue-position 0) (put d :started-at-ms now) d)

(defn digest-note-pending
  "The input parked on the lane's session: [{:text :steer}], replacing the last."
  [d prompts]
  (unless (deep= (array ;prompts) (d :pending)) (put d :pending (array ;prompts)) (put d :pending-changed true))
  d)

(defn digest-note-visible [d now] (put d :visible-at-ms now) d)

(defn output-tail [text]
  (when (string? text)
    (def lines (filter |(not (util/blank? $)) (string/split "\n" text)))
    (unless (empty? lines)
      (string/join (map |(clip (string/trimr $ "\r \t") 160) (array/slice lines (max 0 (- (length lines) digest-output-lines)))) "\n"))))

(defn text-end
  "The end of TEXT, at most CAP bytes from the start of a line, \"…\" where it
  was cut, or nil when TEXT says nothing."
  [text cap]
  (when (string? text)
    (def t (string/trimr text "\n\r \t"))
    (unless (util/blank? t)
      (def start (max 0 (- (length t) cap)))
      (if (zero? start) t
        (let [line (string/find "\n" t start)]
          (string "…\n" (string/slice t (if line (inc line) start))))))))

(defn digest-note-call-start [d call-id name arguments now]
  (when (and (string? call-id) (not (empty? call-id)))
    (def steps (filter |(not= call-id ($ :call-id)) (d :steps)))
    (def newest (last steps))
    (array/push steps @{:call-id call-id :name name :arguments arguments
                        :running (step-words name arguments) :settled nil :started-ms now :ended-ms 0
                        :number (inc (if newest (newest :number) 0)) :output nil :outcome nil})
    # The step this one pushed past the newest keeps its details' lines alone.
    (when (> (length steps) steps-with-output)
      (def older (steps (- (length steps) 1 steps-with-output)))
      (put older :output (output-tail (older :output))))
    (put d :steps (array/slice steps (max 0 (- (length steps) digest-steps-kept))))
    (put d :visible-at-ms now))
  d)

(defn step-image
  "The picture a call numbered NUMBER looked at, by its result's METADATA --
  [NAME PATH DESCRIPTION], NAME the file a platform calls it -- or nil: the
  image fact LOOK leaves, a file on this machine the platform reads when the
  card first carries it."
  [metadata number]
  (def image (and (dictionary? metadata) (metadata "image")))
  (def path (and (dictionary? image) (= "look" (image "source")) (image "path")))
  (def type (and path (image "media_type")))
  (when (and (string? path) (string? type) (string/has-prefix? "image/" type))
    [(string "step-" number "." (string/slice type (length "image/")))
     path
     (string/slice path (inc (or (last (string/find-all "/" path)) -1)))]))

(defn digest-note-call-result [d call-id now &named output failed stopped metadata]
  (when-let [call (find |(= call-id ($ :call-id)) (d :steps))]
    (put call :outcome (cond stopped :stopped failed :failed :done))
    (put call :settled (call :running))
    (put call :ended-ms (max now 1))
    (def newest (array/slice (d :steps) (max 0 (- (length (d :steps)) steps-with-output))))
    (put call :output (if (index-of call newest) (text-end output step-output-chars) (output-tail output)))
    (put call :image (step-image metadata (call :number))))
  (put d :visible-at-ms now)
  d)

(defn digest-note-usage
  "One round's usage landed: tokens summed, what it ran on kept."
  [d round]
  (def u (d :usage))
  (each k [:input :output] (put u k (+ (or (u k) 0) (or (round k) 0))))
  (each k [:provider :model :finish-reason] (when (round k) (put u k (round k))))
  d)

(defn clip-at-word [text cap]
  (if (<= (length text) cap) text
    (let [space (last (string/find-all " " (string/slice text 0 cap)))]
      (string (string/trimr (string/slice text 0 (or space cap)) " ,;:.") "…"))))

(defn- sentence-split [text]
  (def out @[])
  (var start 0)
  (var i 0)
  (def n (length text))
  (while (< i n)
    (def c (text i))
    (cond
      (= c 10) (do (array/push out (string/slice text start i))
                 (while (and (< i n) (= 10 (text i))) (++ i))
                 (set start i))
      (and (index-of c [46 33 63]) (< (inc i) n) (index-of (text (inc i)) [32 9]))
      (do (array/push out (string/slice text start (inc i)))
        (++ i)
        (while (and (< i n) (index-of (text i) [32 9])) (++ i))
        (set start i))
      (++ i)))
  (array/push out (string/slice text start))
  out)

(defn- whole-sentences [text]
  (when (string? text)
    (def pieces (filter |(>= (length $) 3) (map string/trim (sentence-split text))))
    (def t (string/trimr text " \t\r"))
    (def ended (or (string/has-suffix? "\n" text) (and (not (empty? t)) (index-of (last t) [46 33 63]))))
    (def whole (if ended pieces (array/slice pieces 0 (max 0 (dec (length pieces))))))
    (if (>= (length text) digest-thinking-cap) (array/slice whole (min 1 (length whole))) whole)))

(defn thought-headline
  "The headline of the thought TEXT holds: its newest bold title on a line of
  its own, else its newest whole sentence, cut at a word; nil without one."
  [text]
  (when (string? text)
    (var title nil)
    (each line (string/split "\n" text)
      (def t (string/trim line " \t"))
      (when (and (string/has-prefix? "**" t) (string/has-suffix? "**" t) (>= (length t) 6)
                 (not (string/find "*" (string/slice t 2 -3))))
        (set title (string/slice t 2 -3))))
    (def line (or title (last (filter |(not (and (string/has-prefix? "**" $) (string/has-suffix? "**" $)))
                                      (or (whole-sentences text) [])))))
    (when line (clip-at-word (one-line line) thought-headline-cap))))

(defn digest-elapsed-label [d now]
  (elapsed-label (- (if (pos? (d :ended-at-ms)) (d :ended-at-ms) now) (d :started-at-ms))))

(defn digest-note-lines [note]
  (def lines (seq [l :in (string/split "\n" (or note "")) :let [f (one-line l)] :when (not (empty? f))]
               (clip f digest-note-cap)))
  (def shown (array/slice lines 0 (min (length lines) digest-note-rows)))
  (def more (- (length lines) (length shown)))
  (if (pos? more)
    (array/push shown (string "… " more " more line" (if (= more 1) "" "s") " in the turn's record"))
    shown))

(defn pending-lines
  "The ⌎ rows of the input parked behind the turn, steers first."
  [d]
  (def ordered [;(filter |($ :steer) (d :pending)) ;(filter |(not ($ :steer)) (d :pending))])
  (def shown (array/slice ordered 0 (min (length ordered) digest-pending-rows)))
  (def rest (- (length ordered) (length shown)))
  (def out (seq [i :range [0 (length shown)] :let [row (shown i)
                                                  flat (string/trimr (or (row :text) "") "\n\r ")
                                                  nl (last (string/find-all "\n" flat))
                                                  line (if nl (string/slice flat (inc nl)) flat)
                                                  colon (string/find "]: " line)
                                                  tag (and colon (string/find " [" (string/slice line 0 colon)))]]
             (string "⌎ " (clip (one-line (if tag (string/slice line (+ colon 3)) line)) digest-pending-cap)
                     (if (zero? i) (string " — " (if (row :steer) "after this round" "after this turn")) ""))))
  (when (pos? rest) (array/push out (string "⌎ " rest " more waiting")))
  out)

(defn- step-row [call now end-mark]
  (def open (zero? (call :ended-ms)))
  [(cond (not open) (or (call :outcome) :done) (= end-mark :done) :running end-mark)
   (clip (if open (call :running) (or (call :settled) (call :running))) digest-step-cap)
   (elapsed-label (- (if open now (call :ended-ms)) (call :started-ms)))])

(defn digest-meta [d]
  (def u (d :usage))
  (def head (filter truthy? [(u :model) (when (pos? (d :tool-calls)) (string (d :tool-calls) " step" (if (= 1 (d :tool-calls)) "" "s")))]))
  (def numbers (filter truthy? [(when (or (u :input) (u :output)) (string "↑" (format-tokens (or (u :input) 0)) " ↓" (format-tokens (or (u :output) 0))))
                                (when (and (not= :running (d :phase)) (u :finish-reason) (not (index-of (u :finish-reason) ["stop" "tool_calls"])))
                                  (string "finish " (u :finish-reason)))]))
  (def lines (filter |(not (empty? $)) [(string/join head " · ") (string/join numbers " · ")]))
  (unless (empty? lines) (string/join lines "\n")))

(defn digest-card
  "The card for the digest at NOW: a table {:state :elapsed :task :headline
  :thought :said :steps :earlier :note :meta :pending :images}, or nil for a
  turn a steer cut short. :images are the newest pictures it looked at,
  oldest first, each [NAME PATH DESCRIPTION]; card-text leaves them out."
  [d now]
  (def phase (d :phase))
  (def open (digest-open-step d))
  (def all-steps (d :steps))
  (def steps (array/slice all-steps (max 0 (- (length all-steps) card-steps))))
  (def end-mark (if (= phase :running) :done :stopped))
  (def elapsed (digest-elapsed-label d now))
  (def writing (string/trim (or (d :writing) "")))
  (def said (text-end (last (d :said)) card-said-cap))
  (defn card [state headline &named thought note pending said]
    @{:state state :elapsed elapsed :task (d :task) :headline headline :thought thought :said said
      # A step that landed with something to show carries its press.
      :steps (map |[;(step-row $ now end-mark)
                    (and (pos? ($ :ended-ms)) ($ :output) (d :session-id) (step-press (d :session-id) ($ :number)))]
                  steps)
      :earlier (- (length all-steps) (length steps))
      :note note :meta (digest-meta d) :pending (or pending @[])
      :images (let [all (seq [s :in all-steps :when (s :image)] (s :image))]
                (array/slice all (max 0 (- (length all) card-images))))})
  (case phase
    :queued (card :queued (string "Queued" (if (pos? (d :queue-position)) (string " · " (d :queue-position) " ahead") "")))
    :running (card :working
                   (cond open (clip (open :running) digest-step-cap)
                         (> (- now (digest-seen-ms d)) digest-stall-ms) (waiting-headline d now)
                         (not (empty? writing)) (flowing-headline "Writing" d now)
                         (d :thinking) (flowing-headline "Thinking" d now)
                         (flowing-headline "Working" d now))
                   :thought (thought-headline (d :thinking))
                   # On a team's board the card is the bot's score row (team.janet).
                   :note (or (note-join (d :fallback-text) (digest-evicted-line d))
                             (board-card-line (d :session-id)))
                   :pending (pending-lines d)
                   :said (if (empty? writing) said (string (text-end writing card-said-cap) digest-writing-cursor)))
    :completed (card :done (string "Done in " elapsed) :note (note-join (d :fallback-text) (digest-evicted-line d)))
    :cancelled (card :stopped (string "Stopped at " elapsed) :note (settled-note d) :said said)
    :failed (card :failed (string "Failed at " elapsed) :note (settled-note d) :said said)
    :paused (card :paused (string "Paused at " elapsed) :note (settled-note d) :said said)
    :steered nil))

(defn step-mark [mark] (case mark :done "✓" :failed "❌" :running "›" :stopped "×"))

(defn card-text
  "CARD as plain lines: what every platform here draws, and the record a
  stopped or failed turn leaves in the room."
  [card]
  (def out @"")
  (when (card :task) (buffer/push out (card :task) "\n"))
  (buffer/push out (card :headline))
  (when (= :working (card :state)) (buffer/push out " · " (card :elapsed)))
  (when (card :thought) (buffer/push out "\nthinking · " (card :thought)))
  (when (card :said) (buffer/push out "\n" (card :said)))
  (when (pos? (or (card :earlier) 0)) (buffer/push out "\n+" (card :earlier) " earlier"))
  (each [mark words time] (card :steps) (buffer/push out "\n" (step-mark mark) " " words " · " time))
  (each line (if (card :note) (digest-note-lines (card :note)) []) (buffer/push out "\n> " line))
  (when (card :meta) (buffer/push out "\n" (card :meta)))
  (each line (card :pending) (buffer/push out "\n" line))
  (string out))

# ------------------------------------------------------------ the details

(defn digest-details
  "Everything D's card leaves out, what its Details press shows: {:steps
  [[mark words time output number] ...] :dropped :thought :said}."
  [d now]
  (def end-mark (if (= :running (d :phase)) :done :stopped))
  @{:steps (map |[;(step-row $ now end-mark) ($ :output) ($ :number)] (d :steps))
    :said (array/slice (d :said))
    :dropped (if (>= (length (d :steps)) digest-steps-kept) (max 0 (- (d :tool-calls) (length (d :steps)))) 0)
    :thought (let [s (whole-sentences (d :thinking))] (when (and s (not (empty? s))) (string/join s " ")))})

(defn details-text
  "DETAILS (digest-details) as one message of at most LIMIT characters: the
  numbered steps, the end of each one's answer under it, what the turn said
  on its way and the thought. When it is long the outputs go first, then
  what it said and the thought take what room is left, then the oldest
  steps go."
  [details limit]
  (def {:steps steps :dropped dropped :thought thought :said said} details)
  (defn render [steps outputs skipped thought said]
    (def out @"")
    (buffer/push out "**Steps**" (if (or (not (empty? steps)) (pos? skipped))
                                   (string " · " (+ (length steps) skipped)) " · none yet"))
    (when (pos? skipped) (buffer/push out "\n… " skipped " earlier"))
    (eachp [i [mark words time output number]] steps
      (buffer/push out "\n" (or number (+ i 1 skipped)) ". " (step-mark mark) " " words " · " time)
      (when (and outputs output)
        (buffer/push out "\n```\n" (string/replace-all "`" "" (output-tail output)) "\n```")))
    (when said (buffer/push out "\n**Said**\n" said))
    (when thought (buffer/push out "\n**Thinking**\n> " thought))
    (string out))
  (defn fits [text] (and (<= (code-point-count text) limit) text))
  (def thought (and thought (clip-at-word (one-line thought) 900)))
  (def said (and said (not (empty? said)) (string/join said "\n\n")))
  (or (fits (render steps true dropped thought said))
      (fits (render steps false dropped thought said))
      (when-let [bare (fits (render steps false dropped nil nil))]
        (def room (- limit (code-point-count bare)))
        (def said2 (and said (> room 50) (text-end said (- room 12))))
        (def room2 (- room (if said2 (+ 10 (code-point-count said2)) 0) 17))
        (def thought2 (and thought (> room2 20) (clip-at-word thought room2)))
        (or (fits (render steps false dropped thought2 said2)) bare))
      (do (var found nil)
        (loop [keep :down-to [(dec (length steps)) 0] :until found]
          (set found (fits (render (array/slice steps (- (length steps) keep)) false
                                   (+ dropped (- (length steps) keep)) nil nil))))
        found)
      (clip (render @[] false (+ dropped (length steps)) nil nil) (dec limit))))

(defn step-text
  "STEP, a details row, as the one message its Output press answers, at most
  LIMIT characters: the step, then the end of what it answered in a block."
  [step limit]
  (def [mark words time output number] step)
  (def head (string "**" (if number (string number ". ") "") (step-mark mark) " " words " · " time "**"))
  (if (nil? output)
    (string head "\nIt answered nothing to show.")
    (let [body (string/replace-all "`" "" output)
          room (max 1 (- limit (code-point-count head) 9))
          n (code-point-count body)]
      (string head "\n```\n"
              (if (> n room) (string "…" (string/slice body (code-point-offset body 0 (- n (dec room))))) body)
              "\n```"))))

(defn digest-status-plan
  "[KIND CARD]: :skip, :post or :edit -- the one card delivery decision.
  CONTROLS is the control set the card would carry; a set that differs from
  the last attempted delivery is itself a delivery."
  [d now &named min-update-ms controls]
  (def min-update-ms (or min-update-ms digest-status-refresh-ms))
  (def phase (d :phase))
  (def live (or (= phase :queued) (= phase :running)))
  (def status-id (d :status-id))
  (cond
    (or (= phase :steered) (and (= phase :completed) (or status-id (not (digest-owes-a-card? d)))))
    [:skip nil]
    (and live (not (or (= phase :queued) (not (empty? (d :pending))) (pos? (d :tool-calls)) (d :fallback-text)
                       (pos? (d :evicted)) status-id
                       (>= (- now (d :started-at-ms)) (if (or (d :thinking) (d :writing)) digest-earn-ms digest-stall-ms)))))
    [:skip nil]
    (let [card (digest-card d now)
          moved (not (deep= controls (d :controls)))]
      (cond
        (and (deep= card (d :posted-card)) (not moved)) [:skip nil]
        (and live (not moved) (not (d :pending-changed)) (pos? (d :posted-at-ms)) (< (- now (d :posted-at-ms)) min-update-ms)) [:skip nil]
        (and (nil? status-id) (= (card :state) (d :refused-state))) [:skip nil]
        (and live status-id (< now (d :edit-held-until-ms))) [:skip nil]
        (nil? status-id) [:post card]
        [:edit card]))))

(defn digest-status-attempted [d now &named controls]
  (put d :posted-at-ms now) (put d :pending-changed false)
  (when controls (put d :controls controls))
  d)
(defn digest-status-refused [d card] (put d :refused-state (card :state)) d)
(defn digest-status-edit-spent [d now]
  (put d :edit-hold-ms (if (pos? (d :edit-hold-ms)) (min (* 2 (d :edit-hold-ms)) edit-hold-max-ms) edit-hold-first-ms))
  (put d :edit-held-until-ms (+ now (d :edit-hold-ms)))
  d)
(defn digest-status-delivered
  "Record a delivered CARD; MESSAGE-ID on the creating post, MEDIA what its
  message now holds of its pictures (the platform's :media-of), when given."
  [d card &opt message-id media]
  (put d :posted-card card) (put d :edit-hold-ms 0) (put d :edit-held-until-ms 0)
  (when message-id (put d :status-id message-id))
  (unless (nil? media) (put d :posted-media media))
  d)

(defn digest-final-text [d] (and (= :completed (d :phase)) (d :answer)))
