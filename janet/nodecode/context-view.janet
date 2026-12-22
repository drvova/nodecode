# context-view.janet -- /context: the window split into its parts.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/commands/context-view.lisp's breakdown and headless arm:
# the window split into its parts -- the standing prompt, the tools, the
# history -- each estimated from what the next request would carry and
# scaled to the newest round's measured prompt when one stands.  The next
# request also carries the reply that round wrote, at the output it was
# billed for, and what was logged since, which nothing has measured: the
# total is then marked estimated.  A round measured before the newest
# eviction counted turns the window no longer holds, so its calibration
# carries over to what remains, marked estimated until the next round
# reports; so does that of a round on a branch an undo left, and, in a
# session with none, the model's own.
# Narrowed: this organism's prompt has no skills-and-memories index part
# and no [[note]] part of its own (both are inside the standing prompt or
# the history here).  A slot (slot.janet): context.janet resolves it the
# first time /context is asked.

(import ./util)
(import ./store)
(import ./checkpoint)
(import ./context)
(import ./tui/format)
(import ./verbs)

(def context-parts
  "The parts /context splits the window into, as [key label tone]."
  [[:prompt "standing prompt" "context-prompt"] [:tools "tools" "context-tools"] [:history "history" "context-history"]])

(defn turn-units
  "SID's retained turns, in the order they end, each @{:turn-id :number
  :tokens :prompt :terminal}: the units an eviction takes, oldest first, numbered by their place in
  the session as /context's history list shows them.  A fork's carried
  turns count: its requests send them."
  [st sid running]
  (def events (checkpoint/composed-events st sid))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def evicted (context/evicted-turns events visible))
  (def order (context/turn-order events))
  (def sizes @{})
  (def prompts @{})
  (def ended @{})
  (each e events
    (when-let [t (e "turn_id")]
      (when (visible t)
        (put sizes t (+ (or (sizes t) 0) (context/fact-tokens e)))
        (case (e "type")
          "turn.started" (unless (prompts t) (put prompts t (let [i (get-in e ["payload" "input"])] (if (string? i) i ""))))
          "turn.completed" (put ended t true)
          "turn.failed" (put ended t true)
          "turn.cancelled" (put ended t true)))))
  # Numbered among the head's turns only, as /tree numbers them: a turn
  # /undo left behind takes no number.
  (seq [[i t] :pairs (filter visible order) :when (not (evicted t))]
    @{:turn-id t :number (inc i) :tokens (or (sizes t) 0) :prompt (or (prompts t) "")
      :terminal (and (ended t) (not= t running))}))

(defn- usage-occupancy [p]
  (+ (or (p "input-tokens") 0) (or (p "cached-input-tokens") 0) (or (p "cache-write-tokens") 0)))

(defn context-rounds
  "SID's provider rounds, oldest first, each [tokens evictions-before]: the
  prompt the round placed in the window and how many evictions moved the
  floor since the round before.  The second value: the evictions no round
  has followed yet.  Only those that stand on the head's chain count, the
  ones the transcript shows (context/eviction-stands?)."
  [st sid]
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def rounds @[])
  (var pending 0)
  (each e (store/session-events st sid)
    (cond
      (context/eviction-stands? e visible) (++ pending)
      (= "turn.usage" (e "type"))
      (let [p (e "payload")]
        (unless (p "voided")
          (def tokens (usage-occupancy p))
          (when (pos? tokens) (array/push rounds [tokens pending]) (set pending 0))))))
  [rounds pending])

(defn- shares
  "TOTAL shared among SIZED, [X k] pairs with k positive, in proportion to
  their k: @[X share] each, in their order, adding up to TOTAL -- what the
  floors leave goes to the biggest share."
  [sized total]
  (def whole (sum (map |($ 1) sized)))
  (def rows (seq [[x k] :in sized] @[x (math/floor (/ (* total k) whole))]))
  (unless (empty? rows)
    (def biggest (reduce |(if (> ($1 1) ($0 1)) $1 $0) (first rows) rows))
    (put biggest 1 (+ (biggest 1) (- total (sum (map |($ 1) rows))))))
  rows)

(defn- prompt-items
  "The standing prompt's pieces SECTIONS ([[name text] ...]) as [name tokens]
  rows that add up to TOTAL, the biggest first; the one row when no
  sections are known."
  [sections total]
  (def sized (seq [[n text] :in (or sections []) :let [k (context/estimate-tokens (or text ""))] :when (pos? k)] [n k]))
  (if (empty? sized) @[["standing prompt" total]]
    (sort-by |(- ($ 1)) (shares sized total))))

(defn- round-measure
  "[RATIO SENT REPLY]: what the round of turn.usage fact ROUND measured over
  the estimate of what it sent -- STANDING, the prompt's and the tools'
  tokens, and SENT, the facts among EVENTS that stood in its window, less
  the reply it was still to write (REPLY, that fact, logged before its
  usage).  PARENTS is the turn tree."
  [events parents round standing]
  (def chain (checkpoint/chain-set-from parents (round "turn_id")))
  (def before (filter |(and (< ($ "seq") (round "seq")) (checkpoint/turn-visible? ($ "turn_id") chain)) events))
  (def evicted (context/evicted-turns before chain))
  (def reply (last (filter |(and (= "turn.assistant_message_completed" ($ "type")) (= (round "turn_id") ($ "turn_id"))) before)))
  (def sent (sum (seq [e :in before :let [t (e "turn_id")] :when (and t (not= e reply) (not (evicted t)))] (context/fact-tokens e))))
  [(/ (usage-occupancy (round "payload")) (max 1 (+ standing sent))) sent reply])

(defn context-breakdown
  "SID's window split into CONTEXT-PARTS: @{:total :estimated :parts
  :units}, SYSTEM the standing prompt and TOOLS the specs the next request
  carries, RUNNING the turn in flight, TARGET what it goes to.  nil when
  there is nothing to estimate."
  [st sid system tools &opt running sections target]
  (def units (turn-units st sid running))
  (def standing (context/estimate-tokens (or system "")))
  (def tool-sizes (seq [t :in (or tools [])] [(or (t "name") "tool") (context/estimate-tokens t)]))
  (def tools-total (sum (map |($ 1) tool-sizes)))
  (def history (sum (map |($ :tokens) units)))
  (def estimate (+ standing tools-total history))
  (when (pos? estimate)
    # A fork's carried rounds measured the window it inherits.  Only the
    # head's chain measures it: a round on a branch an undo or a /tree
    # rewind left behind is not what the next request sends (the header
    # reads the head's newest round too).
    (def [visible _] (checkpoint/visible-turn-set st sid))
    (def events (checkpoint/composed-events st sid))
    (def rounds (filter |(and (= "turn.usage" ($ "type")) (not (get-in $ ["payload" "voided"]))
                              (pos? (usage-occupancy ($ "payload")))) events))
    (def newest (last (filter |(checkpoint/turn-visible? ($ "turn_id") visible) rounds)))
    # An eviction since then took turns that round measured: it no longer
    # is the total, but its ratio holds for what the window still has.
    (def evicted-after (and newest (find |(and (context/eviction-stands? $ visible) (> ($ "seq") (newest "seq"))) events)))
    # With no round on the head's chain, the newest one off it carried the
    # same prompt and tools; with none at all, the model's ratio is known
    # once this process has seen it answer.
    (def [factor sent reply]
      (if-let [round (or newest (last rounds))]
        (round-measure events (checkpoint/composed-parents st sid) round (+ standing tools-total))
        [(context/estimate-ratio (get target "provider") (get target "model")) 0 nil]))
    # The newest round's reply is sent whole from here on: at the output the
    # provider counted, which its own size only guesses at.
    (def replied (when (and newest reply (find |(= (reply "turn_id") ($ :turn-id)) units)) reply))
    (def reply-tokens (if replied (context/fact-tokens replied) 0))
    (def written (when (and replied (not (get-in newest ["payload" "estimated"])))
                   (let [n (get-in newest ["payload" "output-tokens"])] (when (and (number? n) (pos? n)) n))))
    (def reply-over (if written (- written (* factor reply-tokens)) 0))
    (def total (math/round (+ (* factor estimate) reply-over)))
    # Counted by the provider to the last token, or not: something was
    # evicted or logged since, or the reply's size was never said.
    (def measured (and newest (not evicted-after) (or written (zero? reply-tokens)) (= history (+ sent reply-tokens))))
    (defn scaled [n] (math/round (* factor n)))
    (def prompt-s (scaled standing))
    (def tools-s (scaled tools-total))
    (def history-s (max 0 (- total prompt-s tools-s)))
    # The history's turns share its figure, so they add up to it: each
    # rounded apart, they could sum a token off the total they make up.
    (def sized (seq [u :in units :when (pos? (u :tokens))]
                 [u (+ (* factor (u :tokens)) (if (and replied (= (u :turn-id) (replied "turn_id"))) reply-over 0))]))
    (def shared (if (empty? sized) @{} (tabseq [[u n] :in (shares sized history-s)] u n)))
    (def scaled-units (seq [u :in units] (merge u {:tokens (get shared u 0)})))
    @{:total total :estimated (not measured) :measured-before (truthy? newest) :evicted (truthy? evicted-after) :units scaled-units
      :parts @[@{:key :prompt :tokens prompt-s :items (prompt-items sections prompt-s)}
               @{:key :tools :tokens tools-s :items (seq [[n k] :in tool-sizes] [n (scaled k)])}
               @{:key :history :tokens history-s
                 :items (seq [u :in scaled-units] [(u :prompt) (u :tokens)])}]}))

(defn context-window-view
  "[window grade]: the window target T's next request is held to and where
  it came from (context/window-view); nil and unknown without a target."
  [st &opt t]
  (if (and t (get t "model")) (let [[w g] (context/window-view st t)] [w g]) [nil "unknown"]))

(defn- percent-text [n whole]
  (if (and whole (pos? whole)) (string/format "%.1f%%" (* 100 (/ n whole))) "?"))

(defn context-summary
  "The line under /context's title => [text tone]: what it runs on, where
  the window came from and where eviction starts -- or, in the danger
  tone, that the next request evicts."
  [about grade window total]
  (def trigger (math/round (* 100 context/eviction-trigger-ratio)))
  (cond
    (nil? window)
    [(string (if about (string about " · ") "") "window unknown · nothing evicts until a window is known") :muted]
    (>= total (* window context/eviction-trigger-ratio))
    [(string "past the " trigger "% line: the next request evicts the oldest turns") :danger]
    [(string (if about (string about " · ") "") grade " window · evicts at " trigger "% ("
             (format/format-token-count (math/floor (* window context/eviction-trigger-ratio))) "), down to "
             (math/round (* 100 context/eviction-floor-ratio)) "%") :muted]))

(defn context-answer
  "/context's answer for SID => @{\"text\" ... \"context\" ...}: the
  occupancy readout, and the breakdown a shell draws its picker from.
  ARGS opens a part (prompt, tools, history) or `time', each round's
  prompt from the log.  ABOUT names the target."
  [st sid args &named system sections tools running about target]
  # A part by its key or by the label /context's list shows it under
  # (`standing prompt', `standing'); `over time' as that row reads.
  (def words (util/words (string/ascii-lower (string/trim (or args "")))))
  # Each typed short too (`too', `h'), as every choice is (verbs/resolve-choice).
  (def part-words ["prompt" "standing prompt" "tools" "history" "time" "over time"])
  (defn whole [typed] (or (first (verbs/resolve-choice typed part-words)) typed))
  (defn part-named [typed]
    (def asked (whole typed))
    (find |(or (= asked (string ($ 0))) (= asked ($ 1)) (= asked (first (string/split " " ($ 1)))))
          context-parts))
  (defn names-part? [typed] (or (index-of (whole typed) ["time" "over time"]) (part-named typed)))
  (def typed (string/join words " "))
  (def asked (if (index-of (whole typed) ["time" "over time"]) "time" typed))
  (def part (part-named typed))
  # A part named right, then words it does not take.
  (def extra (unless (names-part? typed) (verbs/leading-choice words names-part?)))
  (def asked (if part (string (part 0)) asked))
  (def [window grade] (context-window-view st target))
  (def b (context-breakdown st sid system tools running sections target))
  (def [rounds trailing] (context-rounds st sid))
  (def evictions (+ (sum (map |($ 1) rounds)) trailing))
  (cond
    extra
    (let [[choice tail] extra]
      @{"refused" true
        "text" (verbs/extra-words-text choice tail (string "/context " choice " takes nothing after it") :command "context")})
    (not (or part (empty? asked) (= asked "time")))
    @{"text" "context: no part by that name; it takes prompt, tools, history or time"
      "near" (get (verbs/resolve-choice typed part-words) 1)}
    (= asked "time")
    @{"over_time" true
      "text" (if (empty? rounds) "No provider round in the log yet"
               (let [head (string (length rounds) " round" (if (= 1 (length rounds)) "" "s")
                                  " · peak " (format/format-token-count (max (if b (b :total) 0) ;(map first rounds)))
                                  " · now " (format/format-token-count (if b (b :total) ((last rounds) 0)))
                                  " · " (util/plural evictions "eviction"))
                     # Then each round (the last 60): what it placed in the
                     # window, a bar against the window (or the peak), and
                     # ◆ where an eviction came before it.
                     scale (or window (max 1 ;(map first rounds)))
                     shown (array/slice rounds (max 0 (- (length rounds) 60)))
                     first-n (- (length rounds) (length shown))
                     wide (length (string (length rounds)))
                     bar-width 20]
                 (string/join
                   [head ""
                    ;(seq [[i [tokens evicted]] :pairs shown]
                       (def cells (max 1 (min bar-width (math/round (* bar-width (/ tokens scale))))))
                       (string (string/format (string "%" wide "d") (+ first-n i 1)) "  "
                               (string/format "%7s" (format/format-token-count tokens)) "  "
                               (string/repeat "▇" cells) (string/repeat "·" (- bar-width cells))
                               (case evicted 0 "" 1 "  ◆ after an eviction" (string "  ◆ after " evicted " evictions"))))]
                   "\n")))}
    (nil? b) @{"text" "nothing in the window yet"}
    (let [parts-json (seq [p :in (b :parts)]
                       @{"key" (string (p :key)) "label" ((find |(= (p :key) ($ 0)) context-parts) 1)
                         "tone" ((find |(= (p :key) ($ 0)) context-parts) 2)
                         "tokens" (p :tokens)
                         "items" (seq [[t n] :in (p :items)] @{"text" t "tokens" n})})
          units-json (seq [u :in (b :units)]
                       @{"turn_id" (u :turn-id) "number" (u :number) "tokens" (u :tokens)
                         "prompt" (u :prompt) "terminal" (truthy? (u :terminal))})
          [summary tone] (context-summary about grade window (b :total))
          # The same without the target: a shell that names the model on a
          # line of its own reads this one under it.
          [window-line _] (context-summary nil grade window (b :total))
          mark (if (b :estimated) "~" "")
          data @{"total" (b :total) "estimated" (b :estimated) "window" window "grade" grade
                 "trigger_ratio" context/eviction-trigger-ratio "summary" summary "summary_tone" (string tone)
                 "window_line" window-line
                 "rounds" (length rounds) "evictions" evictions
                 "parts" parts-json "units" units-json}]
      (if part
        (let [p (find |(= (string (part 0)) ($ "key")) parts-json)]
          @{"text" (string/join [(string (part 1) " · " (format/format-token-count (p "tokens")) "  " (percent-text (p "tokens") window))
                                 ;(seq [it :in (p "items")]
                                    (string "  " (or (util/first-line (it "text")) "(empty)") "  " (format/format-token-count (it "tokens"))))]
                                "\n")
            "context" data "part" (p "key")})
        (let [history (find |(= "history" ($ "key")) parts-json)
              units (b :units)
              cap (let [i (find-index |($ :terminal) (reverse units))] (if i (- (length units) i) 0))
              evictable (max 0 (min (dec (length units)) cap))]
          @{"text" (string "context" (if about (string " · " about) "") " · " sid "\n"
                           "occupancy: " mark (format/format-token-count (b :total))
                           (if window
                             (string " / " (format/format-token-count window)
                                     " (" (percent-text (b :total) window) ") · free " (format/format-token-count (max 0 (- window (b :total))))
                                     " (" grade ")")
                             " · window unknown")
                           (cond (b :evicted) " · an eviction since the last round, estimated until the next"
                                 (and (b :estimated) (b :measured-before)) " · what came after the last round estimated until the next"
                                 (b :estimated) " · no provider round yet, estimated from the record" "") "\n"
                           "parts: " (format/format-token-count (+ ((get (b :parts) 0) :tokens) ((get (b :parts) 1) :tokens))) " standing (prompt "
                           (format/format-token-count ((get (b :parts) 0) :tokens)) " · tools " (format/format-token-count ((get (b :parts) 1) :tokens)) ") · "
                           (format/format-token-count (history "tokens")) " history (" (length units) " turn" (if (= 1 (length units)) "" "s")
                           " kept) · evictable: " (if (pos? evictable) (string evictable " turns") "none"))
            "context" data})))))
