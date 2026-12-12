# relief.janet -- how a live turn relieves its window within itself, and
# the one recovery step a context rejection takes.
#
# SPDX-License-Identifier: MIT
#
# Port of context.lisp's live-relief-plan, soft-relief-plan,
# live-relief-fields and evict-context-one-step.  A live turn is never
# evicted whole: past the trigger with the older turns gone, or under it
# past the soft ceiling, its settled rounds -- all but the newest
# context/live-whole-rounds -- have their long tool results thinned, oldest
# first; past that its oldest rounds go, never its opening ask and never
# its newest round.  One turn.context.evicted fact says where each watermark
# stands, cumulative, and the replay folds it (context.janet's fragments).
# A slot (slot.janet): context.janet resolves it the first time a turn needs
# relief.

(import ./store)
(import ./context)
(import ./provider)

(def live-whole-rounds context/live-whole-rounds)
(def turn-eviction-kind context/turn-eviction-kind)
(def thin-result? context/thin-result?)
(def thinned-result-text context/thinned-result-text)
(def estimate-tokens context/estimate-tokens)

(defn- live-rounds
  "Turn TID's retained rounds as @[start whole bare thin messages], oldest
  first, and its newest relief payload: a round opens at an assistant
  message and holds what follows it until the next.  WHOLE is its estimate,
  BARE without its reasoning, THIN with its long results thinned too."
  [st sid tid]
  (def rounds @[])
  (var relief nil)
  (each e (store/session-events st sid)
    (when (= tid (e "turn_id"))
      (def p (or (e "payload") {}))
      (case (e "type")
        turn-eviction-kind (set relief p)
        "turn.assistant_message_completed"
        (let [blocks (or (p "blocks") [])
              whole (estimate-tokens blocks)
              bare (estimate-tokens (filter |(not= "thinking" ($ "type")) blocks))]
          (array/push rounds @[(e "seq") whole bare bare 1]))
        "turn.tool_result"
        (when-let [r (last rounds)]
          (def text (string (p "result")))
          (def whole (estimate-tokens text))
          (+= (r 1) whole)
          (+= (r 2) whole)
          (+= (r 3) (if (thin-result? text) (estimate-tokens (thinned-result-text text (e "seq"))) whole))
          (++ (r 4)))
        "turn.input_committed"
        (when-let [r (last rounds)]
          (def whole (estimate-tokens (or (p "content") [])))
          (each i [1 2 3] (+= (r i) whole))
          (++ (r 4))))))
  (def watermark (or (get relief "watermark") 0))
  [(filter |(> ($ 0) watermark) rounds) relief])

(defn- relief-payload
  "The turn.context.evicted payload that leaves retained ROUNDS with their
  oldest THIN thinned and their oldest DROP gone, cumulative over RELIEF,
  the turn's newest; nil when it moves neither watermark."
  [rounds relief thin drop reason]
  (def n (length rounds))
  (def before (or (get relief "watermark") 0))
  (def thinned-before (or (get relief "thinned") 0))
  (when (and (< thin n) (< drop n))
    (def watermark (if (pos? drop) (dec ((rounds drop) 0)) before))
    (def thinned (max watermark thinned-before (if (pos? thin) (dec ((rounds thin) 0)) 0)))
    (when (or (> watermark before) (> thinned thinned-before))
      @{"watermark" watermark "thinned" thinned "reason" reason
        "evicted-start-sequence" (or (get relief "evicted-start-sequence") (when (pos? drop) ((rounds 0) 0)))
        "evicted-round-count" (+ (or (get relief "evicted-round-count") 0) drop)
        "evicted-message-count" (+ (or (get relief "evicted-message-count") 0)
                                   (sum (map |($ 4) (array/slice rounds 0 drop))))})))

(defn- thinned-count [rounds relief]
  (count |(<= ($ 0) (or (get relief "thinned") 0)) rounds))

(defn live-relief-plan
  "How live turn TID gives back OVER estimated tokens within itself: [thin
  drop], its oldest THIN retained rounds thinned and its oldest DROP gone,
  all but the newest live-whole-rounds thinned first; nil when it has fewer
  than two rounds."
  [st sid tid over]
  (def [rounds relief] (live-rounds st sid tid))
  (def n (length rounds))
  (when (>= n 2)
    (def thinned (thinned-count rounds relief))
    (var thin-to (max thinned (- n live-whole-rounds)))
    (var drop 0)
    (defn recovered []
      (sum (seq [i :range [0 n] :let [r (rounds i)]]
             (- (r 1) (cond (< i drop) 0 (< i thin-to) (r 3) (r 2))))))
    # one round at the least, so the relief is a fact
    (while (and (< thin-to (dec n)) (or (= thin-to thinned) (< (recovered) over))) (++ thin-to))
    (while (and (< (recovered) over) (< drop (dec n))) (++ drop))
    # with nothing left to thin, the oldest round goes
    (when (and (= thin-to thinned) (zero? drop)) (set drop 1))
    [thin-to drop]))

(defn soft-relief-plan
  "How live turn TID gives back OVER estimated tokens with no round leaving:
  [thin 0], its oldest THIN rounds thinned, or nil when the rounds it may
  thin, all but the newest live-whole-rounds, give back less than LEAST --
  a relief rewrites the prompt cache from its first thinned round on, so
  one that gives back less is no relief."
  [st sid tid over least]
  (def [rounds relief] (live-rounds st sid tid))
  (def n (length rounds))
  (def cap (- n (max 1 live-whole-rounds)))
  (when (pos? cap)
    (def thinned (thinned-count rounds relief))
    (var thin-to thinned)
    (var recovered (sum (seq [i :range [thinned n] :let [r (rounds i)]] (- (r 1) (r 2)))))
    (while (and (< thin-to cap) (or (= thin-to thinned) (< recovered over)))
      (def r (rounds thin-to))
      (+= recovered (- (r 2) (r 3)))
      (++ thin-to))
    (when (and (> thin-to thinned) (>= recovered least))
      [thin-to 0])))

(defn record-relief
  "Record the relief PLAN ([thin drop]) of live turn TID of SID for REASON:
  one turn.context.evicted fact.  Returns its payload, or nil when the plan
  moves nothing."
  [st sid tid plan reason]
  (def [rounds relief] (live-rounds st sid tid))
  (when-let [p (and plan (relief-payload rounds relief (plan 0) (plan 1) reason))]
    (store/append st sid turn-eviction-kind p :turn-id tid)
    p))

(defn evict-one-step
  "One recovery eviction step after a provider's context rejection (or the
  governor's, REASON saying which): the oldest retained turn but the live
  one TID when one exists, else the live turn's rounds thinned while any
  but its newest live-whole-rounds is still whole, and half its retained
  rounds once none is.  Returns true when it moved anything."
  [st sid tid reason]
  (def step (take 1 (context/evict-for-budget st sid tid -1)))
  (if (not (empty? step))
    (do (context/record-eviction st sid step reason tid) true)
    (when tid
      (def [rounds relief] (live-rounds st sid tid))
      (def n (length rounds))
      (def thinned (thinned-count rounds relief))
      (def thin (max thinned (- n live-whole-rounds)))
      (truthy? (record-relief st sid tid
                              (if (> thin thinned) [thin 0] [thinned (max 1 (div n 2))])
                              reason)))))


(defn- tokens-text [v]
  (def v (or v 0))
  (defn tenths-of [unit suffix]
    (def tenths (math/floor (/ (+ (* v 10) (math/floor (/ unit 2))) unit)))
    (string (math/floor (/ tenths 10)) (if (pos? (% tenths 10)) (string "." (% tenths 10)) "") suffix))
  (cond (< v 1000) (string/format "%d" v) (< v 999950) (tenths-of 1000 "k") (tenths-of 1000000 "M")))

(def context-warning
  "What the model reads once its window crosses the eviction line: the
  size, the line, and the one call that moves first."
  "[context %s of %s, past the %d%% line: the next request evicts your oldest history unless it shrinks first. (context :drop SPANS :keep IDS :note TEXT) shrinks it in one call, and the note keeps what you still need. One warning until it shrinks.]")

(defn govern-past
  "govern's arm past a line (context/govern): EST, the request's
  calibrated estimate, is past the trigger of WINDOW, or under it past the
  soft ceiling."
  [st sid tid t system head tools live window est]
  (do
    (def trigger (* window context/eviction-trigger-ratio))
    (def floor (* window context/eviction-floor-ratio))
    # the plans below count chars/4, the line and the floor the server's tokens
    (def ratio (context/estimate-ratio (get t "provider") (get t "model")))
    (def fixed (provider/estimate-tokens system [] tools))
    (cond
      (and (> est trigger) live tid (not (live :context-warned)) (<= est window))
      (do (store/append st sid context/prompt-kind
                        @{"text" (string/format context-warning (tokens-text (math/round est)) (tokens-text window)
                                                (math/round (* 100 context/eviction-trigger-ratio)))}
                        :turn-id tid)
          (put live :context-warned true)
          :warned)
      (> est trigger)
      (let [out (context/evict-for-budget st sid tid (- (/ floor ratio) fixed))
            evicted (context/record-eviction st sid out "budget_fill" tid)
            after (if evicted (context/prompt-estimate st sid t system head tools) est)
            relieved (when (> after trigger)
                       (record-relief st sid tid (live-relief-plan st sid tid (/ (- after floor) ratio)) "budget_fill"))]
        (cond evicted :evicted relieved :relieved))
      (do
        (when live (put live :context-warned nil))
        (when-let [ceiling (context/soft-ceiling)]
          (when (and tid (< ceiling est trigger))
            (def soft-floor (* ceiling (context/soft-floor-ratio)))
            (when (record-relief st sid tid (soft-relief-plan st sid tid (/ (- est soft-floor) ratio) (/ (- ceiling soft-floor) ratio))
                                 "soft_ceiling")
              :relieved)))))))


# --- the provider's verdict

(def overflow-needles
  "What a 400's detail says when the request was over the model's window."
  ["context" "prompt is too long" "input token count"])

(defn overflow-error?
  "Whether provider error ERR (a {:provider-error :status} table) is the
  provider's context rejection: a 413, or a 400 (or an in-stream error
  with no status) whose detail names one of overflow-needles."
  [err]
  (when (dictionary? err)
    (def status (err :status))
    (def detail (string/ascii-lower (string (or (err :provider-error) ""))))
    (or (= status 413)
        (and (or (= status 400) (and (nil? status) (not (err :transport)))) (err :provider-error)
             (truthy? (some |(string/find $ detail) overflow-needles))))))

(defn observe-window-rejection
  "Record that T's model rejected a request estimated at ESTIMATE tokens as
  over its window: a ceiling, never below a proven floor.  A floor over the
  declared window that this rejection falls beneath is withdrawn first.  An
  operator's window learns nothing."
  [st t estimate]
  (def [declared operator] (context/prior-window t))
  (when (and (string? (get t "provider")) (string? (get t "model")) (context/positive-integer estimate) (not operator))
    (var [floor _] (context/window-observation st t))
    (when (and floor declared (> floor declared) (< estimate floor)) (set floor nil))
    (store/state-put st context/observations-key (context/observation-key t)
                     @{"floor" floor "ceiling" (max estimate (or floor 0))})))

(defn overflow-step
  "One recovery step after provider error ERR when it is the provider's
  context rejection (context/overflow-step)."
  [st sid tid t err system messages tools]
  (when (overflow-error? err)
    (observe-window-rejection st t (max 1 (context/request-estimate t system messages tools)))
    (evict-one-step st sid tid "provider_rejected")))
