# fades.janet -- a place's fade: what holds a place of the transcript
# coming up over the canvas, all at once or a token at a time, and what
# stood there before it going out first; and the glints' arrival stamps.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/transcript/display.lisp's fade (make-fade, fade-fall,
# fade-on, fade-rise, fade-light, fade-settled-p, fade-to), of groups.lisp's
# +words-fade-ms+, +thought-fade-ms+, the thought's token step and sweep,
# and of cards.lisp's stamp-glints.  Times are the monotonic clock in
# milliseconds.  Places fade only while the render scope says a terminal
# paints (:fades); a test lays out what the state holds now.

(def words-fade-ms
  "How quickly, out and then in, a turn's words give their place to newer
  ones: quickly enough to read a fast model."
  [150 250])

(def thought-fade-ms
  "How quickly, out and then in, a finished thought gives the place under
  the live bar to the next."
  [100 150])

(def thought-token-step-ms
  "Milliseconds between one token of a finished thought starting to come up
  and the next: it arrives a word at a time, faster than it is read."
  15)

(def thought-sweep-ms
  "The longest the tokens of a thought take to start coming up, first to
  last: a long one steps faster rather than taking longer."
  450)

(defn now-ms "The monotonic clock in milliseconds." [] (math/floor (* 1000 (os/clock :monotonic))))

(defn make-fade
  "One place's fade: SHOWN the thing that holds it, coming up over IN
  milliseconds (what it took the place from going out over OUT first) --
  all at once, or with STEP, its TOKENS one after another."
  [shown out in &named step tokens at]
  @{:shown shown :leaving nil :from 100 :at (or at (now-ms)) :out out :in in
    :step (or step 0) :tokens (or tokens 1)})

(defn fade-fall
  "Milliseconds what is leaving FADE's place takes to go out: OUT from all
  of its light, less from less."
  [fade]
  (if (fade :leaving) (math/ceil (/ (* (fade :out) (fade :from)) 100)) 0))

(defn fade-on
  "What FADE's place shows at NOW: what is leaving, while it goes out, then
  what holds it."
  [fade &opt now]
  (def now (or now (now-ms)))
  (if (and (fade :leaving) (< (- now (fade :at)) (fade-fall fade))) (fade :leaving) (fade :shown)))

(defn fade-rise "Milliseconds what holds FADE's place takes to come all the way up." [fade]
  (+ (fade :in) (* (fade :step) (max 0 (dec (fade :tokens))))))

(defn fade-light
  "How much of its light, in percent, ITEM stands at in FADE's place at NOW:
  the whole of it, or its TOKENth token when its tokens come up one by one."
  [fade item &opt now token]
  (def now (or now (now-ms)))
  (def ms (- now (fade :at)))
  (if (and (fade :leaving) (= item (fade :leaving)))
    (max 0 (- (fade :from) (math/floor (/ (* 100 ms) (max 1 (fade :out))))))
    (let [up (max 0 (- ms (fade-fall fade)))]
      (min 100 (if token
                 (math/floor (/ (* 100 (max 0 (- up (* token (fade :step))))) (max 1 (fade :in))))
                 (math/floor (/ (* 100 up) (max 1 (fade-rise fade)))))))))

(defn fade-settled? "Whether FADE's place stands still at NOW." [fade &opt now]
  (>= (- (or now (now-ms)) (fade :at)) (+ (fade-fall fade) (fade-rise fade))))

(defn fade-to
  "Hand FADE's place to ITEM at NOW: what it shows goes out first, from the
  light it had come up to; what is already going out keeps going.  FADE."
  [fade item &opt now]
  (def now (or now (now-ms)))
  (unless (= item (fade :shown))
    (def on (fade-on fade now))
    (unless (and (fade :leaving) (= on (fade :leaving)))
      (put fade :from (fade-light fade on now))
      (put fade :leaving on)
      (put fade :at now))
    (put fade :shown item))
  fade)

(def- turn-words @{})

(defn turn-words-fade
  "The fade of the place a running TURN's words stand in, handed to ROW,
  the newest of them: created the first time a live turn's words are laid
  out, nil for history (a turn met ended never fades)."
  [turn row live]
  (when turn
    (def fade (turn-words turn))
    (cond fade (do (fade-to fade row) fade)
          live (let [f (make-fade row (words-fade-ms 0) (words-fade-ms 1))] (put turn-words turn f) f))))

(defn forget-turn-words "Let TURN's place go once it stands still after the turn ended." [turn]
  (when-let [f (turn-words turn)]
    (when (fade-settled? f) (put turn-words turn nil))))

(def- thought-fades (table/weak-keys 64))

(defn thought-fade
  "The fade of finished thought ROW's folded line, its TOKENS coming up a
  step apart (the sweep caps the steps): created the first time it is laid
  out finished while its turn LIVE runs, nil for history."
  [row tokens live]
  (or (thought-fades row)
      (when live
        (def step (min thought-token-step-ms (math/floor (/ thought-sweep-ms (max 1 tokens)))))
        (def f (make-fade row (thought-fade-ms 0) (thought-fade-ms 1) :step step :tokens tokens))
        (put thought-fades row f)
        f)))

(def- glint-stamps (table/weak-keys 64))

(defn stamp-glints
  "Give each chip of message ROW's LLINES the time it arrived (its span's
  :glint): one first laid out while ROW is arriving arrived then, and a
  glint crosses it once; one a finished row held, never.  A chip is known by
  its place among ROW's chips, which a stream only ever adds to."
  [row llines]
  (def stamps (or (glint-stamps row) (let [a @[]] (put glint-stamps row a) a)))
  (def now (if (or (row :hydrated) (row :voided)) nil (now-ms)))
  (var count 0)
  (each line llines
    (each span (or (line :spans) [])
      (when (= :chip (span :ground))
        (when (>= count (length stamps)) (array/push stamps now))
        (put span :glint (stamps count))
        (++ count))))
  llines)
