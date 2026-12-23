# format.janet -- the small text authorities the shell's lanes share:
# clocks, elapses, token counts, the model identity label.
#
# SPDX-License-Identifier: MIT
#
# Gathered from upstream's lib/text.lisp (one-line, iso-universal),
# tui/transcript/ingest.lisp (iso-8601-ms, format-clock-minute, local-date,
# since-ms, format-turn-elapsed, format-cache-hit-percent), tui/frame.lisp
# (format-token-count), tui/paint.lisp (status-identity-label) and
# engine/provider.lisp (provider-said), so the transcript, the bar and the
# header cannot spell one number two ways.  Epoch milliseconds are Unix
# milliseconds here (upstream counts from the CL epoch).

(import ../util)
(import ../json)
(import ../verbs)
(import ../term/width)

(defn text?
  "S when it is a non-blank string, else nil (upstream's json-value :text)."
  [s]
  (when (and (bytes? s) (not (empty? (string/trim s)))) (string s)))

(defn iso-8601-ms
  "Unix milliseconds for an ISO-8601 UTC string, or nil."
  [value]
  (when (and (bytes? value) (>= (length value) 19))
    (try
      (let [n |(scan-number (string/slice value $0 $1))
            secs (os/mktime {:year (n 0 4) :month (dec (n 5 7)) :month-day (dec (n 8 10))
                             :hours (n 11 13) :minutes (n 14 16) :seconds (n 17 19)})
            frac (if (and (> (length value) 22) (= (in value 19) 46)) (n 20 23) 0)]
        (+ (* 1000 secs) frac))
      ([_] nil))))

(defn format-clock-minute
  "EPOCH-MS as the operator's wall clock, `11:29 AM'."
  [epoch-ms]
  (def d (os/date (math/floor (/ epoch-ms 1000)) true))
  (def h12 (% (d :hours) 12))
  (string/format "%d:%02d %s" (if (zero? h12) 12 h12) (d :minutes) (if (< (d :hours) 12) "AM" "PM")))

(def weekday-names ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"])


(defn local-date
  "[key words]: EPOCH-SECONDS's date on the operator's clock, as [year month
  day] and as `Wed 14 Oct'."
  [epoch-seconds]
  (def d (os/date epoch-seconds true))
  [[(d :year) (inc (d :month)) (inc (d :month-day))]
   (string (weekday-names (d :week-day)) " " (inc (d :month-day)) " " (util/month-names (d :month)))])

(defn day-heading
  "The heading over a day's rows -- the sessions list's, /tree's: Today,
  Yesterday, else Mon 13 Oct, for epoch MS against NOW-MS."
  [ms now-ms]
  (defn day [ms] (local-date (math/floor (/ ms 1000))))
  (def [date words] (day ms))
  (cond (deep= date (first (day now-ms))) "Today"
        (deep= date (first (day (- now-ms 86400000)))) "Yesterday"
        words))

(defn format-clock-stamp
  "EPOCH-MS as a message's clock: `11:29 AM' on NOW-MS's day (default now),
  `Mon 14 Dec, 4:07 AM' on an earlier or later one."
  [epoch-ms &opt now-ms]
  (def day (local-date (math/floor (/ epoch-ms 1000))))
  (if (= (day 0) ((local-date (math/floor (/ (or now-ms (* 1000 (os/time))) 1000))) 0))
    (format-clock-minute epoch-ms)
    (string (day 1) ", " (format-clock-minute epoch-ms))))

(defn age-ago
  "How long ago AT was, ISO-8601 or Unix milliseconds: `just now', `12m
  ago', `3h ago', `2d ago'; empty when AT reads as no time."
  [at]
  (def ms (cond (number? at) at (string? at) (iso-8601-ms at)))
  (if ms
    (let [s (max 0 (math/floor (- (os/time) (/ ms 1000))))]
      (cond (< s 60) "just now" (< s 3600) (string (div s 60) "m ago") (< s 86400) (string (div s 3600) "h ago")
            (string (div s 86400) "d ago")))
    ""))

(defn when-said
  "ISO-8601 AT on the operator's clock, `Mon 14 Dec, 3:21 AM (12m ago)'; AT
  itself when it reads as no time."
  [at]
  (if-let [ms (and (string? at) (iso-8601-ms at))]
    (string ((local-date (math/floor (/ ms 1000))) 1) ", " (format-clock-minute ms) " (" (age-ago at) ")")
    (string (or at ""))))

(defn now-seconds "The monotonic clock, seconds." [] (os/clock :monotonic))

(defn since-ms
  "Milliseconds from the monotonic stamp START (seconds) to NOW, never negative."
  [start &opt now]
  (max 0 (math/trunc (* 1000 (- (or now (os/clock :monotonic)) start)))))

(def format-turn-elapsed "An elapse: `N.Ns', `Nm SSs' or `Nh MMm'." util/elapsed-text)

(defn format-token-count
  "Compact token count: plain below 1000, tenth-precision k to a million,
  M to a billion, B past it, a trailing .0 dropped."
  [value]
  (def v (or value 0))
  (defn tenths-of [unit suffix]
    (def tenths (math/floor (/ (+ (* v 10) (math/floor (/ unit 2))) unit)))
    (string (math/floor (/ tenths 10)) (if (pos? (% tenths 10)) (string "." (% tenths 10)) "") suffix))
  (cond (< v 1000) (string/format "%d" v)
        (< v 999950) (tenths-of 1000 "k")
        (< v 999950000) (tenths-of 1000000 "M")
        (tenths-of 1000000000 "B")))

(defn usd-text
  "VALUE in dollars as a reader counts them: cents, a tenth of one under a
  cent, '<$0.001' for less that was spent; a dash for no price."
  [v]
  (cond (not (number? v)) "-"
        # Spent, though under a tenth of a cent: never "$0.000", which reads as free.
        (and (pos? v) (< v 0.001)) "<$0.001"
        # Rounded first: 0.00996 is "$0.01", never "$0.010" beside it.
        (< (math/round (* v 1000)) 10) (string/format "$%.3f" v)
        (string/format "$%.2f" v)))

(defn- centi-percent-text
  "CENTI hundredths of a percent as a share reads: one decimal below 99%,
  two at or above. SHORT, a share short of the whole, never reads 100%."
  [centi short]
  (def centi (if (and short (>= centi 10000)) 9999 (min 10000 (max 0 centi))))
  (def tenths (math/floor (/ (+ centi 5) 10)))
  (if (>= tenths 990)
    (string/format "%d.%02d%%" (math/floor (/ centi 100)) (% centi 100))
    (string/format "%d.%d%%" (math/floor (/ tenths 10)) (% tenths 10))))

(defn share-percent
  "SHARE, a fraction of one, as a percent (half-up, as centi-percent-text
  reads it); a dash for no number."
  [share]
  (if (number? share)
    (centi-percent-text (math/floor (+ 0.5 (* share 10000))) (< share 1))
    "-"))

(defn format-cache-hit-percent
  "Cache reads over all the input sent -- uncached input, cache reads and
  cache writes (WRITES, written fresh, are none of the cache's answer) --
  half-up: one decimal below 99%, two at or above, never 100% while any
  input was fresh."
  [input cached &opt writes]
  (def cached (or cached 0))
  (def whole (+ (or input 0) cached (or writes 0)))
  (centi-percent-text (if (zero? whole) 0 (math/floor (/ (+ (* cached 10000) (math/floor (/ whole 2))) whole)))
                      (< cached whole)))

(defn- model-names-provider? [provider model-id]
  (def end (length provider))
  (and (pos? end) (< end (length model-id))
       (= (string/ascii-lower provider) (string/ascii-lower (string/slice model-id 0 end)))
       (truthy? (string/find (string/slice model-id end (inc end)) "-/._:"))))

(defn status-identity-label
  "`provider/model', the model alone when the provider is empty, unknown,
  spelled in a slashed id or leading it; nil when both are absent."
  [provider model-id]
  (def p (text? (and provider (string/trim (string provider) " \t"))))
  (def m (text? (and model-id (string/trim (string model-id) " \t"))))
  (cond (nil? m) p
        (or (nil? p) (= "unknown" (string/ascii-lower p)) (string/find "/" m) (model-names-provider? p m)) m
        (string p "/" m)))

(defn status-identity-with-effort
  "The identity label plus ` (effort)'."
  [provider model-id effort]
  (when-let [lbl (status-identity-label provider model-id)]
    (if (text? effort) (string lbl " (" effort ")") lbl)))

(defn http-said
  "TEXT, an error, with the web page, the XML or the nothing a server sent
  after its `HTTP 502:' put in words: the status's name and what the page's
  title, or the XML's message, says.  Any other TEXT is itself."
  [text]
  (def page '(> 0 (* "<" (+ "!doctype" "!--" "html" "head" "body" "title" "center" "h1" "?xml" "error"))))
  (def head '(* "HTTP " (number (3 :d)) ":" (any :s)))
  (def [at status from] (or (peg/match ~(* (any (if-not (+ ,head "\n") 1)) ($) ,head ($)) text) []))
  (def body (and status (string/trimr (string/ascii-lower (string/slice text from)))))
  (def none (index-of body ["" "{}" "[]" "null"]))
  (if (or none (and body (peg/match page body)))
    (let [html (not (peg/match '(+ "<?xml" "<error") body))
          said (fn [tag]
                 (def [a b] (or (peg/match ~(* (thru (* "<" ,tag (+ ">" (* :s (thru ">"))))) ($) (to (+ "<" -1)) ($)) body) [0 0]))
                 (text? (util/one-line (util/xml-unescaped (string/slice text (+ from a) (+ from b))) :cap 120)))
          title (or (some said (if html ["title"] ["message" "title" "code"])) "")
          name (util/http-reasons status)]
      (string (string/slice text 0 at) "HTTP " status (if name (string " " name) "")
              (cond (not (empty? title))
                    # Most say the status and its name again.
                    (if (and name (string/has-suffix? (string/ascii-lower name) (string/ascii-lower title))
                             (<= (length title) (+ 6 (length name)))) ""
                      (string ": " title))
                    (or none (not html)) ", with no message"
                    ", with a web page for a message")))
    text))

(defn- json-said
  "The sentence in DETAIL, an error's JSON body or its head; nil for none."
  [detail]
  (def parsed (try (json/decode detail) ([_] nil)))
  (or (and (dictionary? parsed)
           (or (text? (get-in parsed ["error" "message"])) (text? (parsed "message"))
               (text? (parsed "error")) (text? (parsed "detail"))))
      (when-let [m (peg/match ~(* (any (if-not "\"message\"" 1)) "\"message\"" (any :s) ":" (any :s) "\""
                                   (<- (any (+ (* "\\" 1) (if-not "\"" 1)))) (? (<- "\"")))
                              (or detail ""))]
        (string (peg/replace-all ~(* "\\" (<- 1)) (fn [_ c] (if (string/find c "nrt") " " c)) (m 0))
                (if (get m 1) "" "…")))))

(defn provider-said
  "The provider's own sentence in DETAIL, the head of an error body, else
  DETAIL itself, a page or nothing in words (http-said)."
  [detail]
  (def worded (and detail (http-said detail)))
  (or (when (not= worded detail) worded) (json-said detail) detail))

(def- terminal-escape
  ~(+ (* "\e[" (any (range "0?")) (any (range " /")) (range "@~"))
      (* "\e]" (any (if-not (+ "\a" "\e\\") 1)) (+ "\a" "\e\\" -1))
      (* "\e" (? (range " ~")))
      (* "\xC2" (range "\x80\x9F"))))

(defn plain-error-text
  "TEXT with its terminal escapes and control bytes gone (a tab kept, a CR
  read as a line break), trailing blanks trimmed: what an error says."
  [text]
  (def t (peg/replace-all terminal-escape "" (string/replace-all "\r\n" "\n" (string (or text "")))))
  (string/trimr (string/join (seq [b :in t :when (or (>= b 32) (= b 9) (= b 10) (= b 13))]
                               (if (= b 13) "\n" (if (= b 127) "" (string/from-bytes b)))) "")))

(defn- unpictured
  "TEXT with the Control Pictures ui/text's display-text writes read back
  as the controls they stand for, one for C1 dropped."
  [text]
  (peg/replace-all ~(* "\xE2\x90" (<- (+ (range "\x80\x9F") "\xA1" "\xA6")))
                   (fn [_ [b]] (case b 0xA1 "\x7F" 0xA6 "" (string/from-bytes (- b 0x80))))
                   text))

(defn session-name
  "NAME as a session's name: one line without the terminal escapes and
  control bytes a paste may carry, or their pictures, as the composer holds
  them, of at most 64 characters: [NAME CUT], as util/clip-words cuts."
  [name]
  (util/clip-words (plain-error-text (unpictured name)) 64))

(defn unseen-name
  "Why NAME, typed as a session's name, is none: something was typed and
  nothing of it shows.  Nil for one that shows, and for an empty one, which
  gives the name up."
  [name]
  (def shown (util/plain-spaced (plain-error-text (unpictured name))))
  # A soft hyphen, the braille blank and the Hangul fillers take a column and draw nothing in it.
  (def drawn (peg/replace-all '(+ "\u00ad" "\u2800" "\u115f" "\u3164" "\uffa0") "" shown))
  (when (and (not (util/blank? name)) (all |(zero? (first (width/glyph-at $ 0))) (width/glyphs (string/trim drawn))))
    "that name has nothing to show: type one"))

(defn- stack-context?
  "Whether LINE (raw, its indent kept) is a trace's context rather than what
  went wrong: indented (Janet's `  in f [file] on line N', a Python frame),
  a `Traceback' head, a `File \"x\", line N' frame, a `---->' pointer, a
  JavaScript `at f (file:1:2)'."
  [line]
  (def t (string/triml line))
  (or (string/has-prefix? " " line) (string/has-prefix? "\t" line)
      (string/has-prefix? "Traceback " t) (string/has-prefix? "---->" t)
      (and (string/has-prefix? "File " t) (truthy? (string/find ", line " t)))
      (truthy? (peg/match ~(* "at " (thru "(") (thru ":") :d+ (? (* ":" :d+)) ")" -1) t))))

(defn- cut-bytes
  "TEXT cut to at most CAP bytes on a codepoint boundary, ending in …."
  [text cap]
  (if (<= (length text) cap)
    text
    (string (string/trimr (util/clip-utf8 text (max 0 (- cap 3)))) "…")))

(defn error-summary
  "[line hidden] for an error's TEXT: the one line that says what went
  wrong and how many other lines it stands for.  A one-line error is that
  line as it is, hidden 0.  Of several lines: Janet's `error: …' line,
  else the provider's own sentence in a JSON body, else -- as prime
  reads it -- the first line, or past a trace (or with TAIL, for a tool's
  output, where the failure comes last) the last line that is not the
  trace's context; blanks collapsed, escapes and control
  bytes stripped, cut to CAP bytes (160) with an ellipsis.  A web page a
  server sent is said in words (http-said), every line of it hidden.
  With TAIL, the count the output opens with is no line of it, and the
  `[exit 2]' it ends on follows the line it is the code of (` · exit 2')."
  [text &named cap tail]
  (def plain (let [t (plain-error-text text)] (if tail (util/without-text-header t) t)))
  (def lines (filter |(not (empty? (string/trim $))) (string/split "\n" plain)))
  (def exit (when (and tail (> (length lines) 1))
              (when-let [[code] (peg/match '(* "[exit " (<- (* (? "-") :d+)) "]" -1) (last lines))]
                (array/pop lines)
                (string " · exit " code))))
  # A call's own error, where it raised one, is all from its line on: a page
  # or a JSON body printed above it is output, not what went wrong.
  (def raised (when tail (find-index |(string/has-prefix? "ERROR in form " $) lines)))
  (def own (if raised (string/join (array/slice lines raised) "\n") plain))
  (def worded (if (and tail (not raised)) own (http-said own)))
  (def n (length lines))
  (def picked (if (<= n 1) (string/trim (or (first lines) ""))
                (or (find |(string/has-prefix? "error: " (string/triml $)) lines)
                    (json-said own)
                    (and (or tail (some stack-context? lines)) (find |(not (stack-context? $)) (reverse lines)))
                    (first lines))))
  # A line of output may be a page of its own.
  (def said (if tail (http-said picked) picked))
  (def [line hidden]
    (cond
      # A page is behind the click; an empty answer has nothing there.
      (not= worded own) [worded (if (string/find "<" own) n (dec n))]
      (not= said picked) [said n]
      (<= n 1) [picked 0]
      [(cut-bytes (util/one-line picked) (or cap 160)) (dec n)]))
  [(string line (or exit "")) hidden])

(defn content-text
  "The text of a message content: a string, or the text parts of a part array."
  [content]
  (cond (bytes? content) (string content)
        (indexed? content)
        (string/join (seq [p :in content :when (and (dictionary? p) (= "text" (p "type")) (bytes? (p "text")))] (p "text")) "")
        ""))

(defn fact-message-content
  "Assistant text from a turn.assistant_message_completed PAYLOAD, nil when
  nothing deliverable."
  [payload]
  (def m (and (dictionary? payload) (payload "message")))
  (def t (if (bytes? m) m (and (dictionary? m) (content-text (m "content")))))
  (when (and (bytes? t) (pos? (length t))) t))

(def- reply-cuts
  "The stop reasons that say a reply was ended before the model was done
  with it, on every wire, by what ended it."
  {"max_tokens" :limit "length" :limit "MAX_TOKENS" :limit "max_output_tokens" :limit
   "model_context_window_exceeded" :window
   "content_filter" :filter "SAFETY" :filter "RECITATION" :filter "BLOCKLIST" :filter
   "PROHIBITED_CONTENT" :filter "SPII" :filter "IMAGE_SAFETY" :filter
   "refusal" :refusal
   "incomplete" :early "error" :early "network_error" :early "insufficient_system_resource" :early
   "MALFORMED_FUNCTION_CALL" :early "OTHER" :early})

(defn reply-cut-kind
  "What ended a reply that stopped on STOP-REASON early -- :limit, :window,
  :filter, :refusal or :early -- or nil when it ended by itself."
  [stop-reason]
  (get reply-cuts stop-reason))

(defn reply-cut-text
  "What to tell the reader of a reply that ended on STOP-REASON after
  TOKENS of output, when that cut it short; nil when it ended by itself."
  [stop-reason &opt tokens]
  (case (reply-cut-kind stop-reason)
    :limit (string "Cut off at the output limit"
                   (if (and (number? tokens) (pos? tokens)) (string " (" (util/grouped tokens) " " (util/plural-word tokens "token") ")") "")
                   ": ask it to continue")
    :window "Cut off because the context is full: /evict makes room, then ask it to continue"
    :filter "Stopped by the provider's content filter"
    :refusal "The model declined to answer"
    :early (string "Cut off by the provider (" stop-reason "): ask it to continue")))

(def empty-reply-text "What a turn that ended with nothing said and nothing done reads." "The model sent an empty reply")

(defn wake-words
  "A wake input's bare head, `eval 2 exited: exited', as the transcript says
  it: `exec 2 finished' (its end said once, named as /execs names it); any
  other head as it stands."
  [bare]
  (def m (peg/match ~(* "eval " (<- :d+) " exited: " (<- (some 1))) bare))
  (if m (string "exec " (m 0) " " (case (m 1) "exited" "finished" (m 1))) bare))

(defn report-text
  "FACTS (a health report's: label, detail, tone, remedy) as the block a
  report prints: each label padded to the widest, its detail, and a
  problem's remedy."
  [facts]
  (def width (max 0 ;(map |(length ($ "label")) facts)))
  (string/join (seq [f :in facts]
                 (string (f "label") (string/repeat " " (- width (length (f "label")))) "  " (f "detail")
                         (if (and (f "remedy") (not= "ok" (f "tone"))) (string " — " (f "remedy")) "")))
               "\n"))

# A new cell's sentence, which /cells new starts in the composer and a
# room's /cells new quotes.

(defn cell-sentence
  "The sentence a new cell starts from: `Make a cell that ', NAME and WHAT
  it does in it when given; a NAME of several words in quotes, so the
  sentence still reads.  WHAT goes on mid-sentence: a first word typed
  capitalised (`Watch disk space', `A daily summary') loses its capital,
  one with more capitals (`PR', `GitHub') or the pronoun `I' keeps them."
  [&opt name what]
  (def what (or what ""))
  (def opener (peg/match ~(* (+ (* (range "AZ") (some (if-not (+ (range "AZ") " ") 1))) "A") (+ " " -1)) what))
  (string "Make a cell " (if name (string "named " (if (string/find " " name) (verbs/curly name) name) " ") "")
          "that " (if opener (string (string/ascii-lower (string/slice what 0 1)) (string/slice what 1)) what)))

(defn new-cell-words
  "WORDS after /cells new, the shell's and a room's alike, as [NAME WHAT]:
  one word names the cell, and so does a quoted phrase (\"My Cell\" or
  “My Cell”, what follows it saying what it does) or up to three words
  each capitalised (My Cell); else the words say what it does.  Quotes
  round nothing name no cell and say nothing of it."
  [words]
  (def w (string/trim (or words "")))
  (def parts (string/split " " w))
  (def quoted (peg/match ~(+ (* "\"" (<- (some (if-not "\"" 1))) "\"" (any " ") (<- (any 1)))
                             (* "“" (<- (some (if-not "”" 1))) "”" (any " ") (<- (any 1)))) w))
  (cond (util/blank? (util/unquoted w)) [nil nil]
        quoted [(string/trim (quoted 0)) (if (empty? (quoted 1)) nil (quoted 1))]
        (not (string/find " " w)) [w nil]
        (and (<= (length parts) 3) (all |(peg/match ~(range "AZ") $) parts)) [w nil]
        [nil w]))
