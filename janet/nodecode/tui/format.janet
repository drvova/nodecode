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

(import ../json)

(defn text?
  "S when it is a non-blank string, else nil (upstream's json-value :text)."
  [s]
  (when (and (bytes? s) (not (empty? (string/trim s)))) (string s)))

(defn one-line
  "VALUE as one line: runs of blanks collapsed to one space, trimmed; with
  CAP a longer line is cut to CAP - 1 bytes and ELLIPSIS."
  [value &named cap ellipsis]
  (def text (cond (bytes? value) (string value) (nil? value) "" (string value)))
  (def words (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (string/replace-all "\r" " " (string/replace-all "\n" " " (string/replace-all "\f" " " text)))))))
  (def line (string/join words " "))
  (if (and cap (> (length line) cap))
    (string (string/slice line 0 (max 0 (dec cap))) (or ellipsis "..."))
    line))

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
(def month-names ["Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"])

(defn local-date
  "[key words]: EPOCH-SECONDS's date on the operator's clock, as [year month
  day] and as `Wed 14 Oct'."
  [epoch-seconds]
  (def d (os/date epoch-seconds true))
  [[(d :year) (inc (d :month)) (inc (d :month-day))]
   (string (weekday-names (d :week-day)) " " (inc (d :month-day)) " " (month-names (d :month)))])

(defn now-seconds "The monotonic clock, seconds." [] (os/clock :monotonic))

(defn since-ms
  "Milliseconds from the monotonic stamp START (seconds) to NOW, never negative."
  [start &opt now]
  (max 0 (math/trunc (* 1000 (- (or now (os/clock :monotonic)) start)))))

(defn format-turn-elapsed
  "An elapse: `N.Ns' under a minute, `Nm SSs' under an hour, `Nh MMm' beyond."
  [elapsed-ms]
  (def total (math/floor (/ elapsed-ms 1000)))
  (cond (< total 60) (string/format "%d.%ds" total (math/floor (/ (% elapsed-ms 1000) 100)))
        (< total 3600) (string/format "%dm %02ds" (math/floor (/ total 60)) (% total 60))
        (string/format "%dh %02dm" (math/floor (/ total 3600)) (math/floor (/ (% total 3600) 60)))))

(defn format-token-count
  "Compact token count: plain below 1000, tenth-precision k to a million,
  tenth-precision M past it, a trailing .0 dropped."
  [value]
  (def v (or value 0))
  (defn tenths-of [unit suffix]
    (def tenths (math/floor (/ (+ (* v 10) (math/floor (/ unit 2))) unit)))
    (string (math/floor (/ tenths 10)) (if (pos? (% tenths 10)) (string "." (% tenths 10)) "") suffix))
  (cond (< v 1000) (string/format "%d" v)
        (< v 999950) (tenths-of 1000 "k")
        (tenths-of 1000000 "M")))

(defn format-cache-hit-percent
  "Cache reads over input plus cache reads, half-up: one decimal below 99%,
  two at or above."
  [input cached]
  (def cached (or cached 0))
  (def whole (+ (or input 0) cached))
  (def centi (if (zero? whole) 0 (min 10000 (math/floor (/ (+ (* cached 10000) (math/floor (/ whole 2))) whole)))))
  (def tenths (math/floor (/ (+ centi 5) 10)))
  (if (>= tenths 990)
    (string/format "%d.%02d%%" (math/floor (/ centi 100)) (% centi 100))
    (string/format "%d.%d%%" (math/floor (/ tenths 10)) (% tenths 10))))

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

(defn provider-said
  "The provider's own sentence in DETAIL, the head of an error body, else
  DETAIL itself."
  [detail]
  (def parsed (try (json/decode detail) ([_] nil)))
  (or (and (dictionary? parsed)
           (or (text? (get-in parsed ["error" "message"])) (text? (parsed "message"))
               (text? (parsed "error")) (text? (parsed "detail"))))
      (when-let [m (peg/match ~(* (any (if-not "\"message\"" 1)) "\"message\"" (any :s) ":" (any :s) "\""
                                   (<- (any (+ (* "\\" 1) (if-not "\"" 1)))) (? (<- "\"")))
                              (or detail ""))]
        (string (peg/replace-all ~(* "\\" (<- 1)) (fn [_ c] (if (string/find c "nrt") " " c)) (m 0))
                (if (get m 1) "" "…")))
      detail))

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
