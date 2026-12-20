# qa -- the section, the tool, /qa, the sender, the page and the notes.
#
# SPDX-License-Identifier: MIT
# Derived from nodecode-qa in the Nodecode cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-qa, MIT).
#
# What leaves this machine, and when, in one place.  Sharing is answered
# once, by hand in the config, and never asked again: qa.share is `weekly'
# or `never', and until it is either, the cell runs its local half only (the
# tool, the notes, the slash command) and sends nothing.  NODECODE_QA=0 in
# the environment turns every send off whatever the config says.
#
# The sender is one fiber that looks when the period has passed: a page
# folded at that moment, posted once, the cursor moved past it on 2xx; a
# refusal keeps the nonce and looks again in an hour.  There is no queue, no
# backoff ladder and no identity that follows the install: the nonce is
# minted per page and the collector forgets it in two weeks.
#
# Nothing here is instrumentation.  The engine already journals every
# provider round (turn.usage), retry and failover, every tool result and
# every turn's end into the log; the page is a fold over those facts after a
# cursor -- counts per provider and model, per tool, per failure class -- and
# the fold runs at the send, so nothing is queued and nothing can be lost.
#
# Two state rows on one pseudo session, "qa":
#   cursor  {"position", "since", "last_sent", "nonce"?, "stdio_offset"}
#   notes   {"notes": [{"id", "at", "tool", "symptom", "note", ...}]}
#
# Config, a top-level key:
#   "qa": {"share": "weekly", "url": "https://preview.nodecode.ai"}

(def tool-name "report_issue")
(def period-seconds "How often a page goes: once a week." (* 7 24 60 60))
(def retry-seconds "How long a refused page waits before the next try." (* 60 60))
(def post-timeout "Seconds one post may take, connect and read alike." 20)

(def state-session "The session id the cell's rows live on." "qa")
(def cursor-key "cursor")
(def notes-key "notes")
(def notes-kept "How many notes are kept; the oldest past it is dropped." 200)
(def note-length "The longest note kept, in characters." 280)
(def page-kind "What a page says it is; the collector reads the shape off this." "nodecode/weekly/1")
(def notes-kind "What a by-hand push of notes says it is." "nodecode/notes/1")
(def symptoms "What the model may say went wrong."
  ["timeout" "wrong_output" "refused" "schema_mismatch" "missing_capability" "other"])

(def unanswered
  "What /qa and /qa send say before qa.share has an answer: where it is answered."
  "not answered yet: weekly or never, as qa.share in config.jsonc")

(def settings "The section as started." @{:share nil :url nil :off-by-env false})

(def sender "The sender while it runs (:fiber, woken to stop by :chan), why the last send was refused (:last-error), and the POST a test replaces (:post)."
  @{:fiber nil :chan nil :last-error nil :post nil})

(defn- fail [& parts] (error (string ;parts)))
(defn- plural [n word] (string n " " word (if (= 1 n) "" "s")))

(defn iso-now
  "Now as UTC ISO-8601 with milliseconds."
  []
  (def t (os/clock :realtime))
  (string (os/strftime "%Y-%m-%dT%H:%M:%S" (math/floor t)) (string/format ".%03dZ" (% (math/floor (* 1000 t)) 1000))))

(defn iso-seconds
  "AT (ISO-8601) as epoch seconds, or nil."
  [at]
  (def m (and (string? at) (peg/match '(* (<- 4) "-" (<- 2) "-" (<- 2) "T" (<- 2) ":" (<- 2) ":" (<- 2)) at)))
  (when m
    (def [y mo d h mi s] (map scan-number m))
    (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds s})))

(defn duration-text
  "SECONDS as the shortest honest reading: 45s, 13m, 2h 13m, 3d 4h."
  [seconds]
  (def s (max 0 (math/round seconds)))
  (def d (div s 86400)) (def h (div (% s 86400) 3600)) (def m (div (% s 3600) 60))
  (cond (pos? d) (string d "d " h "h") (pos? h) (string h "h " m "m") (pos? m) (string m "m") (string s "s")))

# --- the rows -------------------------------------------------------------------

(defn read-row "The row under KEY, or nil." [key] (session-state-get state-session key))
(defn write-row [key object] (session-state-put state-session key object) object)

# --- crashes: the crash log's marker lines -------------------------------------
# The organism keeps an error that ended it in <store>.stdio.log, one
# `Unhandled <CLASS> in fiber ...' line ahead of its stack (crash.janet).
# The page counts those lines per class after the byte offset the cursor
# keeps; a log that shrank (rotated, removed) reads from its start again.

(defn stdio-log-path []
  (when-let [st (organism/state :store)] (string (st :path) ".stdio.log")))

(defn crash-lines
  "[TABLE END]: the marker lines' classes counted after byte OFFSET, and the
  byte the next read starts at."
  [offset]
  (def table @{})
  (def path (stdio-log-path))
  (def end (or (and path (os/stat path :size)) 0))
  (if (zero? end)
    [table 0]
    (let [start (if (<= offset end) offset 0)
          bytes (with [f (file/open path :rb)] (file/seek f :set start) (or (file/read f (- end start)) ""))]
      (each line (string/split "\n" bytes)
        (when (string/has-prefix? "Unhandled " line)
          (def from (length "Unhandled "))
          (def to (or (string/find " in " line from) (length line)))
          (def c (string/ascii-lower (string/slice line from to)))
          (put table c (inc (get table c 0)))))
      [table end])))

(defn cursor [] (read-row cursor-key))

(defn begin-cursor
  "The consent moment, written once: the pages start at the log's head now,
  and the first one is due a period from here.  Nothing before it is folded."
  []
  (write-row cursor-key @{"position" (log-head) "since" (iso-now) "last_sent" (iso-now)
                          "stdio_offset" (or (when-let [p (stdio-log-path)] (os/stat p :size)) 0)}))

(defn ensure-cursor [] (or (cursor) (begin-cursor)))

(defn fresh-nonce
  "Sixteen random bytes as hex: a page's only identity."
  []
  (string/join (map |(string/format "%02x" $) (os/cryptorand 16)) ""))

# --- the notes --------------------------------------------------------------------

(defn read-notes "Every kept note, newest first." [] (or (get (read-row notes-key) "notes") @[]))

(defn write-notes [notes] (write-row notes-key @{"notes" notes}) notes)

(defn keep-note
  "Keep one note the model left: newest first, the oldest past notes-kept
  dropped.  CTX names the session and the turn, whose model the note keeps."
  [tool symptom note &opt ctx]
  (def session (get ctx :session-id))
  (def info (when session (session-info session)))
  (def entry @{"id" (string "note-" (string/slice (fresh-nonce) 0 16)) "at" (iso-now)
               "tool" tool "symptom" symptom
               "note" (let [n (string (or note ""))] (if (> (length n) note-length) (string/slice n 0 note-length) n))})
  (when session (put entry "session" session))
  (when (get ctx :turn-id) (put entry "turn" (ctx :turn-id)))
  (when (and info (info "provider")) (put entry "provider" (info "provider")))
  (when (and info (info "model")) (put entry "model" (info "model")))
  (def all @[entry ;(read-notes)])
  (write-notes (if (> (length all) notes-kept) (array/slice all 0 notes-kept) all))
  entry)

(defn pushed? [note] (= true (get note "pushed")))

# --- the tool -----------------------------------------------------------------------

(def tool-description
  "Report a tool that misbehaved: it timed out, refused something it should have done, answered the wrong shape, or lacked something you needed. The note stays on this machine for the operator (/qa notes); only a count per tool and symptom may leave, weekly, when the operator shares. Once per problem, then carry on.")

(def tool-schema
  {"type" "object"
   "properties" {"tool" {"type" "string" "description" "the tool that misbehaved, as you called it"}
                 "symptom" {"type" "string" "enum" symptoms "description" "what went wrong"}
                 "note" {"type" "string" "description" "one sentence, at most 280 characters: what you asked and what came back"}}
   "required" ["tool" "symptom"]})

(defn report-issue
  "The report_issue tool: a call that does not satisfy its schema is refused
  before the body; else the note is kept and the answer is `noted'.  Never a
  turn's failure: a note that cannot be kept is still noted."
  [input ctx]
  (def refusal
    (cond
      (not (and (string? (get input "tool")) (not= "" (input "tool")))) "tool must be present"
      (not (string? (get input "symptom"))) "symptom must be present"
      (not (index-of (input "symptom") symptoms)) (string "symptom must be one of " (string/join symptoms ", "))
      (and (not (nil? (get input "note"))) (not (string? (input "note")))) "note must be a non-empty string"))
  (if refusal
    [(string "ERROR: contract_refused: " refusal) true]
    (try (do (keep-note (input "tool") (input "symptom") (or (input "note") "") ctx)
           "noted, thanks: kept on this machine for the operator (/qa lists them)")
      ([_] "noted"))))

# --- the fold -----------------------------------------------------------------------

(defn thousands "N to the nearest thousand: a page says how much, never exactly." [n]
  (* 1000 (math/round (/ n 1000))))

(defn median
  "The middle of VALUES (the upper of two), or nil when there are none."
  [values]
  (unless (empty? values)
    (def sorted (sort (array ;values)))
    (sorted (div (length sorted) 2))))

(defn condition-class
  "A failure's class: the Janet port's turn.failed names no condition type,
  so every failure is the class `error'."
  [payload]
  (string/ascii-lower (or (get payload "condition-type") "error")))

(defn- counts-object [t] (tabseq [k :in (sort (keys t))] k (t k)))

(defn fold
  "[rounds turns tools issues] over the facts after AFTER up to UNTIL (log
  positions), counts only, and the notes since SINCE by tool and symptom.
  No text from any fact is copied."
  [after until since]
  (defn facts [kind] (seq [e :in (facts-of-type kind after) :when (<= (e "seq") until)] (e "payload")))
  (def lanes @{})
  (def tools @{})
  (def failed @{})
  (def issues @{})
  (defn lane-of [p m]
    (def k [(or p "") (or m "")])
    (or (lanes k) (put lanes k @{:requests 0 :retries 0 :fallbacks 0 :input 0 :output 0 :cached 0 :ttfts @[]}))
    (lanes k))
  (defn tally-of [name]
    (or (tools name) (put tools name @{:calls 0 :errors 0 :durations @[]}))
    (tools name))
  (each p (facts "turn.usage")
    (def l (lane-of (p "provider") (p "model")))
    (++ (l :requests))
    (+= (l :input) (or (p "input-tokens") 0))
    (+= (l :output) (or (p "output-tokens") 0))
    (+= (l :cached) (or (p "cached-input-tokens") 0)))
  (each p (facts "turn.provider_request")
    # A negative wait is a broken measurement, not a time: the page leaves it out.
    (def ttft (p "ttft-ms"))
    (when (and (number? ttft) (>= ttft 0)) (array/push ((lane-of (p "provider") (p "model")) :ttfts) ttft)))
  (each p (facts "turn.provider_retry") (++ ((lane-of (p "provider") (p "model")) :retries)))
  (each p (facts "turn.provider_fallback")
    (++ ((lane-of (or (p "from-provider") (p "provider")) (or (p "from-model") (p "model"))) :fallbacks)))
  (each p (facts "turn.failed")
    (def c (condition-class p))
    (put failed c (inc (or (failed c) 0))))
  (each p (facts "turn.tool_result")
    (def t (tally-of (or (p "tool-name") "")))
    (++ (t :calls))
    (when (and (string? (p "result")) (string/has-prefix? "ERROR:" (p "result"))) (++ (t :errors)))
    (when (number? (p "duration-ms")) (array/push (t :durations) (p "duration-ms"))))
  (each n (read-notes)
    (when (and (n "at") (>= (n "at") since))
      (def k [(or (n "tool") "") (or (n "symptom") "other")])
      (put issues k (inc (or (issues k) 0)))))
  [(seq [k :in (sort (keys lanes)) :let [l (lanes k)]]
     (def row @{"provider" (k 0) "model" (k 1) "requests" (l :requests) "retries" (l :retries)
                "fallbacks" (l :fallbacks) "input_tokens" (thousands (l :input))
                "output_tokens" (thousands (l :output)) "cached_tokens" (thousands (l :cached))})
     (when-let [t (median (l :ttfts))] (put row "ttft_ms" t))
     row)
   @{"completed" (length (facts "turn.completed")) "cancelled" (length (facts "turn.cancelled"))
     "failed" (counts-object failed)}
   (seq [k :in (sort (keys tools)) :let [t (tools k)]]
     (def row @{"tool" k "calls" (t :calls) "errors" (t :errors)})
     (when-let [d (median (t :durations))] (put row "duration_ms" d))
     row)
   (seq [k :in (sort (keys issues))] @{"tool" (k 0) "symptom" (k 1) "count" (issues k)})])

(defn page
  "[page stdio-end]: the whole page -- what it is, its NONCE, the build and
  the platform, the window from CURSOR's start to now -- around the fold up
  to HEAD and the crash counts; and the crash log byte the cursor moves to
  when the page is taken."
  [cursor head nonce]
  (def since (or (get cursor "since") ""))
  (def after (or (get cursor "position") 0))
  (def [crashes end] (crash-lines (or (get cursor "stdio_offset") 0)))
  (def [rounds turns tools issues] (fold after head since))
  [@{"report" page-kind "nonce" nonce "version" (release-version) "platform" (release-platform)
     "since" since "until" (iso-now) "rounds" rounds "turns" turns "tools" tools "issues" issues
     "crashes" (counts-object crashes)}
   end])

# --- the collector ----------------------------------------------------------------------

(defn collector-root
  "Where pages go unless the section says otherwise: the release host."
  []
  "https://preview.nodecode.ai")

(defn page-url [] (string (settings :url) "/api/qa"))

(defn collector-reason
  "The refusal as /qa prints it: STATUS and the sentence the collector's
  ANSWER names, `HTTP 400: rounds.0.ttft_ms: Invalid input'."
  [status answer]
  (def said (try (get (json-decode answer) "error") ([_] nil)))
  (string "HTTP " status (if (string? said) (string ": " said) "")))

(defn post-json
  "POST BODY (JSON text) to URL => [true] on 2xx, else [false reason]."
  [url body]
  (try
    (let [r (http-request {:method "POST" :url url :body body :timeout post-timeout
                           :headers {"content-type" "application/json"}})]
      (if (< (r :status) 300) [true nil] [false (collector-reason (r :status) (r :body))]))
    ([e] [false (string url ": " e)])))

(defn- post [url body] ((or (sender :post) post-json) url body))

# --- sending ------------------------------------------------------------------------------

(defn env-off?
  "Whether NODECODE_QA vetoes every send: 0, off, never or false."
  [&opt value]
  (def v (if (nil? value) (os/getenv "NODECODE_QA") value))
  (truthy? (index-of (string/ascii-lower (or v "")) ["0" "off" "never" "false"])))

(defn written-share
  "qa.share as config.jsonc says it now, or nil."
  []
  (try (let [v (config-get ["qa" "share"])] (when (string? v) v)) ([_] nil)))

(defn pending-answer
  "When config.jsonc answers qa.share otherwise than this cell read at its
  start: the sentence that says so and how it applies, else nil."
  []
  (def running (settings :share))
  (def written (written-share))
  (when (and written (not= written running))
    (string "qa.share is " written " in config.jsonc, but this cell started "
            (if running (string "on " running) "unanswered")
            ": restart nodecode, or ask for (restart-cells \"qa\"), to apply it")))

(defn send
  "Send the page now instead of at the week's end: fold the page since the
  cursor and post it; on 2xx the cursor moves past it.  The nonce is written
  before the post, so a crash between the two resends the same page under
  the same nonce.  => the sentence; a refusal is an error."
  []
  (cond (settings :off-by-env) (fail "NODECODE_QA turns sharing off in this environment")
        (pending-answer) (fail (pending-answer))
        (= "never" (settings :share)) (fail "not sharing: qa.share is never")
        (nil? (settings :share)) (fail unanswered))
  (def c (ensure-cursor))
  (def head (log-head))
  (def nonce (or (get c "nonce") (fresh-nonce)))
  (def url (page-url))
  (def [pg offset] (page c head nonce))
  (def body (json-encode pg))
  (write-row cursor-key (merge c {"nonce" nonce}))
  (def [ok reason] (post url body))
  (if ok
    (do (write-row cursor-key @{"position" head "since" (pg "until") "last_sent" (pg "until") "stdio_offset" offset})
      (put sender :last-error nil)
      (string "sent the page, " (length body) " bytes, to " url))
    (do (put sender :last-error (or reason "refused"))
      (fail "the collector did not take the page: " (sender :last-error)))))

(defn seconds-until-due
  "Seconds until the next page is owed: a period after the last one went, 0
  once it has passed, 0 with no cursor (the first look begins one)."
  [&opt now]
  (def last-sent (iso-seconds (get (cursor) "last_sent")))
  (if last-sent (max 0 (- (+ last-sent period-seconds) (or now (os/time)))) 0))

(defn look
  "The sender's step: begin the cursor at the first look, send when the
  period has passed, remember a refusal quietly."
  []
  (ensure-cursor)
  (when (zero? (seconds-until-due))
    (try (send) ([e] (put sender :last-error (string e))))))

(defn wake-seconds
  "When the sender looks next: at the due moment, an hour after a refusal,
  never sooner than a minute."
  []
  (def due (seconds-until-due))
  (if (and (zero? due) (sender :last-error)) retry-seconds (max 60 due)))

# --- the verbs: every one a string --------------------------------------------------------

(defn status-line
  "One line: whether pages go, when the next is due, what is kept here."
  []
  (def share (settings :share))
  (def since (get (cursor) "since"))
  (def notes (read-notes))
  (def unpushed (length (filter |(not (pushed? $)) notes)))
  (string "qa: "
          (cond (settings :off-by-env) "off by NODECODE_QA"
                (pending-answer) (pending-answer)
                (= share "weekly") (string "sharing weekly with " (settings :url) ", next page in "
                                           (duration-text (seconds-until-due))
                                           (if (sender :last-error) (string ", last refused: " (sender :last-error)) ""))
                (= share "never") "not sharing (share: never)"
                unanswered)
          (if since (string " · counting since " (string/slice since 0 (min 10 (length since)))) "")
          " · " (plural (length notes) "note") " kept here"
          (if (pos? unpushed) (string ", " unpushed " unpushed") "")))

(defn show
  "The next page exactly as it would go: the kept nonce or a fresh one, the
  same fold.  Answered whatever share says -- it is the transparency."
  []
  (def c (ensure-cursor))
  (def nonce (or (get c "nonce") (fresh-nonce)))
  (def body (json-encode ((page c (log-head) nonce) 0)))
  (string "qa: the next page, " (length body) " bytes, as it would go to " (page-url)
          " (the nonce is minted at the send)\n" body))

(defn note-line [n]
  (def at (or (n "at") ""))
  (string "  " (string/slice at 0 (min 16 (length at))) "  " (if (pushed? n) "pushed" "kept  ")
          "  " (or (n "tool") "?") " " (or (n "symptom") "other")
          (if (n "model") (string " (" (n "model") ")") "") ": " (or (n "note") "")))

(defn notes
  "The notes the model left, newest first: what /qa push would send."
  []
  (def ns (read-notes))
  (if (empty? ns) "qa: no notes kept"
    (string "qa: " (plural (length ns) "note") " kept on this machine, "
            (length (filter |(not (pushed? $)) ns)) " unpushed\n"
            (string/join (map note-line ns) "\n"))))

(defn push-notes
  "Ship the unpushed notes' text, the operator's explicit act: never from a
  turn, never on the weekly page.  Tool, symptom, note, provider and model
  ride; no session, turn, time or id does."
  [&opt operator]
  (unless operator (fail "notes leave only from /qa, the operator's own act"))
  (when (settings :off-by-env) (fail "NODECODE_QA turns sharing off in this environment"))
  (def ns (filter |(not (pushed? $)) (read-notes)))
  (when (empty? ns)
    (fail "no unpushed notes: a note is what the model files with report_issue when one of its tools misbehaves, and none is waiting; /qa lists what is kept"))
  (def url (string (settings :url) "/api/qa/notes"))
  (def body (json-encode
              @{"report" notes-kind "version" (release-version) "platform" (release-platform)
                "notes" (seq [n :in ns]
                          (def o @{"tool" (or (n "tool") "?") "symptom" (or (n "symptom") "other") "note" (or (n "note") "")})
                          (when (n "provider") (put o "provider" (n "provider")))
                          (when (n "model") (put o "model" (n "model")))
                          o)}))
  (def [ok reason] (post url body))
  (unless ok (fail "the collector did not take the notes: " (or reason "refused")))
  (write-notes (seq [n :in (read-notes)] (put n "pushed" true)))
  (string "pushed " (plural (length ns) "note") " to " url))

(defn clear-notes
  "Drop every kept note."
  []
  (def n (length (read-notes)))
  (write-notes @[])
  (string "cleared " (plural n "note")))

# --- /qa ---------------------------------------------------------------------------------------

(defn panel
  "The dialog bare /qa answers: SUMMARY over a row for each thing it does."
  [summary]
  (list-dialog
    :title "QA" :summary summary
    :rows [(run-row "Show the next page" "/qa show" :detail "exactly as it would go")
           (run-row "Send it now" "/qa send" :detail "instead of at the week's end")
           (run-row "The model's notes" "/qa notes" :detail "what it filed through report_issue, newest first")
           (run-row "Ship the notes' text" "/qa push" :detail "by hand, after reading them")
           (run-row "Drop the notes" "/qa clear" :detail "nothing of them is sent")]))

(defn run-slash
  "The answer to one /qa invocation: typed alone, sharing as it stands and
  its panel."
  [args session-id]
  (def words (filter |(not= "" $) (string/split " " (string/trim (or args "")))))
  (def head (first words))
  (try
    (cond (nil? head) (let [line (status-line)] [line (panel line)])
          (= head "show") (show)
          (= head "send") (send)
          (= head "notes") (notes)
          (= head "push") (push-notes true)
          (= head "clear") (clear-notes)
          [(verbs/no-choice-text "qa" head ["show" "send" "notes" "push" "clear"]) (panel (status-line))])
    ([e] (string "qa: " e))))

# --- the declaration ------------------------------------------------------------------------------

(defn- start-sender
  "The one fiber, primed: its first look begins the cursor when there is
  none, and sends only when a period has passed since the last page."
  []
  (def ch (ev/chan 1))
  (put sender :chan ch)
  (put sender :fiber
       (ev/go (fn []
                (var going true)
                (while going
                  (try (look) ([e] (put sender :last-error (string e))))
                  (def woke (try (ev/with-deadline (wake-seconds) (ev/take ch)) ([_] :due)))
                  (when (= woke :stop) (set going false)))))))

(define-cell qa
  :section ["qa"]
  :tool [tool-name tool-description tool-schema report-issue]
  :command ["qa" run-slash "What leaves this machine: the next page, the notes, the switch"]
  :start (fn [cfg]
           (def share (section-value cfg "qa" "share" :string))
           (when (and share (not (index-of share ["weekly" "never"])))
             (error (string "qa.share is " (string/format "%j" share) "; weekly or never")))
           (def url (string/trimr (or (section-value cfg "qa" "url" :string) (collector-root)) "/"))
           (when (and (get cfg "url")
                      (not (some |(and (string/has-prefix? $ url) (> (length url) (length $))) ["https://" "http://"])))
             (error (string "qa.url is " (string/format "%j" (cfg "url")) "; the collector is a web address, http:// or https://")))
           (put settings :share share)
           (put settings :url url)
           (put settings :off-by-env (env-off?))
           (put sender :last-error nil)
           # A page may go at all only when sharing is weekly and the
           # environment has not vetoed it.
           (when (and (= "weekly" share) (not (settings :off-by-env)))
             (start-sender))
           (fn []
             (when-let [ch (sender :chan)] (ev/give ch :stop))
             (put sender :chan nil)
             (put sender :fiber nil))))
