# channel-kit/outbound.janet -- request plans, the chunker, the retry loop
# and the executors every adapter sends through.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (outbound.lisp, tables.lisp's table
# reader). An adapter plans its platform calls as data -- {:method :path
# :body :headers :timeout-seconds :retry-server-errors :audit-label} -- and an
# executor runs them: the live one over nodecode/http, the recording one in
# tests. Failure copy names the audit label, never the URL, and every secret
# the adapter names is redacted from it.
#
# Chunk limits count code points, as upstream's do (a Lisp string's
# length): the chunker walks byte offsets but measures every span in code
# points, so a cut never lands inside a UTF-8 sequence.

(def retry-attempts 3)
(def retry-max-ms 3000)

(defn rest-plan
  "The METHOD of BODY to PATH under HEADERS: 5xx and 429 retried when RETRY,
  LABEL naming it in audits and failure copy."
  [method path label retry timeout-seconds &opt body headers]
  @{:method method :path path :body body :headers (or headers {})
    :timeout-seconds (or timeout-seconds 30) :retry-server-errors (truthy? retry)
    :audit-label (or label "request")})

# ------------------------------------------------------------ tables in text

(defn- table-split-lines [text]
  (map |(string/trimr $ "\r") (string/split "\n" text)))

(defn- table-cells [line]
  (var s (string/trim line " "))
  (when (string/has-prefix? "|" s) (set s (string/slice s 1)))
  (when (string/has-suffix? "|" s) (set s (string/slice s 0 -2)))
  (map |(string/trim $ " \t") (string/split "|" s)))

(defn- table-carries-a-pipe? [line]
  (and (not (empty? (string/trim line " "))) (string/find "|" line)))

(defn- table-fence-line? [line] (string/has-prefix? "```" (string/trim line " ")))

(defn- table-rule-cell? [cell]
  (def trimmed (string/trim cell " \t"))
  (def core (string/trim trimmed ":"))
  (and (not (empty? core)) (all |(= $ 45) core) (<= (- (length trimmed) (length core)) 2)))

(defn- table-rule-line? [line]
  (def cells (table-cells line))
  (and (table-carries-a-pipe? line) (not (empty? cells)) (all table-rule-cell? cells)))

(defn answer-table-blocks
  "Every GitHub-style table TEXT carries: [START END ROWS] -- line indices,
  END inclusive; ROWS the header first, the rule line left out. Rows inside
  a ``` fence are code and never read."
  [text]
  (def lines (table-split-lines text))
  (def count (length lines))
  (def blocks @[])
  (var fence false)
  (var index 0)
  (while (< index count)
    (def line (lines index))
    (cond
      (table-fence-line? line) (set fence (not fence))
      (and (not fence) (table-carries-a-pipe? line) (< (inc index) count)
           (table-rule-line? (lines (inc index))))
      (do
        (var end (inc index))
        (while (and (< (inc end) count) (table-carries-a-pipe? (lines (inc end)))) (++ end))
        (array/push blocks [index end (map table-cells [line ;(array/slice lines (+ index 2) (inc end))])])
        (set index end)))
    (++ index))
  blocks)

(defn table-span-at
  "[START END] of the table in TEXT a cut at CUT parts, or nil."
  [text cut]
  (def starts @[0])
  (var at 0)
  (while (def nl (string/find "\n" text at)) (array/push starts (inc nl)) (set at (inc nl)))
  (var found nil)
  (each [first last] (answer-table-blocks text)
    (def start (starts first))
    (def end (or (string/find "\n" text (starts last)) (length text)))
    (when (and (nil? found) (< start cut end)) (set found [start end])))
  found)

# ------------------------------------------------------------ the chunker

(def fence "```")
(def fence-carry-floor
  "The smallest chunk limit a fence is carried across."
  64)

(defn- fence-language [text start]
  (def end (string/find "\n" text start))
  (def tag (string/slice text start (or end start)))
  (if (and (<= 1 (length tag) 20)
           (all |(or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (string/find (string/from-bytes $) "+#-_.")) tag))
    tag ""))

(defn- open-fence
  "[OPENER LANGUAGE] of the fence open at END of TEXT, or nil."
  [text end]
  (var open nil)
  (var at (string/find fence text))
  (while (and at (<= (+ at 3) end))
    (set open (if open nil at))
    (set at (string/find fence text (+ at 3))))
  (when open [open (fence-language text (+ open 3))]))

(defn- blank-char? [c] (or (= c 32) (= c 9) (= c 10) (= c 13)))

(defn- char-boundary
  "POS moved back off any UTF-8 continuation byte of TEXT."
  [text pos]
  (var p pos)
  (while (and (> p 0) (< p (length text)) (= 0x80 (band (text p) 0xC0))) (-- p))
  p)

(defn code-point-count
  "How many code points TEXT holds between byte offsets FROM and TO."
  [text &opt from to]
  (def from (or from 0))
  (def to (min (length text) (or to (length text))))
  (var n 0)
  (loop [i :range [from to]] (unless (= 0x80 (band (text i) 0xC0)) (++ n)))
  n)

(defn code-point-offset
  "The byte offset N code points past byte offset START of TEXT, or its
  length when TEXT ends first."
  [text start n]
  (util/char-offset text n start))

(defn code-point-clip
  "TEXT cut at CAP code points, the cut's … counted."
  [text cap]
  (if (<= (code-point-count text) cap) text
    (string (string/slice text 0 (code-point-offset text 0 (dec cap))) "…")))

(defn- chunk-from
  "[PIECE CUT REOPEN] for the chunk of TEXT from START that fits LIMIT
  behind REOPEN."
  [text start limit reopen]
  (def size (length text))
  (defn cut-within [room]
    (def end (code-point-offset text start (max 1 room)))
    (if (>= end size)
      size
      (do
        (var line nil) (var space nil)
        (loop [i :down-to [(dec end) start]]
          (def c (text i))
          (when (and (nil? line) (= c 10)) (set line i))
          (when (and (nil? space) (or (= c 32) (= c 9))) (set space i)))
        (cond (and line (> line start)) (inc line)
              (and space (> space start)) (inc space)
              (let [b (char-boundary text end)] (if (> b start) b end))))))
  (def room (- limit (length reopen)))
  (var cut (cut-within room))
  (def carry (>= limit fence-carry-floor))
  (var opener nil)
  (var language "")
  (when (and carry (< cut size) (open-fence text cut))
    (def [at] (open-fence text cut))
    (def close (string/find fence text (+ at 3)))
    (def block-end (if close (+ close 3) size))
    (def first-line (or (string/find "\n" text at) size))
    (if (and (> at start)
             (or (<= (code-point-count text at block-end) limit)
                 (all blank-char? (string/slice text (min first-line cut) cut))))
      (set cut at)
      (do
        (set cut (cut-within (- room 4)))
        (when-let [[o l] (open-fence text cut)] (set opener o) (set language l)))))
  (when (and (< cut size) (nil? opener))
    (when-let [[from to] (table-span-at text cut)]
      (when (and (> from start) (<= (code-point-count text from to) room)
                 (not (all blank-char? (string/slice text start from))))
        (set cut from))))
  (def piece (string/slice text start cut))
  [(string reopen piece (cond (nil? opener) "" (string/has-suffix? "\n" piece) fence (string "\n" fence)))
   cut
   (if opener (string fence language "\n") "")])

(defn split-text-chunks
  "Split trimmed TEXT into chunks of at most LIMIT code points: [{:text :index
  :total}], 1-based. A code fence a cut parts is closed and reopened; a
  table is not cut through when it fits a chunk of its own."
  [text limit]
  (def trimmed (string/trim (string text)))
  (def limit (max 1 (math/trunc limit)))
  (when (empty? trimmed) (error "outbound message text must not be empty"))
  (def pieces @[])
  (var reopen "")
  (var start 0)
  (while (< start (length trimmed))
    (def [piece cut next] (chunk-from trimmed start limit reopen))
    (array/push pieces piece)
    (set reopen next)
    (set start cut))
  (def total (length pieces))
  (seq [i :range [0 total]] @{:text (pieces i) :index (inc i) :total total}))

# ------------------------------------------------------------ the retry loop

(defn probe-failure
  "Why RESULT did not answer: its error text, already redacted, else the status."
  [result]
  (or (result :error) (string "status " (result :status))))

(defn redact-text
  "TEXT with every secret in SECRETS replaced by [redacted]; longer secrets
  first so a token inside a longer one is caught whole."
  [text secrets]
  (var out (string text))
  (each s (sort-by |(- (length $)) (filter |(and (or (string? $) (buffer? $)) (not (empty? $))) (or secrets [])))
    (set out (string/replace-all s "[redacted]" out)))
  out)

(defn- body-text [body]
  (cond (or (string? body) (buffer? body)) (string body)
        (dictionary? body) (try (json/encode body) ([_] (string/format "%q" body)))
        (indexed? body) (try (json/encode body) ([_] (string/format "%q" body)))
        (nil? body) "nil"
        (string body)))

(defn execute-with-retry
  "The one retry loop: ATTEMPT returns [status body headers transport-error].
  Retries 5xx/429 when the plan asks, up to three attempts, waiting what
  RETRY-AFTER-FN says, else the retry-after header, else 250ms x attempt,
  capped at 3s. Answers {:ok :status :attempts :body :error :retry-delays}."
  [plan attempt &named retry-after-fn failure-message-fn redact sleep-fn]
  (def sleep-fn (or sleep-fn (fn [ms] (ev/sleep (/ ms 1000)))))
  (def delays @[])
  (defn done [n ok status body &opt err]
    @{:ok ok :status status :attempts n :body body :error err :retry-delays delays})
  (prompt :done
    (for n 1 (inc retry-attempts)
      (def [status body headers transport-error] (attempt))
      (when transport-error
        (return :done (done n false 0 nil (redact-text transport-error redact))))
      (def retryable (and (plan :retry-server-errors) (or (>= status 500) (= status 429))))
      (cond
        (and retryable (< n retry-attempts))
        (let [header (and (dictionary? headers) (get headers "retry-after"))
              seconds (if (string? header) (scan-number (string/trim header)) header)
              delay (min (or (and retry-after-fn (retry-after-fn status body headers))
                             (and (int? seconds) (* seconds 1000))
                             (* 250 n))
                         retry-max-ms)]
          (array/push delays delay)
          (sleep-fn delay))
        (<= 200 status 299) (return :done (done n true status body))
        (let [detail (redact-text (body-text body) redact)]
          (return :done
            (done n false status body
                  (if failure-message-fn
                    (failure-message-fn plan status detail)
                    (string (plan :method) " " (plan :audit-label) " failed with status " status ": " detail)))))))))

# ------------------------------------------------------------ executors

(defn execute-plan [executor plan] ((executor :run) plan))

(defn make-recording-executor
  "A test executor: records every plan in :plans, answers RESPONSES
  ([status body headers]) in order, then 200 {\"ok\": true} forever; never
  sleeps, never touches the network."
  [&named responses retry-after-fn]
  (def executor @{:plans @[] :responses (array ;(or responses []))})
  (put executor :run
       (fn [plan]
         (array/push (executor :plans) plan)
         (execute-with-retry
           plan
           (fn []
             (def queue (executor :responses))
             (def r (if (empty? queue) [200 @{"ok" true} nil]
                      (let [first-response (queue 0)] (array/remove queue 0) first-response)))
             (def [status body headers] (if (indexed? r) r [200 @{"ok" true} nil]))
             [(or status 200) body headers nil])
           :retry-after-fn retry-after-fn
           :sleep-fn (fn [_]))))
  executor)

(defn plan-url
  "PLAN's path joined to BASE-URL, or the path itself when absolute."
  [plan base-url]
  (def path (plan :path))
  (if (or (string/has-prefix? "http://" path) (string/has-prefix? "https://" path))
    path
    (string (string/trimr (or base-url "") "/") (if (string/has-prefix? "/" path) "" "/") path)))

(defn parse-json-body
  "BODY decoded when it is a JSON object or array, its text otherwise."
  [body]
  (if (or (string? body) (buffer? body))
    (let [parsed (try (json/decode body) ([_] nil))]
      (if (or (dictionary? parsed) (indexed? parsed)) parsed (string body)))
    body))

(defn multipart-body?
  "BODY is a multipart form: {:multipart [[name value-or-{:filename :content :type}] ...]}."
  [body]
  (and (dictionary? body) (indexed? (get body :multipart))))

(defn- multipart-encode [parts]
  (def boundary (string "nodecode-" (util/token 12)))
  (def buf @"")
  (each [name value] parts
    (buffer/push buf "--" boundary "\r\n")
    (if (dictionary? value)
      (buffer/push buf "Content-Disposition: form-data; name=\"" name "\"; filename=\""
                   (or (value :filename) "file") "\"\r\nContent-Type: "
                   (or (value :type) "application/octet-stream") "\r\n\r\n" (value :content) "\r\n")
      (buffer/push buf "Content-Disposition: form-data; name=\"" name "\"\r\n\r\n" (string value) "\r\n")))
  (buffer/push buf "--" boundary "--\r\n")
  [(string buf) (string "multipart/form-data; boundary=" boundary)])

(var http-request
  "The transport the live executor calls: nodecode/http's request."
  (fn [req] (http/request req)))

(defn make-http-executor
  "The live executor: one HTTP request per attempt against BASE-URL, HEADERS
  on every request, REDACT's secrets kept out of every error."
  [&named base-url headers redact failure-message-fn retry-after-fn]
  @{:run
    (fn [plan]
      (execute-with-retry
        plan
        (fn []
          (try
            (do
              (def body (plan :body))
              (def hs @{"accept" "application/json"})
              (merge-into hs (or headers {}) (or (plan :headers) {}))
              (var payload nil)
              (cond (multipart-body? body)
                    (let [[bytes type] (multipart-encode (body :multipart))]
                      (set payload bytes) (put hs "content-type" type))
                    body (do (set payload (json/encode body)) (put hs "content-type" "application/json")))
              (def resp (http-request {:method (plan :method) :url (plan-url plan base-url)
                                       :headers hs :body payload :timeout (plan :timeout-seconds)}))
              [(resp :status) (parse-json-body (resp :body)) (resp :headers) nil])
            ([e] [0 nil nil (if (= e :timeout) "timed out" (string e))])))
        :retry-after-fn retry-after-fn
        :failure-message-fn failure-message-fn
        :redact redact))})

(defn execute-delivery
  "Execute PLANS in order, stopping at the first failure: [ok results error]."
  [plans executor]
  (def results @[])
  (prompt :out
    (each plan plans
      (def r (execute-plan executor plan))
      (array/push results r)
      (unless (r :ok) (return :out [false results (r :error)])))
    [true results nil]))

(defn call
  "One METHOD PATH request through EXECUTOR, answered as {:status :body}
  plus :error when it did not succeed, and :state (a GET of READ) when a
  write answered nothing."
  [executor method path &named body headers timeout retry read]
  (def method (string/ascii-upper (string method)))
  (def plan (rest-plan method path "request" (if (nil? retry) true retry) (or timeout 30) body headers))
  (def r (execute-plan executor plan))
  (def answer @{:status (r :status) :body (r :body)})
  (when (r :error) (put answer :error (r :error)))
  (when (and read (not (index-of method ["GET" "HEAD"])) (<= 200 (r :status) 299)
             (or (nil? (r :body)) (and (string? (r :body)) (util/blank? (r :body)))))
    (put answer :state (call executor "GET" read :timeout timeout :retry retry)))
  answer)
