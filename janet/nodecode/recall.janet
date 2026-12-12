# recall.janet -- recall-log, the model-facing history read.
#
# SPDX-License-Identifier: MIT
#
# Port of session/recall.lisp.  The log is lossless and eviction only moves what
# the window shows: what leaves the window never leaves the log.  Scan
# large, return small: recall-log matches over the payloads and returns
# clipped one-line rows, because its output prints straight back into the
# window eviction just freed; recall-entry returns one body whole.  A slot
# (slot.janet): context.janet's recall-log resolves it the first time.

(import ./json)
(import ./checkpoint)

(def recall-kinds
  "The conversational kinds recall-log scans by default: operator input,
  assistant answers, and the tool traffic between them."
  ["turn.input_committed" "turn.assistant_message_completed" "turn.tool_call_started" "turn.tool_result"])

(defn- like-peg
  "SQL LIKE PATTERN (% any run, _ one character) as a PEG finding it
  anywhere in a lowercased text: ASCII case-insensitive."
  [pattern]
  (def parts @[])
  (var lit @"")
  (defn flush [] (unless (empty? lit) (array/push parts (string lit)) (set lit @"")))
  (each c (string/ascii-lower pattern)
    (case c
      (chr "%") (do (flush) (array/push parts '(any 1)))
      (chr "_") (do (flush) (array/push parts '(+ (range "\x00\x7F") (* (range "\xC0\xFF") (any (range "\x80\xBF"))) 1)))
      (buffer/push-byte lit c)))
  (flush)
  (peg/compile ~(* ,;parts)))

(defn- without-reasoning
  "PAYLOAD less the message's thinking: recall never hands the model its
  own thinking back."
  [p]
  (if (and (dictionary? p) (p "blocks"))
    (merge p {"blocks" (filter |(not= "thinking" (get $ "type")) (p "blocks"))})
    p))

(defn- recall-text [e]
  (def p (or (e "payload") {}))
  (case (e "type")
    "turn.input_committed" [:role (or (p "role") "user")
                            (string/join (seq [b :in (or (p "content") []) :when (b "text")] (b "text")) "\n")]
    "turn.assistant_message_completed" [:role "assistant"
                                        (string/join (seq [b :in (or (p "blocks") []) :when (= "text" (b "type"))] (b "text")) "")]
    "turn.tool_call_started" [:tool (p "tool-name") (or (p "arguments") (json/encode (or (p "input") {})))]
    "turn.tool_result" [:tool (p "tool-name") (string (or (p "result") ""))]
    [nil nil nil]))

(defn- clip-row-text [text n]
  (def cut (if (> (length text) n)
             (let [end (do (var i n) (while (and (pos? i) (= 0x80 (band (text i) 0xC0))) (-- i)) i)]
               (string (string/slice text 0 end) "…"))
             text))
  (string/join (string/split "\n" (string/replace-all "\t" " " (string/replace-all "\r" " " cut))) " "))

(defn recall-row
  "One row of event E: @{:seq :at :kind [:turn] [:role R | :tool T]
  [:duration-ms] [:text]} -- never the message's thinking.  CLIP cuts the
  body to that many characters on one line; nil leaves it whole."
  [e &opt clip]
  (def [key speaker text] (recall-text e))
  (def row @{:seq (e "seq") :at (e "occurred_at") :kind (e "type")})
  (when (e "turn_id") (put row :turn (e "turn_id")))
  (when key (put row key speaker))
  (when-let [ms (and (= "turn.tool_result" (e "type")) (get-in e ["payload" "duration-ms"]))] (put row :duration-ms ms))
  (when (and text (not (empty? text))) (put row :text (if clip (clip-row-text text clip) text)))
  row)

(defn recall-log
  "Scan SID's log and return clipped rows, oldest first.  :match is a SQL
  LIKE fragment (%% and _ wildcards, ASCII case-insensitive) tested against
  the payload less its thinking; :kinds narrows to a kind or a list of them
  (default recall-kinds); :before and :after bound by :seq, the numbers
  eviction stubs cite.  The scan reads the events the session composes --
  its own and each ancestor's up to its fork -- including turns an undo
  hid.  When more rows match than :limit (20), the newest are returned and
  the first element is (:matched N :showing M): page older with :before.
  Each body is clipped to :clip (200) characters; (recall-entry seq) reads
  one whole."
  [st sid & options]
  (def {:match pattern :kinds kinds :before before :after after :limit limit :clip clip} (table ;options))
  (unless sid (error "recall-log has no session scope: no ambient session is bound (evaluate inside a turn) and no :session-id was passed"))
  (def limit (or limit 20))
  (unless (and (int? limit) (pos? limit)) (error "recall-log's :limit must be a positive integer"))
  (def kinds (cond (nil? kinds) recall-kinds (indexed? kinds) (if (empty? kinds) recall-kinds kinds) [kinds]))
  (def kinds (map string kinds))
  (def pat (when pattern (like-peg (string pattern))))
  (def found @[])
  (each e (checkpoint/composed-events st sid)
    (when (and (index-of (e "type") kinds)
               (or (nil? before) (< (e "seq") before))
               (or (nil? after) (> (e "seq") after))
               (or (nil? pat) (peg/find pat (string/ascii-lower (json/encode (without-reasoning (e "payload")))))))
      (array/push found e)))
  (def shown (array/slice found (max 0 (- (length found) limit))))
  (def rows (map |(recall-row $ (if (nil? clip) 200 clip)) shown))
  (if (> (length found) (length rows))
    @[[:matched (length found) :showing (length rows)] ;rows]
    rows))

