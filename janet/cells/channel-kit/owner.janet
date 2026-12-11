# channel-kit/owner.janet -- what an answer says of itself before it posts:
# the room's answer_words cap, and the mark that it waits on the person it
# answers (channel_answer_waits).
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (owner.lisp: answer-word-count,
# answer-cap-paragraph, shortening-instruction, shorten-answer; host.lisp:
# answer-waits; delivery.lisp: answer-mark, mark-choices-waiting,
# waiting-key, note-answer-waiting, answer-waiting) and the core's
# answer-waits (src/gateway/gateway.lisp). Upstream's mark is a
# session.waits fact the core's session directory reads; this port writes
# the same fact into the lane's log and reads it back here, the core's
# listing not reading it.
#
# A room's answer_words caps what one answer says: the lane is told the cap
# up front, and an answer that still runs past it is cut down by its own
# model before it posts, the whole answer riding along as a file.

# ------------------------------------------------------------ short answers

(defn final-answer-line?
  "Whether LINE is a FINAL ANSWER heading, its markdown aside."
  [line]
  (= "final answer" (string/ascii-lower (string/trim (string/trim line) "*_: "))))

(defn answer-word-count
  "The words TEXT says to a person: outside fenced code, each run of
  non-space holding a letter or a digit. A FINAL ANSWER line is no word."
  [text]
  (var code false)
  (var count 0)
  (each raw (string/split "\n" (or text ""))
    (def line (string/trim raw " \t\r"))
    (cond
      (string/has-prefix? "```" line) (set code (not code))
      code nil
      (final-answer-line? line) nil
      (+= count (length (filter |(peg/match '(to (+ (range "az" "AZ" "09") (range "\x80\xFF"))) $)
                                (string/split " " (string/replace-all "\t" " " line)))))))
  count)

(defn answer-cap-paragraph
  "What the room's answer_words asks of a lane, or nil when it caps nothing."
  [host]
  (def cap (or (host :answer-words) 0))
  (when (pos? cap)
    (string "Answers here post at most " cap " words, code blocks aside: a longer one is cut "
            "down before it posts, the whole one riding along as a file. So write it short yourself: the "
            "verdict and what the person must do or decide; detail goes into a file, the PR or the ticket.")))

(defn shortening-instruction
  "The side call's whole instruction for cutting an answer to CAP words."
  [cap]
  (string "You shorten a chat answer to at most " cap " words, code blocks aside, for a busy "
          "reader. Keep the verdict first. Keep every number, id, name, link, command and path you keep "
          "exactly as written, and keep the question or choice the answer ends on. When its first line "
          "is FINAL ANSWER, keep that line first. Keep every caveat about what was not checked, proven or "
          "tested, every correction and every open item: they are findings, not hedges. Drop only filler: "
          "background, restated asks, repeated facts, thanks. Never add a fact, a number or a claim the "
          "answer does not make. Keep its markdown and its language. Reply with the shortened answer alone."))

(var shorten-call
  "(fn [session-id instruction text] -> the shortened text): one side call
  on the lane's own model. Tests replace it."
  (fn [session-id instruction text]
    (def t (turn/session-target session-id))
    (def msg (provider/complete t instruction
                                [{"role" "user" "content" [{"type" "text" "text" text}]}]
                                [] (fn [_])))
    (string/join (seq [b :in (or (get msg "content") []) :when (= "text" (b "type"))] (b "text")))))

(defn shorten-answer
  "[TEXT FULL-FILE]: TEXT as LANE posts it under its room's answer_words,
  and the file holding the whole answer when it was cut down. An answer
  within the cap, or one its model could not shorten, posts whole. FINAL
  keeps a FINAL ANSWER line first."
  [host lane text &opt final]
  (def cap (or (host :answer-words) 0))
  (def words (answer-word-count text))
  (if (or (not (pos? cap)) (<= words cap))
    [text nil]
    (let [short (try (string/trim (shorten-call (lane :session-id) (shortening-instruction cap) text))
                  ([e] (tasks/log (host :id) " could not shorten an answer of " words " words: " e) nil))]
      (if (or (util/blank? short) (>= (answer-word-count short) words))
        [text nil]
        (let [dir (util/path-join (or (os/getenv "TMPDIR") "/tmp")
                                  (string "nodecode-answer-" (string/slice (util/sha256-hex text) 0 12)))
              file (util/path-join dir "full-answer.md")]
          (util/mkdirp dir)
          (spit file text)
          [(if (and final (not (final-answer-line? (first (string/split "\n" short)))))
             (string "FINAL ANSWER\n" short)
             short)
           file])))))

(defn drop-full-answer
  "The directory shorten-answer wrote FILE into, gone once the answer
  carrying it posted."
  [file]
  (when file
    (def dir (util/dirname file))
    (try (do (os/rm file) (os/rmdir dir)) ([_] nil))))

# ------------------------------------------------------------ the waiting mark

(def waits-kind "The fact a turn's mark that its answer waits is written as." "session.waits")

(defn answer-waits
  "Mark the answer LANE's running TURN-ID is about to deliver as waiting on
  the person it answers -- a question, a go or no-go, a call only they can
  make -- QUESTION the line that says on what (the answer's own last line
  when nil). A second call replaces the first. {:session-id :turn-id :waits}."
  [lane turn-id &opt question]
  (def q (when question (string/trim question)))
  (unless (or (nil? question) (and (string? question) (<= 1 (length q) 200)))
    (errorf "answer-waits takes a question of 1 to 200 characters, or none, got %j" question))
  (store/append (organism/store) (lane :session-id) waits-kind (if q @{"question" q} @{}) :turn-id turn-id)
  {:session-id (lane :session-id) :turn-id turn-id :waits (or q true)})

(defn answer-mark
  "[WAITS QUESTION] of the mark LANE's TURN-ID put on its answer: the
  session's newest session.waits fact, QUESTION nil for the answer's own
  last line."
  [lane turn-id]
  (def facts (try (filter |(= waits-kind ($ "type")) (store/session-events (organism/store) (lane :session-id)))
               ([_] @[])))
  (def newest (last facts))
  (if (and newest (= turn-id (newest "turn_id")))
    [true (get-in newest ["payload" "question"])]
    [false nil]))

(defn mark-choices-waiting
  "Mark LANE's TURN-ID answer, posted with choices on it, as waiting:
  choices wait on whoever presses one, whether or not the turn said so."
  [lane turn-id]
  (try (answer-waits lane turn-id)
    ([e] (eprint "channel: could not mark " (lane :session-id) " waiting: " e))))

(defn handoff-session
  "The session HOST keeps its own state in: rooms' settings, the home
  channel, the asks a stop left waiting, the waiting marks."
  [host-or-id]
  (string "channel-" (if (dictionary? host-or-id) (host-or-id :id) host-or-id)))

(defn waiting-key
  "The state key the mark on MESSAGE-ID, posted in ROOM, is written under."
  [room message-id]
  (string "waiting:" room ":" message-id))

(defn note-answer-waiting
  "Write down that the answer HOST posted in ROOM as MESSAGE-IDS waits on
  the person it answers, on QUESTION -- or, with none, on its own last line."
  [host room message-ids question]
  (try
    (each id message-ids
      (store/state-put (organism/store) (handoff-session host) (waiting-key room id)
                       (json/encode @{"question" (or question "")})))
    ([e] (tasks/log (host :id) " could not mark " room " waiting: " e))))

(defn answer-waiting
  "What the answer HOST posted in ROOM as MESSAGE-ID waits on: the question
  its turn named, \"\" for its own last line, or nil when it waits on nobody."
  [host room message-id]
  (def json (try (store/state-get (organism/store) (handoff-session host) (waiting-key room message-id)) ([_] nil)))
  (when (string? json)
    (def v (try (json/decode json) ([_] nil)))
    (or (and (dictionary? v) (v "question")) "")))

(defn ask-where
  "WHERE, the platform's words for where CANDIDATE was said, and what the
  room asks of every answer there: its answer_words cap."
  [host candidate where]
  (string/join (filter |(not (util/blank? $)) [(or where "") (or (answer-cap-paragraph host) "")]) " "))

(defn answer-waits-tool
  "channel_answer_waits: mark the running answer as waiting on the person
  it answers."
  [input ctx]
  (def [platform channel thread session] (tool-room input ctx))
  (def [host lane turn-id] (running-answer "answer-waits" platform channel thread session))
  (def r (answer-waits lane turn-id (input "question")))
  (json/encode @{"session_id" (r :session-id) "turn_id" (r :turn-id) "waits" (r :waits)}))
