# channel-kit/team.janet -- bots a person names together work one task, the
# thread their board.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (team.lisp). A person who names
# several bots in one message asks each of them for the whole task, in one
# thread (peers.janet). This half makes that thread the team's board:
#
#   - Each bot attacks the whole task with an approach it CLAIMs, one no
#     peer has.
#   - One scorer per task, every bot on it runs it, and channel_board_verify
#     is the only source of a score: it runs the scorer, keeps the score
#     under the scorer's key, and puts it on the bot's card.
#   - A bot posts only measured progress -- FINDING, FAIL, ADOPT, SOLVED --
#     and each post reaches every peer's running turn (hear-in-running-turn):
#     a post that names no one is the board, a mention is an ask.
#   - A peer's post is a claim until re-run: ADOPT carries the adopter's own
#     score, never the peer's.
#   - Each scorer's best verified result writes its task's one answer
#     (board-answer-text), a result ranking only against its own scorer's;
#     channel_board_promote moves each scorer's best commit with a
#     compare-and-swap.
#
# A slot is a bot's place in the order the person named the bots in: the
# message's own text, which every kit reads the same, so no two kits race
# for a number. The slots live in the thread room's state, beside its peers.
#
# Upstream's lane calls the board's verbs as (nck:board-post ...) and the
# rest from its eval; here they are the tools channel_board_post,
# channel_board_verify, channel_board_read and channel_board_promote, and
# the board's brief names them so.

# ------------------------------------------------------------ slots

(def thread-slots-key
  "The state key a thread's room keeps its slots under: the bot ids in the
  order the person named them."
  "thread-slots")

(def thread-slots-table
  "Peer key -> the thread's slots, @[ID ...] first named first, or :none for
  a thread read and found to have none."
  @{})

(defn read-thread-slots
  "The slots ROOM's state keeps, @[ID ...], or nil."
  [room]
  (when (and room (session-exists? room))
    (try
      (when-let [text (store/state-get (organism/store) room thread-slots-key)]
        (def slots (json/decode text))
        (when (indexed? slots) (filter string? slots)))
      ([e] (eprint "thread slots of " room " could not be read: " e) nil))))

(defn thread-slots
  "THREAD-ID's slots on HOST's platform, @[ID ...]: the table's, else what
  its room ROOM keeps, read once."
  [host thread-id &opt room]
  (when thread-id
    (def key (peer-key host thread-id))
    (def known (thread-slots-table key))
    (cond (= known :none) nil
          known known
          (nil? room) nil
          (let [read (read-thread-slots room)]
            (put thread-slots-table key (if (empty? (or read [])) :none read))
            (unless (empty? (or read [])) read)))))

(defn note-thread-slots
  "The bots CANDIDATE's message names -- this one and the others beside it --
  as THREAD-ID's slots, in the order its text names them. A thread's slots
  are set once: a later ask that names more bots adds them at the end, and
  never moves a bot from the place it holds. The slots, or nil."
  [host thread-id candidate &opt room]
  (def self (host-self-id host))
  (def others (map first (candidate-mentioned-bots candidate)))
  (def named (mention-order (let [t (get candidate "text")] (if (string? t) t ""))
                            (distinct (filter truthy? [self ;others]))))
  # An ask one bot owns -- a line naming no bot by name in a thread several
  # bots share -- is no team's: its thread is no board. A role's ping is a
  # team's, as a line naming several bots by name is.
  (when (and thread-id self (not (empty? others)) (not (candidate-bot? candidate))
             (not (ask-rank host candidate)))
    (def had (or (thread-slots host thread-id room) @[]))
    (def slots @[;had ;(filter |(not (index-of $ had)) named)])
    (put thread-slots-table (peer-key host thread-id) slots)
    slots))

(defn save-thread-slots
  "Write THREAD-ID's slots into its room's state, ROOM, so a later process
  knows them."
  [host thread-id room]
  (def slots (thread-slots host thread-id))
  (when (and slots room (session-exists? room))
    (try (store/state-put (organism/store) room thread-slots-key (json/encode slots))
      ([e] (eprint "thread slots of " room " could not be kept: " e)))))

(defn slot-of
  "ID's slot on THREAD-ID's board, 1 for the first bot named, or nil."
  [host thread-id id &opt room]
  (when-let [at (index-of id (or (thread-slots host thread-id room) []))] (inc at)))

# ------------------------------------------------------------ posts

(def board-kinds "The kinds of post a board carries, as their tags read."
  ["CLAIM" "SCORER" "FINDING" "FAIL" "ADOPT" "SOLVED"])

(def scored-kinds "The kinds that carry the poster's own newest verified score." ["FINDING" "ADOPT" "SOLVED"])

(def board-post-cap "Characters one post's words keep: a post is a finding, never a report." 1500)

(def board-line-scanner
  "One board post: **KIND** sN [· score S] [· scorer K] · words."
  (regex-compile (string "^\\s*(?:-#\\s*)?\\*\\*(CLAIM|SCORER|FINDING|FAIL|ADOPT|SOLVED)\\*\\*\\s+s(\\d+)"
                         "(?:\\s+·\\s+score\\s+(\\S+))?(?:\\s+·\\s+scorer\\s+([0-9a-f]{6}))?(?:\\s+·\\s*|\\s*$)([\\s\\S]*)$")))

(def board-head-scanner
  "A head TEXT may open with that board-line writes itself: [**KIND**] sN ·."
  (regex-compile "^\\s*(?:\\*\\*[A-Za-z]+\\*\\*\\s+)?s\\d+\\s*·\\s*"))

(def scorer-key-digits "Hex digits of a scorer's key: the name every kit gives one scorer command." 6)

(def team-posts
  "Peer key -> the posts on the thread's board, newest first:
  @{:kind :slot :user :score :value :text :scorer :message :at}."
  @{})

(def board-scores
  "Peer key -> what this bot's own verifies there measured, newest first:
  @{:score :value :at :improved :solved :scorer}."
  @{})

(defn board-kind
  "KIND -- :finding, \"finding\" -- as its tag, FINDING; an error for a kind
  no board carries."
  [kind]
  (def tag (string/ascii-upper (string kind)))
  (or (find |(= tag $) board-kinds)
      (errorf "a board carries %s posts, not %j" (string/join (map string/ascii-lower board-kinds) ", ") kind)))

(defn- clip-post [text]
  (def t (string/trim text))
  (if (> (length t) board-post-cap) (string (string/slice t 0 (dec board-post-cap)) "…") t))

(defn board-line
  "The words one post shows: **KIND** sN, its score when it carries one, the
  key of the scorer that measured it or that it posts, then TEXT -- less a
  slot it opens with, which the line names once."
  [kind slot text &named score scorer]
  (def hit (regex-find board-head-scanner text))
  (def words (if (and hit (zero? (hit 0))) (string/slice text (hit 1)) text))
  (string "**" kind "** s" slot (if score (string " · score " score) "") (if scorer (string " · scorer " scorer) "")
          " · " (clip-post words)))

(defn parse-board-line
  "[KIND SLOT SCORE WORDS SCORER] of TEXT when it is a board post, else nil;
  SCORER is the key of the scorer the post names, nil when it names none."
  [text]
  (when (string? text)
    (when-let [g (regex-groups board-line-scanner text)]
      [(g 0) (scan-number (g 1)) (g 2) (string/trim (or (g 4) "")) (g 3)])))

(defn scorer-command
  "The command a SCORER post's WORDS name: their first span in backticks, the
  backticks off, else all of them."
  [words]
  (def code (regex-groups (regex-compile "`([^`]+)`") words))
  (string/trim (if code (code 0) words)))

(defn scorer-key
  "COMMAND's key on a board: the first hex digits of its SHA-256, the same in
  every kit, so a result names the scorer it was measured on."
  [command]
  (string/slice (util/sha256-hex (string/trim command)) 0 scorer-key-digits))

(def- ratio-scanner (regex-compile "^(-?[0-9]+(?:\\.[0-9]+)?)/([0-9]+(?:\\.[0-9]+)?)$"))
(def- decimal-scanner (regex-compile "^-?[0-9]+(?:\\.[0-9]+)?$"))

(defn score-value
  "SCORE's number, higher is better: N/M reads as their ratio, a decimal as
  itself; nil for anything else."
  [score]
  (when (string? score)
    (if-let [g (regex-groups ratio-scanner score)]
      (let [n (scan-number (g 0)) d (scan-number (g 1))]
        (when (and n d (pos? d)) (/ n d)))
      (when (regex-find decimal-scanner score) (scan-number score)))))

(defn full-score?
  "Whether SCORE is N/M with N = M: every check passing."
  [score]
  (truthy? (and (string? score) (string/find "/" score) (= 1 (score-value score)))))

(defn message-order
  "Where MESSAGE, a platform message id, sits in its thread: the id when it is
  a number -- Discord's grow with time, the same for every kit -- else nil."
  [message]
  (and (string? message) (not (empty? message)) (all |(<= 48 $ 57) message) (scan-number message)))

(def thread-asks
  "Peer key -> where each line a person typed in the team's thread sits
  (message-order, else the moment this kit heard it), newest first: each
  opens a task of its own, and the board's results before it fold none of
  its answers (board-answer-text)."
  @{})

(def thread-asks-kept "How many of a thread's person lines thread-asks keeps: the newest." 64)

(defn note-thread-ask
  "Keep that a person typed MESSAGE-ID in THREAD-ID, when it is a team's
  thread: the line opens a task there. Its place, or nil."
  [host thread-id message-id]
  (when (and thread-id (thread-slots host thread-id))
    (def order (or (message-order message-id) (util/now-ms)))
    (def key (peer-key host thread-id))
    (def asks (sort (distinct [order ;(or (thread-asks key) [])]) >))
    (put thread-asks key (array/slice asks 0 (min (length asks) thread-asks-kept)))
    order))

(defn board-task-start
  "Where the task ASK-ID -- the message an answer answers -- belongs to
  opened on THREAD-ID's board: the newest line the person typed there at or
  before ASK-ID, nil when none (the thread's start). An ask whose place is
  unknown belongs to the newest task."
  [host thread-id ask-id]
  (def asks (or (thread-asks (peer-key host thread-id)) []))
  (def at (message-order ask-id))
  (if at (find |(<= $ at) asks) (first asks)))

(var board-since
  "Nil, or a place in the thread (post-order): board-posts then reads only
  the posts made from there on -- one task's, as board-answer-text ranks them."
  nil)

(defn post-order
  "Where POST sits in its thread: its message's place (message-order), else
  the moment this kit kept it."
  [post]
  (or (message-order (post :message)) (post :at)))

(defn board-posts
  "THREAD-ID's board posts, newest first: only those posted since
  board-since when it is set to a place."
  [host thread-id]
  (def posts (or (team-posts (peer-key host thread-id)) @[]))
  (def since board-since)
  (if since (filter |(>= (post-order $) since) posts) posts))

(defn record-board-post
  "Keep POST on THREAD-ID's board, once per message. POST, or nil when the
  board had it."
  [host thread-id post]
  (def key (peer-key host thread-id))
  (def posts (or (team-posts key) @[]))
  (def message (post :message))
  (unless (and message (find |(= message ($ :message)) posts))
    (put team-posts key @[post ;posts])
    post))

(defn note-board-post
  "Keep CANDIDATE on its thread's board when it is a post a bot made in the
  slot it holds there -- never one claiming another bot's slot. The post, or nil."
  [host candidate]
  (def thread (source-field candidate "thread_id"))
  (def user (source-field candidate "user_id"))
  (def text (get candidate "text"))
  (when (and thread user (candidate-bot? candidate) (string? text))
    (when-let [[kind slot score words scorer] (parse-board-line text)]
      (when (= slot (slot-of host thread user (candidate-room host candidate)))
        (record-board-post host thread @{:kind kind :slot slot :user user :score score
                                         :value (score-value score) :text words :scorer scorer
                                         :message (source-field candidate "message_id")
                                         :at (util/now-ms)})))))

(defn board-posts-in-order
  "THREAD-ID's board posts in the order they came in the thread, oldest first."
  [host thread-id]
  (sort-by post-order (reverse (board-posts host thread-id))))

(defn board-scorer-posts
  "THREAD-ID's SCORER posts, the first posted first."
  [host thread-id]
  (filter |(= "SCORER" ($ :kind)) (board-posts-in-order host thread-id)))

(defn board-scorer
  "The command THREAD-ID's first SCORER post names, its backticks off, or nil."
  [host thread-id]
  (when-let [post (first (board-scorer-posts host thread-id))] (scorer-command (post :text))))

(defn post-scorer-key
  "The key of the scorer POST is, when it is a SCORER post -- its command's
  -- else the key of the scorer it names, or nil."
  [post]
  (if (= "SCORER" (post :kind)) (scorer-key (scorer-command (post :text))) (post :scorer)))

(defn board-default-scorer
  "The key of THREAD-ID's first scorer: the first SCORER post's, else the
  first posted result's that names one, else nil. A result that names no
  scorer ranks under it."
  [host thread-id]
  (def posts (board-posts-in-order host thread-id))
  (def opener (or (find |(= "SCORER" ($ :kind)) posts) (find |(and ($ :value) ($ :scorer)) posts)))
  (and opener (post-scorer-key opener)))

(defn result-scorer
  "The key of the scorer ENTRY -- a posted result, or a verify of this bot's
  -- ranks under: the one it names, else DEFAULT, the board's first."
  [default entry]
  (or (get entry :scorer) default))

(defn verify-scorer
  "The key of the scorer COMMAND runs on THREAD-ID's board: the SCORER
  post's whose command it is or wraps -- a cd or a variable around it -- the
  longest such, else COMMAND's own."
  [host thread-id command]
  (def command (string/trim command))
  (var named nil)
  (each post (board-scorer-posts host thread-id)
    (def said (scorer-command (post :text)))
    (when (and (not (empty? said)) (string/find said command)
               (or (nil? named) (> (length said) (length (named 0)))))
      (set named [said post])))
  (if named (post-scorer-key (named 1)) (scorer-key command)))

(defn board-scores-of
  "What this bot's verifies on THREAD-ID's board measured, newest first."
  [host thread-id]
  (or (board-scores (peer-key host thread-id)) @[]))

(defn board-scores-under
  "This bot's verifies on THREAD-ID's board measured on SCORER, a scorer's
  key, newest first."
  [host thread-id scorer]
  (def default (board-default-scorer host thread-id))
  (filter |(= scorer (result-scorer default $)) (board-scores-of host thread-id)))

(defn best-entry
  "The entry of ENTRIES -- tables with :value and :at -- whose value is
  highest, the earliest of equals; nil when none carries a value."
  [entries]
  (var best nil)
  (each entry entries
    (def value (entry :value))
    (when (and value (or (nil? best) (> value (best :value))
                         (and (= value (best :value)) (< (entry :at) (best :at)))))
      (set best entry)))
  best)

(defn board-races
  "The keys of the scorers THREAD-ID's posted results were measured on, the
  first result's first: one race each. Nil stands for the one race of
  results that name no scorer on a board that has none."
  [host thread-id]
  (def default (board-default-scorer host thread-id))
  (def races @[])
  (var none false)
  (each post (board-posts-in-order host thread-id)
    (when (post :value)
      (def s (result-scorer default post))
      (if (nil? s)
        (unless none (set none true) (array/push races nil))
        (unless (index-of s races) (array/push races s)))))
  races)

(defn board-standing
  "Each slot's best posted result on THREAD-ID's board measured on SCORER --
  a scorer's key, the board's first by default -- best first: @[@{:slot
  :user :score :value :at :scorer} ...]. A result counts once it is posted,
  and ranks only against results from its own scorer, so every kit ranks
  the same thread alike: by value, and equals by which post came first."
  [host thread-id &opt scorer]
  (def default (board-default-scorer host thread-id))
  (def scorer (if (= scorer :default) default scorer))
  (def rows
    (seq [user :in (or (thread-slots host thread-id) [])
          :let [best (best-entry (seq [post :in (board-posts host thread-id)
                                       :when (and (= user (post :user)) (post :value)
                                                  (= scorer (result-scorer default post)))]
                                   (merge post @{:at (post-order post)})))]
          :when best]
      @{:slot (best :slot) :user user :score (best :score) :value (best :value) :at (best :at) :scorer scorer}))
  (sort rows (fn [a b] (or (> (a :value) (b :value))
                           (and (= (a :value) (b :value)) (< (a :at) (b :at)))))))

(defn board-leader
  "The best posted result on THREAD-ID's board measured on SCORER (the
  board's first scorer for :default), or nil while nobody posted a score there."
  [host thread-id &opt scorer]
  (first (board-standing host thread-id (if (nil? scorer) :default scorer))))

(defn board-leaders
  "The best posted result under each scorer THREAD-ID's results were
  measured on, the first scorer's first: each task's leader."
  [host thread-id]
  (seq [scorer :in (board-races host thread-id)
        :let [leader (board-leader host thread-id scorer)]
        :when leader]
    leader))

# ------------------------------------------------------------ hearing the thread while a turn runs

(defn peer-who
  "Who said CANDIDATE, a line heard in a thread, as a lane there is told: a
  peer's slot, then its name."
  [host candidate]
  (def thread (source-field candidate "thread_id"))
  (def user (source-field candidate "user_id"))
  (def slot (and (candidate-bot? candidate) (slot-of host thread user)))
  (string (if slot (string "s" slot ", ") "") (or (source-field candidate "user_name") user)))

(defn peer-final?
  "Whether CANDIDATE is a bot's line that opens as its talk's final answer."
  [candidate]
  (and (candidate-bot? candidate) (opens-final-answer? (get candidate "text"))))

(defn heard-after-final?
  "Whether CANDIDATE, a bot's line, came after the final answer that closed
  its thread's talk -- as the final answer itself did not."
  [host candidate]
  (def thread (source-field candidate "thread_id"))
  (def final (and thread (talk-finals (peer-key host thread))))
  (truthy? (and final (candidate-bot? candidate) (not= final (source-field candidate "message_id")))))

(defn heard-frame
  "What a line heard while a turn runs is to that turn: a post on the board,
  a peer's word, or a person's line said to someone else -- context to weigh
  while it keeps working, never an ask of its own."
  [host candidate]
  (def who (peer-who host candidate))
  (def kind (and (candidate-bot? candidate) (get (parse-board-line (get candidate "text")) 0)))
  (cond
    (= kind "SOLVED")
    (string "[A SOLVED post from your peer " who " reached you while you work. Re-run it once with the "
            "board's scorer (channel_board_verify). If it reproduces, post ADOPT and end your turn with your "
            "answer; if it does not, post FAIL with what you saw and keep going.]")
    kind
    (string "[A " kind " post from your peer " who " reached you on the thread's board while you work: "
            "a claim until your own verify reproduces it. Weigh it and keep working.]")
    (peer-final? candidate)
    (string "[Your peer " who " posted the thread's final answer while you work: the talk is closed, and "
            "nothing posted in it now wakes anyone. End your turn with exactly NO_REPLY, unless the final "
            "answer is wrong or misses something you found: then say only that, in a few lines.]")
    (candidate-bot? candidate)
    (string "[Your peer " who " posted this in the thread while you work. Your answer goes up as a reply "
            "to it, which wakes it: build on it, with only what you add, correct or dispute and never a "
            "second copy of what it said, and answer exactly NO_REPLY when you have nothing to add.]")
    "[Said in the thread while you work, to someone else: context, not an ask of you. Keep working unless it changes your task.]"))

(defn- with-text
  "A copy of CANDIDATE saying TEXT."
  [candidate text]
  (merge candidate @{"text" text}))

(defn heard-ask
  "The ask that carries CANDIDATE, framed as a line heard (heard-frame), into
  LANE's running turn. It binds no address: a reply to a peer's message is
  the peer's."
  [host candidate lane]
  (def text (let [t (get candidate "text")] (if (string? t) t "")))
  (def ask (host-call :build-ask host (with-text candidate (string (heard-frame host candidate) "\n" text))
                      (lane :session-id) true))
  (put ask :message-id nil)
  ask)

(defn woken-frame
  "What a peer's ask is to the turn it wakes: a line to answer for as long
  as the talk needs, or to close the talk on with its final answer."
  [host candidate]
  (def who (peer-who host candidate))
  (string "[Your peer " who " wakes you with the line below. When it needs your answer -- a question put "
          "to you, a claim you dispute or can correct, a part of the work it hands you -- give only that: it "
          "goes up as a reply that wakes " who ", and the talk goes on for as long as that takes. When it "
          "needs nothing more from you -- you agree, and nothing between you is open -- close the talk: write "
          "the final answer for the person who asked -- the thread's settled result whole: what holds, what "
          "was corrected, what is still open -- beginning with the line FINAL ANSWER. It goes up as the "
          "thread's final answer and wakes no one. A wake is never answered with NO_REPLY: the talk ends in "
          "its final answer.]"))

(defn woken-ask
  "CANDIDATE, a peer's ask peer-run numbered, framed as the turn it wakes
  (woken-frame); any other candidate as it is."
  [host candidate]
  (if (int? (get (candidate-source candidate) "peer_turn"))
    (with-text candidate (string (woken-frame host candidate) "\n" (or (get candidate "text") "")))
    candidate))

(defn final-answer-ask
  "The ask that has LANE write its talk's final answer once it met CANDIDATE,
  the peer's line that woke it, with silence (ask-for-final-answer). It binds
  no address and carries no message."
  [host candidate lane]
  (def who (peer-who host candidate))
  (def ask (host-call :build-ask host
                      (with-text candidate
                        (string "[Your peer " who " woke you with a line you answered NO_REPLY: nothing between "
                                "you is open, so the talk ends now, in its final answer. Write it for the person "
                                "who asked -- the thread's settled result whole: what holds, what was corrected, "
                                "what is still open -- beginning with the line FINAL ANSWER. It goes up as the "
                                "thread's final answer and wakes no one.]"))
                      (lane :session-id) true))
  (put ask :message-id nil)
  ask)

(def steering-kinds
  "The board posts that can change what a running peer does next: an
  approach taken, the scorer, a measured gain, an idea ruled out, the task
  solved. An ADOPT waits for its next ask."
  ["CLAIM" "SCORER" "FINDING" "FAIL" "SOLVED"])

(defn steering-line?
  "Whether CANDIDATE is worth cutting into a running turn for: a person's
  line, a peer's board post of one of steering-kinds, or a peer's untagged
  line -- its answer, or what it says to the thread -- which the turn builds
  on and answers as a reply to."
  [candidate]
  (or (not (candidate-bot? candidate))
      (let [kind (get (parse-board-line (get candidate "text")) 0)]
        (if kind (truthy? (index-of kind steering-kinds)) true))))

(defn hear-in-running-turn
  "Steer this bot's running turn in CANDIDATE's thread with CANDIDATE -- a
  peer's line, or a person's line said to someone else -- when the thread
  has peers and the turn is running: a team hears every line of its thread
  while it works. True when it steered."
  [host candidate]
  # A line that is no ask of this bot reaches it this way and no other: a
  # settled lane keeps it as the context of its next ask (observe-candidate).
  (def thread (source-field candidate "thread_id"))
  (def lane (and thread (thread-peers host thread (candidate-room host candidate))
                 (host-call :thread-lane host candidate)))
  # A talk its final answer closed steers nothing more; the final answer
  # itself reaches the running turn once.
  (when (and lane (lane :active-turn-id) (steering-line? candidate)
             (not (heard-after-final? host candidate)))
    # A peer's untagged line is what the answer of the turn it steers in
    # builds on: it goes up as a reply to it (deliver-answer). A board post
    # is a status line, and a person's line said to someone else is theirs.
    (host-call :continue-lane host lane (heard-ask host candidate lane)
               :heard (and (candidate-bot? candidate) (nil? (parse-board-line (get candidate "text")))
                           (source-field candidate "message_id")))
    true))

# ------------------------------------------------------------ the brief

(defn board-paragraph
  "What a team's board is to a lane in its thread: who holds which slot, the
  rules the team cell keeps, and the tools that post, measure and read."
  [host thread-id peers &opt room]
  (def self (host-self-id host))
  (def slots (or (thread-slots host thread-id room) []))
  (def others (seq [[i id] :pairs slots :unless (= id self)]
                (string "@" (or (get (find |(= id ($ 0)) (or peers [])) 1) id) " is s" (inc i))))
  (string "This thread is a team's board: the person named " (length slots) " bots together. You are s"
          (or (slot-of host thread-id self room) 0) "; " (string/join others ", ") ". Each of you takes the "
          "whole task at once with an approach of your own, and you talk only through tagged posts here: every "
          "post a peer makes reaches your running turn as a note. When the ask is one task with a measurable "
          "outcome, work it this way. "
          "1. Post a CLAIM naming your approach, one no peer has claimed. "
          "2. One scorer per task: the ask's, else the first failing repro any of you posts as SCORER, the "
          "command in backticks; an ask of several tasks gets one SCORER each. A score comes only from "
          "channel_board_verify (thread \"" thread-id "\", command \"...\", directory \"<your working copy>\"), "
          "which runs your task's scorer and puts your score on your card. The scorer prints the score alone on "
          "its last line, higher is better: N/M, or a number (negate a time or a size); its stderr is never read. "
          "3. Post only measured progress: FINDING when your score improved -- what changed and why it works -- "
          "and FAIL for an idea ruled out, so no peer retries it. No chatter, and no @mentions: a mention asks a "
          "peer for a turn. "
          "4. A peer's post is a claim until your own verify reproduces it: ADOPT only then, and keep a "
          "variation of your own. "
          "5. When two of you collide on one approach or one file, the later poster says how you split it, and moves. "
          "6. After 3 verifies without an improvement, switch to a structurally different approach no peer is "
          "on, and CLAIM it. "
          "7. When your score reaches the target, commit, run channel_board_promote (thread \"" thread-id
          "\", repository \"<repo>\", commit \"<commit>\") and post SOLVED naming the branch. When a peer posts "
          "SOLVED, re-run it once: ADOPT and end your turn if it reproduces, FAIL and keep going if not. "
          "8. Each scorer's best verified result is posted as its task's answer -- a result ranks only against "
          "results from its own scorer, and the kit folds the rest -- so end your turn with your full answer "
          "either way. "
          "Post with channel_board_post (thread \"" thread-id "\", kind claim, text \"...\") -- or scorer, "
          "finding, fail, adopt, solved; a scored post carries your newest verify's score itself -- and read "
          "the board with channel_board_read (thread \"" thread-id "\"). An ask that is no single measurable "
          "task -- a question, a status, an opinion -- skips the board and is talked through here instead: "
          "whoever has an answer first posts it whole, a peer's post reaches your running turn, and your answer "
          "then goes up as a reply to it -- a reply wakes the peer it answers -- with only what you add, correct "
          "or dispute, never a second copy of what it said, or exactly NO_REPLY when you have nothing to add. To "
          "ask a peer something, @mention it or reply to its message: either wakes it, and it answers you here. "
          (talk-end-sentences)))

# ------------------------------------------------------------ the tools a lane calls

(defn board-host
  "The running channel PLATFORM names."
  [platform]
  (or (find |(= (string/ascii-lower (string platform)) (string/ascii-lower ($ :id))) (values hosts))
      (errorf "no %s channel is running" platform)))

(defn board-lane
  "HOST's lane in THREAD-ID: the one running a turn there, else the one
  active there last; nil when HOST has none there."
  [host thread-id]
  (def found (filter |(or (= thread-id (get-in $ [:target :thread-id])) (= thread-id (get-in $ [:target :channel-id])))
                     (values (host :lanes))))
  (or (find |($ :active-turn-id) found)
      (first (sort-by |(- ($ :last-active-ms)) found))))

(defn stored-thread-room
  "The room session the store keeps for THREAD-ID on HOST's platform -- the
  one active last -- or nil."
  [host thread-id]
  (def prefix (get-in host [:platform :session-prefix]))
  (def mark (string "-t" thread-id))
  (some (fn [s]
          (def id (s :id))
          (def target (and (string? id) (string/find mark id) (session-target prefix id)))
          (when (and target (= thread-id (target :thread-id))) (target-room-id prefix target)))
        (store/sessions (organism/store))))

(defn board-target
  "[TARGET ROOM]: where a post on THREAD-ID's board goes, and the room
  session its slots are kept in -- a lane of HOST's there (board-lane), else
  the thread's room as the store keeps it. An error when HOST has neither."
  [host thread-id]
  # Never the turn running there: a post needs the surface and the slot, and
  # the thread's room names both, whoever calls it.
  (def prefix (get-in host [:platform :session-prefix]))
  (if-let [lane (board-lane host thread-id)]
    [(lane :target) (target-room-id prefix (lane :target))]
    (let [room (or (stored-thread-room host thread-id)
                   (errorf "no lane or room of this bot's is in %s" thread-id))]
      [(session-target prefix room) room])))

(defn post-on-board
  "Post one KIND line as this bot on THREAD-ID's board, to TARGET, naming
  the key SCORER when it carries one, and keep it there; ROOM is the room
  session the thread's slots are kept in. @{:posted :message :line :error}."
  [host target thread-id kind text &named score scorer room]
  (def slot (or (slot-of host thread-id (host-self-id host) room)
                (errorf "this bot holds no slot on the board of %s" thread-id)))
  (def line (board-line kind slot text :score score :scorer scorer))
  (def [posted ids failure] (host-call :host-post host target line :ping false
                                       :what (string (string/ascii-lower kind) " post on " thread-id "'s board")))
  (when posted
    (note-thread-spoken thread-id)
    (record-board-post host thread-id @{:kind kind :slot slot :user (host-self-id host)
                                        :score score :value (score-value score)
                                        :text (get (parse-board-line line) 3) :scorer scorer
                                        :message (first ids) :at (util/now-ms)}))
  @{:posted (truthy? posted) :message (first ids) :line line :error (unless posted (string failure))})

(defn board-post
  "Post one KIND line -- claim, scorer, finding, fail, adopt, solved -- as
  this bot on THREAD's board, from any turn or none. A FINDING, ADOPT or
  SOLVED carries this bot's newest verified score, never a typed one, and
  the key of the scorer that measured it; a SCORER, its own command's key.
  SOLVED only after a verify reached the target."
  [thread kind text &named platform]
  (def host (board-host (or platform "discord")))
  (def [target room] (board-target host thread))
  (def kind (board-kind kind))
  (def newest (first (board-scores-of host thread)))
  (def scored (index-of kind scored-kinds))
  (def score (when scored
               (or (get newest :score)
                   (errorf "a %s post carries a measured score: run channel_board_verify on %s first" kind thread))))
  (when (and (= kind "SOLVED") (not (get newest :solved)))
    (errorf "SOLVED takes a verify that reached the target; the newest measured %s" score))
  (post-on-board host target thread kind text :score score :room room
                 :scorer (cond scored (get newest :scorer)
                               (= kind "SCORER") (scorer-key (scorer-command text)))))

(def scorer-timeout-seconds "How long one scorer run may take before channel_board_verify calls it failed." 900)

(defn run-scorer
  "[OUTPUT EXIT-CODE SHOWN] of COMMAND run by bash in DIRECTORY, cut off
  after TIMEOUT seconds with every process it started: OUTPUT what it
  printed, the only text its score is read from, EXIT-CODE :timeout when the
  cut fell, and SHOWN that with what it wrote to stderr under a stderr line."
  [command directory timeout]
  # The kit's run-bounded (speech.janet) runs where this process stands; a
  # scorer runs in its working copy, and a cut takes its whole tree.
  # bash on POSIX, as the kit always ran it; on Windows Git for Windows'
  # shell (util/shell-argv), its tree in a job so the cut takes it whole.
  (def proc (util/enroll (os/spawn (if util/windows? (util/shell-argv command) ["bash" "-c" command])
                                   :p (merge @{:out :pipe :err :pipe :in :pipe}
                                             (if directory {:cd directory} {})))))
  (ev/close (proc :in))
  (def out @"")
  (def err @"")
  (def code (try (ev/with-deadline timeout
                   (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all err))
                   (os/proc-wait proc))
              ([_] (util/kill-tree proc) (try (os/proc-wait proc) ([_] nil)) :timeout)))
  (try (os/proc-close proc) ([_] nil))
  (util/release proc)
  (def r {:code code :out (string out) :err (string err)})
  (def output (or (r :out) ""))
  (def errors (or (r :err) ""))
  [output (r :code) (if (util/blank? errors) output (string output (if (string/has-suffix? "\n" output) "" "\n") "stderr:\n" errors))])

(defn scorer-cut?
  "Whether exit CODE says the scorer never reached its last line: :timeout
  when the cut fell (124 from a `timeout' inside the command), 128+N when a
  signal ended it, or no code at all."
  [code]
  (or (= code :timeout) (nil? code) (and (int? code) (or (= code 124) (> code 128) (neg? code)))))

(def- stated-score-scanner
  (regex-compile "\\bscore\\s*[:=]\\s*(-?[0-9]+(?:\\.[0-9]+)?(?:/[0-9]+(?:\\.[0-9]+)?)?)" :icase true))

(defn scorer-score
  "The score OUTPUT, a scorer's stdout, ends on: the last `score: S' (or
  `score=S') it prints, `score' a word of its own, else its last line that
  is not blank when that line is wholly N/M or a number; nil for anything
  else, a score with no value such as N/0 among it."
  [output]
  # The colon or equals sign is required and `score' must start a word: a
  # progress line naming a path like /scratch/score-141/7 is not a score. The
  # last line must be the score alone: a number taken from a line like
  # `cat: /proc/2714128/environ' is a pid.
  (var said nil)
  (var at 0)
  (var hit nil)
  (while (set hit (regex-find stated-score-scanner output at))
    (def [a b] ((hit 2) 1))
    (set said (string/slice output a b))
    (set at (max (inc (hit 0)) (hit 1))))
  (def score (or said (last (filter |(not (empty? $)) (map string/trim (string/split "\n" output))))))
  (when (and score (score-value score)) score))

(defn card-score-line
  "The row a lane's card shows for this bot on THREAD-ID's board: its newest
  score, its best on the same scorer, and that scorer's leader when that is
  a peer."
  [host thread-id]
  (def newest (first (board-scores-of host thread-id)))
  (def scorer (result-scorer (board-default-scorer host thread-id) newest))
  (def scores (board-scores-under host thread-id scorer))
  (def best (best-entry scores))
  (def leader (board-leader host thread-id scorer))
  (def peer-leads (and leader (not= (leader :user) (host-self-id host))))
  (string "score " (get newest :score)
          (if (and best (not= best (first scores))) (string " · best " (best :score)) "")
          (if peer-leads (string " · board s" (leader :slot) " " (leader :score)) "")))

(defn board-verify
  "Run THREAD's scorer -- COMMAND, else the board's first SCORER post -- in
  DIRECTORY, keep the score it ends on as this bot's under the key of the
  scorer it ran, and put it on the card: the only source of a score on the
  board. A score improves, plateaus and leads only among scores from its own
  scorer. TARGET is the value that solves the task; N/M solves at M/M
  without one. @{:score :improved :best :solved :plateau :leader :scorer :exit :output}."
  [thread &named command directory target timeout platform]
  (def [host lane] (running-answer "channel_board_verify" (or platform "discord") nil thread nil))
  (def command (or command (board-scorer host thread)
                   (error "no scorer: pass command, or post the command as SCORER first")))
  (def scorer (verify-scorer host thread command))
  (def timeout (or timeout scorer-timeout-seconds))
  # Only what it printed is read for the score: its stderr lands after its last line.
  (def [output code shown] (run-scorer command directory timeout))
  # A cut run printed only what came before the cut: an early part's N/M is
  # not the score the whole run ends on, so it scores nothing.
  (when (scorer-cut? code)
    (errorf "the scorer was cut off (%s) before its last line, so it scores nothing:\n%s"
            (if (= code :timeout) (string "at its " timeout " s bound") (string "exit " code))
            (or (text-end shown 1200) "")))
  (def score (or (scorer-score output)
                 (errorf "the scorer printed no score (exit %s): its last line must be N/M or a number alone, and stderr is not read:\n%s"
                         (string code) (or (text-end shown 1200) ""))))
  (def value (score-value score))
  (def before (best-entry (board-scores-under host thread scorer)))
  (def improved (or (nil? before) (> value (before :value))))
  (def solved (if target (>= value target) (full-score? score)))
  (def key (peer-key host thread))
  (put board-scores key @[@{:score score :value value :at (util/now-ms) :improved improved
                            :solved solved :scorer scorer}
                          ;(or (board-scores key) [])])
  (put board-card-lines (lane :session-id) (card-score-line host thread))
  (def history (board-scores-under host thread scorer))
  (def flat (and (>= (length history) 4) (not (some |($ :improved) (array/slice history 0 3)))))
  (def leader (board-leader host thread scorer))
  @{:score score :improved improved :best (get (best-entry history) :score) :solved solved
    :plateau (and flat "3 verifies without an improvement: switch to a structurally different approach no peer is on, and CLAIM it")
    :leader (and leader (string "s" (leader :slot) " " (leader :score)))
    :scorer scorer :exit code :output (or (text-end shown 1500) "")})

(defn board-read
  "THREAD's board as this bot's kit holds it: the slots, the first scorer
  and every SCORER post with its key, every post oldest first, each slot's
  best measured result under each scorer, and this bot's own scores -- each
  named by its scorer's key once the board ranks more than one."
  [thread &named platform]
  (def host (board-host (or platform "discord")))
  (def self (host-self-id host))
  (def peers (or (thread-peers host thread) []))
  (def default (board-default-scorer host thread))
  (def races (board-races host thread))
  (def several (> (length races) 1))
  @{:you (slot-of host thread self)
    :slots (seq [[i id] :pairs (or (thread-slots host thread) [])]
             [(inc i) (if (= id self) "you" (or (get (find |(= id ($ 0)) peers) 1) id))])
    :scorer (board-scorer host thread)
    :scorers (seq [post :in (board-scorer-posts host thread)]
               (string (post-scorer-key post) " s" (post :slot) " `" (scorer-command (post :text)) "`"))
    :posts (seq [post :in (reverse (board-posts host thread))]
             (string (post :kind) " s" (post :slot) (if (post :score) (string " · score " (post :score)) "")
                     (if (and (post :value) (post :scorer)) (string " · scorer " (post :scorer)) "")
                     " · " (post :text)))
    :standing (seq [scorer :in races row :in (board-standing host thread scorer)]
                (string "s" (row :slot) " " (row :score) (if (and several scorer) (string " · scorer " scorer) "")))
    :yours (seq [e :in (reverse (board-scores-of host thread))]
             (string (e :score) (if several (string " · scorer " (result-scorer default e)) "")))})

(def- board-locks "The board files a promote in this process holds." @{})

(defn- board-move
  "Promote COMMIT to REF in REPOSITORY for BOARD when VALUE (score SCORE)
  beats the value the board's best holds -- under a lock, the ref moved by
  compare-and-swap: what the kit's bash script did with flock(1), here with
  the port's own lock (sys/try-lock: fcntl, LockFileEx on Windows), which
  MinGit's shell lacks.  Answers what the script printed."
  [repository board ref commit value score]
  (def common-r (util/run ["git" "-C" repository "rev-parse" "--git-common-dir"]))
  (unless (zero? (common-r :code)) (break (string/trim (string (common-r :out) (common-r :err)))))
  (def common (let [c (string/trim (common-r :out))]
                (if (util/absolute? c) c (util/path-join repository c))))
  (util/mkdirp (util/path-join common "board"))
  (def file (util/path-join common "board" board))
  (def lock-path (string file ".lock"))
  # The OS lock is the process's (fcntl's is per process): fibers of this
  # one wait their turn by the table first.
  (while (board-locks lock-path) (ev/sleep 0.02))
  (put board-locks lock-path true)
  (var lock nil)
  (defer (do (when lock (sys/unlock lock)) (put board-locks lock-path nil))
    (while (nil? (set lock (sys/try-lock lock-path))) (ev/sleep 0.02))
    (def old-r (util/run ["git" "-C" repository "rev-parse" "-q" "--verify" ref]))
    (def old (when (zero? (old-r :code)) (string/trim (old-r :out))))
    (def held-text (when (util/file? file) (string/trimr (string (slurp file)) "\n")))
    (def held (when held-text (scan-number (or (first (string/split " " held-text)) ""))))
    (if (and held (not (> (scan-number value) held)))
      (string "kept " held-text " " (or old ""))
      (let [u (util/run ["git" "-C" repository "update-ref" ref commit
                         (or old "0000000000000000000000000000000000000000")])]
        (if (zero? (u :code))
          (do (spit file (string value " " score "\n"))
            (string "promoted " value " " score " " commit))
          (string/trim (string (u :out) (u :err))))))))

(defn board-promote
  "Move the best branch of the scorer this bot's newest verify ran on THREAD
  -- board/THREAD-KEY in REPOSITORY, KEY that scorer's, board/THREAD for a
  verify that named none -- to COMMIT when that score beats the score the
  branch holds: a compare-and-swap under a lock, so no bot overwrites a
  better result. @{:promoted :branch :score :said}."
  [thread repository commit &named platform]
  (def [host] (running-answer "channel_board_promote" (or platform "discord") nil thread nil))
  (def newest (or (first (board-scores-of host thread))
                  (errorf "nothing to promote: run channel_board_verify on %s on the commit first" thread)))
  (def board (string thread (if (newest :scorer) (string "-" (newest :scorer)) "")))
  (def branch (string "board/" board))
  (def resolved (util/run ["git" "-C" repository "rev-parse" "--verify" (string commit "^{commit}")]))
  (unless (zero? (resolved :code))
    (errorf "%s names no commit in %s: %s" commit repository (string/trim (resolved :err))))
  (def sha (string/trim (resolved :out)))
  (def said (string/trim (board-move repository board (string "refs/heads/" branch) sha
                                     (string/format "%f" (newest :value)) (string (newest :score)))))
  @{:promoted (string/has-prefix? "promoted" said) :branch branch :score (newest :score) :said said})

# ------------------------------------------------------------ the one answer

(defn board-answer-text
  "[TEXT LEADER]: TEXT, or the silent sentinel when LANE answers in a team's
  thread where a peer holds the best measured result under every scorer
  results were posted on for the task ASK-ID -- the message the answer
  answers -- belongs to: each scorer's best verified result writes its
  task's one answer. A task opens at the line the person typed
  (board-task-start): results posted before it fold none of its answers. A
  board nobody measured anything on folds nothing. LEADER is the row of the
  peer's result that folded it."
  [host lane text &opt ask-id]
  (def thread (get-in lane [:target :thread-id]))
  (def self (host-self-id host))
  (def leaders (when (and thread (string? text) (not (host-call :silent-answer? text)) (thread-slots host thread))
                 (def was board-since)
                 (set board-since (board-task-start host thread ask-id))
                 (defer (set board-since was) (board-leaders host thread))))
  (if (or (empty? (or leaders [])) (find |(= self ($ :user)) leaders))
    [text nil]
    (do (note-thread-spoken thread)
      ["SILENT" (first leaders)])))

(defn folded-line
  "The one line a card settles to when its answer folded under LEADER, a
  peer's result (board-answer-text): who writes the task's answer, and on
  what score."
  [leader]
  (string "Answer folded: s" (leader :slot) " leads this task" (if (leader :score) (string " at " (leader :score)) "")
          ", so its answer is the one posted"))

(defn forget-board
  "Drop what HOST's kit holds of THREAD-ID's board: its slots, posts, scores
  and final answer -- the room's state keeps the slots."
  [host thread-id]
  (def key (peer-key host thread-id))
  (each t [thread-slots-table team-posts board-scores talk-finals thread-asks] (put t key nil)))

# ------------------------------------------------------------ the tools

(defn- board-json [value]
  (json/encode (if (dictionary? value) (tabseq [[k v] :pairs value] (string k) v) value)))

(defn board-post-tool
  "channel_board_post: one tagged post on a team's board."
  [input ctx]
  (board-json (board-post (input "thread") (input "kind") (or (input "text") "") :platform (input "platform"))))

(defn board-verify-tool
  "channel_board_verify: run the board's scorer, the only source of a score."
  [input ctx]
  (board-json (board-verify (input "thread") :command (input "command") :directory (input "directory")
                            :target (input "target") :timeout (input "timeout_seconds") :platform (input "platform"))))

(defn board-read-tool
  "channel_board_read: the board as this bot's kit holds it."
  [input ctx]
  (board-json (board-read (input "thread") :platform (input "platform"))))

(defn board-promote-tool
  "channel_board_promote: move the scorer's best branch to a commit, by compare-and-swap."
  [input ctx]
  (board-json (board-promote (input "thread") (input "repository") (input "commit") :platform (input "platform"))))
