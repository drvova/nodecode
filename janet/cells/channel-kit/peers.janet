# channel-kit/peers.janet -- bots that share a thread: its peers, their talk
# and its one final answer, and the one bot that owns an ask several reach.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (host.lisp's peer half:
# thread-peers, note-thread-peers, note-asked-peers, note-called-peers,
# mark-peer, peer-run, talk-final-p, talk-answer-text, ask-for-final-answer,
# peers-paragraph, peers-where, peer-addressed-text, addressed-bot-ids,
# known bots; owner.lisp's one-owner half: bot activity, thread posters,
# ask-reach, ask-rank, defer-to-owner, owner-paragraph; admission.lisp:
# candidate-mentioned-bots).
#
# A person who names two bots in one message asks both: each opens a thread
# off the message, the platform lets the first, and the second takes that
# thread for its own -- one question, one thread, both answers in it. The
# bots the message named beside this one are the thread's PEERS. What a peer
# posts there reaches this bot as the thread's context, and a line of its
# that mentions this bot is an ask (decide-inbound): two bots in a thread
# talk by naming each other -- an answer's @name of a peer is spelled as the
# platform's mention of it (peer-addressed-text) -- never by answering every
# line the other posts. Their talk ends in one final answer for the person
# (talk-final?): they answer each other for as long as a line needs an
# answer, and the bot a wake finds with nothing left open writes it -- an
# answer that opens with FINAL ANSWER, or the one a wake it met with silence
# asks it for (ask-for-final-answer) -- and it closes the talk in every kit:
# nothing posted after it wakes or steers anyone until a person types again.
# A thread's peers live in its room's state, so they outlast the process.
#
# A person's line can reach several bots at once: a thread a person shared
# with them, a line that names another bot or answers one of its messages.
# One bot owns it and the others keep it as the thread's context: the bot it
# points at (the author of the message it answers, then each it names), then
# the bots that posted in its thread before it, the latest first, then the
# rest by a digest of the thread and the bot's id -- what every kit in the
# room reads alike. The first ranked answers; each after it waits its place
# times owner-grace-seconds and takes the ask over only when no bot ranked
# before it showed itself in the thread meanwhile (note-bot-activity).
#
# The host's own functions these call -- build-ask, continue-lane,
# answer-message and the rest -- are defined after this file; host.janet
# hands them in through host-calls.

(def host-calls
  "The host's functions the peers and the team call, by keyword: host.janet
  defines them after this file and fills this table in."
  @{})

(defn host-call
  "Call the host's function NAME (host-calls) with ARGS."
  [name & args]
  ((or (host-calls name) (errorf "the channel host has no %s yet" name)) ;args))

(defn host-self-id
  "The id HOST's bot speaks as on its platform, or nil."
  [host]
  (get-in host [:policy :self-id]))

(defn peer-key
  "The key one thread or message of HOST's platform is kept under."
  [host id]
  (string (get-in host [:platform :id]) "/" id))

(defn candidate-room
  "The room session CANDIDATE was said in."
  [host candidate]
  (room-session-id (get-in host [:platform :session-prefix]) candidate))

(defn candidate-mentioned-bots
  "The other bots CANDIDATE's message mentions, as the adapter read them off
  the platform (source.mentioned_bots, [{id, name}]): @[[ID NAME] ...] in
  the order mentioned, empty when it names none."
  [candidate]
  (def bots (get (candidate-source candidate) "mentioned_bots"))
  (seq [entry :in (if (indexed? bots) bots [])
        :let [id (and (dictionary? entry) (entry "id"))]
        :when (and (string? id) (not (empty? id)))]
    [id (let [name (entry "name")] (if (and (string? name) (not (empty? name))) name id))]))

(defn- assoc-of [id pairs] (find |(= id ($ 0)) (or pairs [])))

(defn- distinct-by-id
  "PAIRS, [ID ...] each, the first of each id kept, in order."
  [pairs]
  (def seen @{})
  (seq [p :in pairs :unless (seen (p 0))] (put seen (p 0) true) p))

(defn- names-list
  "NAMES joined as a sentence lists them: a, b and c."
  [names]
  (case (length names)
    0 ""
    1 (names 0)
    (string (string/join (array/slice names 0 -2) ", ") " and " (last names))))

# ------------------------------------------------------------ the talk's end

(def thread-peers-key "The state key a thread's room keeps its peers under, [{id, name}]." "thread-peers")

(def thread-peers-table
  "Peer key -> the thread's peers, @[[ID NAME] ...], or :none for a thread
  read and found to have none."
  @{})

(def talk-wakes
  "Peer key -> the peer lines that woke this bot there since a person last
  typed a line in it, newest first: @[[MESSAGE-ID CANDIDATE] ...], a
  CANDIDATE given up (nil) once a silent answer to it asked for the talk's
  final answer (take-wake)."
  @{})

(def talk-finals
  "Peer key -> the final answer that closed the talk there since a person
  last typed a line in it: a peer's message id, or true for this bot's own."
  @{})

(def final-answer-heading
  "The line a talk's final answer opens with as the kit posts it -- what
  every peer's kit reads as the talk closed."
  "**Final answer**")

(def final-answer-scanner
  "A text that opens as a final answer: past any mentions, FINAL ANSWER or
  the heading, bold or not, and the line break after it."
  (regex-compile (string "^\\s*(?:(?:<[@#!][^>\\s]*>|@[\\w.-]+|\\[[^\\]\\n]*\\]\\([^)\\s]*\\))[ \\t,:]*)*"
                         "(?:#{1,6}[ \\t]*)?(?:\\*\\*|__)?[ \\t]*final answer\\b[ \\t]*[:.]?[ \\t]*"
                         "(?:\\*\\*|__)?[ \\t]*[:.]?[ \\t]*(?:\\r?\\n)?")
                 :icase true))

(defn opens-final-answer?
  "Whether TEXT opens as a talk's final answer (final-answer-scanner)."
  [text]
  (truthy? (and (string? text) (regex-find final-answer-scanner text))))

(defn final-answer-body
  "TEXT without the FINAL ANSWER line it opens with, if it does."
  [text]
  (def hit (regex-find final-answer-scanner text))
  (string/triml (string/slice text (if hit (hit 1) 0)) " \t\r\n"))

(defn final-answer-text
  "TEXT as its talk's final answer: under the heading, which takes the place
  of the FINAL ANSWER line it opened with, if it did."
  [text]
  (string final-answer-heading "\n" (final-answer-body text)))

(defn talk-closed?
  "Whether a final answer closed THREAD-ID's talk since a person last typed there."
  [host thread-id]
  (truthy? (and thread-id (talk-finals (peer-key host thread-id)))))

(defn take-wake
  "The candidate of MESSAGE-ID, a peer's line that woke this bot in
  THREAD-ID's talk, taken: once, then nil, as for any line that did not wake it."
  [host thread-id message-id]
  (when (and thread-id message-id)
    (when-let [wake (assoc-of message-id (talk-wakes (peer-key host thread-id)))]
      (def candidate (wake 1))
      (put wake 1 nil)
      candidate)))

(defn close-talk
  "THREAD-ID's talk, closed by FINAL: a peer's final answer's message id, or
  true for this bot's own."
  [host thread-id final]
  (when thread-id (put talk-finals (peer-key host thread-id) final)))

(defn talk-end-sentences
  "How a talk between bots in a thread ends, as each lane there is told."
  []
  (string "The talk ends in one final answer for the person. Answer a peer's line whenever "
          "it needs your answer -- a question put to you, a claim you dispute or can correct, a part of the "
          "work it hands you -- for as long as that takes, and only then: a reply that only agrees, thanks "
          "or repeats wakes your peer for nothing. When a peer's line wakes you and needs nothing more from "
          "you -- you agree, and nothing between you is open -- write the final answer instead: the "
          "thread's settled result whole, beginning with the line FINAL ANSWER. Once one of you posts it "
          "the talk is closed: nothing posted in it wakes anyone until the person types again."))

# ------------------------------------------------------------ a thread's peers

(defn read-thread-peers
  "The peers ROOM's state keeps, @[[ID NAME] ...], or nil."
  [room]
  (when (and room (session-exists? room))
    (try
      (when-let [text (store/state-get (organism/store) room thread-peers-key)]
        (def peers (json/decode text))
        (seq [entry :in (if (indexed? peers) peers [])
              :let [id (and (dictionary? entry) (entry "id"))]
              :when (string? id)]
          [id (let [name (entry "name")] (if (string? name) name id))]))
      ([e] (eprint "thread peers of " room " could not be read: " e) nil))))

(defn thread-peers
  "THREAD-ID's peers on HOST's platform, @[[ID NAME] ...]: the table's, else
  what its room ROOM keeps, read once."
  [host thread-id &opt room]
  (when thread-id
    (def key (peer-key host thread-id))
    (def known (thread-peers-table key))
    (cond (= known :none) nil
          known known
          (nil? room) nil
          (let [read (read-thread-peers room)]
            (put thread-peers-table key (if (empty? (or read [])) :none read))
            (unless (empty? (or read [])) read)))))

(defn note-thread-peers
  "PEERS, @[[ID NAME] ...], are THREAD-ID's peers beside any it had -- the
  table's, or what its room ROOM keeps. All of them, or nil when it has none."
  [host thread-id peers &opt room]
  (when thread-id
    (def had (thread-peers host thread-id room))
    (if (empty? (or peers []))
      had
      (let [all (distinct-by-id [;(or had []) ;peers])]
        (put thread-peers-table (peer-key host thread-id) all)
        all))))

(defn save-thread-peers
  "Write THREAD-ID's peers into its room's state, ROOM, so a later process knows them."
  [host thread-id room]
  (def peers (thread-peers host thread-id))
  (when (and peers room (session-exists? room))
    (try (store/state-put (organism/store) room thread-peers-key
                          (json/encode (seq [[id name] :in peers] @{"id" id "name" name})))
      ([e] (eprint "thread peers of " room " could not be kept: " e)))))

# ------------------------------------------------------------ bots this kit has seen

(def known-bots
  "Platform id -> @[[ID NAME] ...], newest first: the other bots this kit has
  seen post on that platform or be mentioned there -- what an @NAME of a bot
  no thread calls a peer yet is spelled from (addressable-bots)."
  @{})

(def known-bots-limit "How many bots known-bots keeps per platform: a bound, never a ledger." 64)

(defn note-known-bots
  "Learn the bots CANDIDATE shows -- its author when a bot, and each bot it
  mentions -- never this bot itself."
  [host candidate]
  (def self (host-self-id host))
  (def user (source-field candidate "user_id"))
  (def name (source-field candidate "user_name"))
  (def platform (get-in host [:platform :id]))
  (each [id bot-name] [;(if (and (candidate-bot? candidate) user name) [[user name]] [])
                       ;(candidate-mentioned-bots candidate)]
    (when (and (string? id) (string? bot-name) (not (empty? bot-name)) (not= id self))
      (def others (filter |(not= id ($ 0)) (or (known-bots platform) @[])))
      (put known-bots platform @[[id bot-name] ;(array/slice others 0 (min (dec known-bots-limit) (length others)))]))))

(defn addressable-bots
  "The bots an @NAME in a post to TARGET may mean, @[[ID NAME] ...]: its
  thread's peers, then each other bot this kit has seen on its platform."
  [host target]
  (def peers (or (thread-peers host (get target :thread-id)) @[]))
  [;peers ;(filter |(not (assoc-of ($ 0) peers)) (or (known-bots (get-in host [:platform :id])) []))])

(defn- word-byte? [c] (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (= c 95)))

(defn peer-mentions-in
  "TEXT with each @NAME of PEERS spelled as the platform's mention of it: an
  @NAME no word, @ or < runs into before, and no word or hyphen after, its
  case aside."
  [host peers text]
  (def mention (get-in host [:platform :mention]))
  (var out text)
  (each [id name] peers
    (def spelling (and mention (mention id)))
    (when (and (string? spelling) (not (empty? spelling)) (string? name) (not (empty? name)))
      (def needle (string "@" (string/ascii-lower name)))
      (def lower (string/ascii-lower out))
      (def buf @"")
      (var at 0)
      (var from 0)
      (var hit nil)
      (while (set hit (string/find needle lower from))
        (def before (if (pos? hit) (lower (dec hit)) nil))
        (def end (+ hit (length needle)))
        (def after (if (< end (length lower)) (lower end) nil))
        (if (and (not (and before (or (word-byte? before) (= before 64) (= before 60))))
                 (not (and after (or (word-byte? after) (= after 45)))))
          (do (buffer/push buf (string/slice out at hit) spelling) (set at end) (set from end))
          (set from (inc hit))))
      (buffer/push buf (string/slice out at))
      (set out (string buf))))
  out)

(defn peer-addressed-text
  "TEXT with each @NAME of a bot a post to TARGET may mean (addressable-bots)
  spelled as the platform's mention of it, outside code: a post that names a
  bot asks it."
  [host target text]
  (def bots (and (string? text) (addressable-bots host target)))
  (if (empty? (or bots []))
    text
    (string/join (map (fn [[code piece]] (if code piece (peer-mentions-in host bots piece))) (code-pieces text)))))

(defn addressed-bot-ids
  "The ids of the bots TEXT spells the platform's mention of, among those a
  post to TARGET may mean: the ids the post must reach."
  [host target text]
  (def mention (get-in host [:platform :mention]))
  (if (and (string? text) mention)
    (let [prose (text-outside-code text)]
      (seq [[id] :in (addressable-bots host target)
            :let [spelling (mention id)]
            :when (and (string? spelling) (not (empty? spelling)) (string/find spelling prose))]
        id))
    @[]))

# ------------------------------------------------------------ who shows itself where

(var owner-grace-seconds
  "How long each bot ranked after an ask's owner waits, per place, before it
  takes the ask over from the bots ranked before it."
  90)

(def owner-activity-slack-ms
  "How long before this kit read an ask a ranked bot's sign of life still
  counts for it: the owner may react before this kit has read the line."
  5000)

(def bot-activity
  "Peer key of a thread or message -> @{USER-ID MS}: when each author last
  showed itself there -- a line, a card, a reaction."
  @{})

(defn activity-key
  "Where CANDIDATE shows its author at work: its thread, else the message a
  reaction was left on, which is the thread an ask opens off it."
  [candidate]
  (or (source-field candidate "thread_id")
      (and (source-field candidate "reaction") (source-field candidate "reply_to_message_id"))))

(defn note-author-activity
  "Keep that USER, another bot, showed itself at KEY now: a thread, or the
  message an ask opens its thread off. An adapter calls it for what a bot
  does that routes no line -- an eye it leaves on a person's follow-up, a
  card it edits."
  [host user key]
  (when (and user key (not= user (host-self-id host)))
    (def now (util/now-ms))
    # Only an ask's grace reads it: an entry an hour old answers nothing.
    (when (> (length bot-activity) 512)
      (eachp [k seen] (table/clone bot-activity)
        (when (< (max 0 ;(values seen)) (- now 3600000)) (put bot-activity k nil))))
    (def k (peer-key host key))
    (unless (bot-activity k) (put bot-activity k @{}))
    (put (bot-activity k) user now)))

(defn note-bot-activity
  "Keep that CANDIDATE's author showed itself where it was said (activity-key)."
  [host candidate]
  (note-author-activity host (source-field candidate "user_id") (activity-key candidate)))

(defn active-since?
  "Whether one of IDS showed itself at KEY at or after SINCE, in ms."
  [host key ids since]
  (def seen (or (bot-activity (peer-key host key)) {}))
  (truthy? (some |(when-let [at (seen $)] (>= at since)) ids)))

# ------------------------------------------------------------ who posted in a thread
# Who posted last in a thread is what every kit in it reads the same way:
# each sees every bot's message there, and a message's id says its place. A
# kit's own record of a thread's peers is its own, so it never decides the
# owner while a thread has posts to read it from.

(def thread-posters
  "Peer key -> @[[USER-ID NAME MESSAGE-ID] ...], newest message first: each
  bot that posted in the thread, this one too, by its latest message there."
  @{})

(defn- digits? [s] (and (string? s) (not (empty? s)) (all |(or (<= 48 $ 57) (= $ 46)) s)))

(defn message-id<
  "Whether message A was posted before message B: a Discord snowflake, a
  Slack ts or a Telegram number read as the number it is, exactly; other
  ids by their characters."
  [a b]
  (if (and (digits? a) (digits? b))
    (let [[ai af] (let [p (string/split "." a)] [(p 0) (get p 1 "")])
          [bi bf] (let [p (string/split "." b)] [(p 0) (get p 1 "")])
          ai (string/triml ai "0") bi (string/triml bi "0")]
      (cond (< (length ai) (length bi)) true
            (> (length ai) (length bi)) false
            (not= ai bi) (< ai bi)
            (let [w (max (length af) (length bf))
                  pad |(string $ (string/repeat "0" (- w (length $))))]
              (< (pad af) (pad bf)))))
    (< (string a) (string b))))

(defn note-thread-post
  "Keep that the bot USER, called NAME, posted MESSAGE-ID in THREAD: an
  answer, a card, this bot's own posts too. An adapter calls it for every
  bot's message in a thread, its own included."
  [host thread user name message-id]
  (when (and thread user message-id)
    (when (> (length thread-posters) 2048) (table/clear thread-posters))
    (def key (peer-key host thread))
    (def had (or (thread-posters key) @[]))
    (def old (assoc-of user had))
    (unless (and old (not (message-id< (old 2) message-id)))
      (put thread-posters key
           (sort @[[user (or name user) message-id] ;(filter |(not= user ($ 0)) had)]
                 (fn [x y] (message-id< (y 2) (x 2))))))))

(defn thread-posts-known?
  "Whether this process keeps any bot's post in THREAD."
  [host thread]
  (truthy? (and thread (thread-posters (peer-key host thread)))))

(defn thread-posters-before
  "The bots that posted in THREAD before message BEFORE, @[[ID NAME] ...],
  the latest first. Before the ask, never after it: a kit that reads the ask
  late has seen the owner's card on it, and must rank it as one that read
  it at once."
  [host thread before]
  (if thread
    (seq [[id name message] :in (or (thread-posters (peer-key host thread)) [])
          :when (or (nil? before) (message-id< message before))]
      [id name])
    @[]))

(defn note-bot-presence
  "Keep SEEN, what an adapter read of a bot at work that routes no line:
  [:post USER NAME THREAD MESSAGE], a bot's message in a thread, this bot's
  own too; [:seen USER KEY], another bot's eye or edit at KEY. Nil notes nothing."
  [host seen]
  (when (indexed? seen)
    (case (seen 0)
      :post (let [[_ user name thread message] seen]
              (note-thread-post host thread user name message)
              (note-author-activity host user thread))
      :seen (note-author-activity host (seen 1) (seen 2)))))

# ------------------------------------------------------------ one owner per ask

(defn mention-position
  "Where TEXT first mentions ID -- <@id> or <@!id> -- or nil."
  [text id]
  (def plain (string/find (string "<@" id ">") text))
  (def nick (string/find (string "<@!" id ">") text))
  (if (and plain nick) (min plain nick) (or plain nick)))

(defn id<
  "Whether platform id A sorts before B: the shorter first, then by its
  characters -- a Discord snowflake by age."
  [a b]
  (if (= (length a) (length b)) (< a b) (< (length a) (length b))))

(defn mention-order
  "IDS in the order TEXT first mentions each; the ones it never mentions --
  reached by a role it pings -- last, by id (id<)."
  [text ids]
  # By id, never in the order given: each bot gives its own id first, and the
  # order is every bot's slot on the board, so all must reach the same one.
  (def placed (map |[$ (mention-position text $)] ids))
  (map first (sort placed (fn [a b]
                            (cond (and (a 1) (b 1)) (< (a 1) (b 1))
                                  (a 1) true
                                  (b 1) false
                                  (id< (a 0) (b 0)))))))

(defn without-role-pings
  "TEXT with every role's ping taken out."
  [text]
  (def buf @"")
  (var at 0)
  (var hit nil)
  (while (set hit (string/find "<@&" text at))
    (def end (string/find ">" text hit))
    (if (nil? end) (break))
    (buffer/push buf (string/slice text at hit))
    (set at (inc end)))
  (string buf (string/slice text at)))

(defn self-named?
  "Whether CANDIDATE asks this bot by name: addressed to it (a reply to its
  message, a press, a slash command), or mentioning it other than through a
  role it shares."
  [policy candidate text]
  (or (candidate-addressed? candidate) (mention-involves? policy (without-role-pings text))))

(defn role-pinged?
  "Whether TEXT reaches this bot through a role it holds and not by its own
  name: a role's ping calls in every bot holding the role, a team's ask."
  [policy text]
  (and (mention-involves? policy text) (not (mention-involves? policy (without-role-pings text)))))

(defn owner-digest
  "ID's draw for the ask at KEY: the same in every kit."
  [key id]
  (string/slice (util/sha256-hex (string key "/" id)) 0 16))

(defn ask-reach
  "The bots CANDIDATE's line reaches beside this one, @[[ID NAME] ...]: the
  bots it mentions or pings by a role, those that posted in its thread
  before it, and its thread's peers."
  [host candidate]
  (def thread (source-field candidate "thread_id"))
  (distinct-by-id [;(candidate-mentioned-bots candidate)
                   ;(thread-posters-before host thread (source-field candidate "message_id"))
                   ;(or (and thread (thread-peers host thread (candidate-room host candidate))) [])]))

(defn ask-rank
  "The bots that may answer CANDIDATE, a person's line that reaches others
  beside this bot, in the order they own it: @[ID ...], the owner first. Nil
  when no one bot owns it: a bot's line, one that names this bot, one that
  reaches no other bot, or a team's -- several bots named by name, a role's
  ping, a board's thread."
  [host candidate]
  (def policy (host :policy))
  (def self (host-self-id host))
  (def text (let [t (get candidate "text")] (if (string? t) t "")))
  (def thread (source-field candidate "thread_id"))
  (def key (or thread (source-field candidate "message_id")))
  (def reach (and self key (dictionary? policy)
                  (not (candidate-bot? candidate))
                  (not (self-named? policy candidate text))
                  (not (role-pinged? policy text))
                  (not (and thread (host-call :thread-slots host thread (candidate-room host candidate))))
                  (ask-reach host candidate)))
  (def ids (filter |(not= self $) (map first (or reach []))))
  (unless (empty? ids)
    (def replied (let [r (candidate-reply candidate)] (and (dictionary? r) (r "user_id"))))
    (def named (filter |(mention-position text $) ids))
    # Then whoever answered in the thread last: the person goes on with the
    # bot they were talking to.
    (def posted (map first (thread-posters-before host thread (source-field candidate "message_id"))))
    (def picked (distinct [;(if (index-of replied ids) [replied] []) ;(mention-order text named) ;posted]))
    (def drawn (sort (filter |(not (index-of $ picked)) [self ;ids])
                     (fn [a b] (> (owner-digest key a) (owner-digest key b)))))
    # Several bots named by name: a team.
    (unless (> (length named) 1) @[;picked ;drawn])))

(defn owner-paragraph
  "What CANDIDATE's ask is to the lane that answers it when it reached other
  bots too: theirs to read, this lane's to do. Nil for a line this bot alone
  was asked."
  [host candidate]
  (def rank (ask-rank host candidate))
  (def self (host-self-id host))
  (def at (and rank (index-of self rank)))
  (when at
    (def known (ask-reach host candidate))
    (def names (seq [id :in rank :unless (= id self)]
                 (string "@" (or (get (assoc-of id known) 1) id))))
    (string "This ask reached " (names-list names) " too, and it is yours: "
            (if (zero? at) "you own it."
              (string "the bots ranked to own it before you stayed silent for " (* at owner-grace-seconds) " s."))
            " They read it and stay quiet unless you or the person name them, so do the whole of it, and name one "
            "only to hand it a part.")))

# ------------------------------------------------------------ peers noted

(defn note-asked-peers
  "A person's ask typed inside a thread that names other bots beside this one
  makes them the thread's peers, as a thread opened for it would."
  [host candidate]
  (def thread (source-field candidate "thread_id"))
  (def bots (candidate-mentioned-bots candidate))
  (when (and thread (not (empty? bots)) (not (candidate-bot? candidate)))
    (def room (candidate-room host candidate))
    (note-thread-peers host thread bots room)
    (host-call :note-thread-slots host thread candidate room)
    (save-thread-peers host thread room)
    (host-call :save-thread-slots host thread room)))

(defn note-called-peers
  "A bot's line in a thread that mentions another bot calls it in: from then
  on the two are that thread's peers in both kits. Either half passes this
  bot's own user gate first: this bot's own line makes each bot it mentions
  that passes it a peer here (by id alone), and another bot's line that
  mentions this bot makes its author a peer when the author passes it, never
  the other bots that line names. The thread's peers, or nil when the line
  calls no one in."
  [host candidate]
  (def policy (host :policy))
  (def thread (source-field candidate "thread_id"))
  (def user (source-field candidate "user_id"))
  (def text (get candidate "text"))
  (when (and thread user (string? text) (dictionary? policy))
    (def peers
      (cond (= user (policy :self-id))
            (filter |(id-passes-user-gate? policy ($ 0) [] (source-field candidate "platform"))
                    (candidate-mentioned-bots candidate))
            (and (candidate-bot? candidate) (mention-involves? policy text) (user-allowed? policy candidate))
            [[user (or (source-field candidate "user_name") user)]]
            []))
    (unless (empty? peers)
      (def room (candidate-room host candidate))
      (def all (note-thread-peers host thread peers room))
      (save-thread-peers host thread room)
      all)))

(defn mark-peer
  "CANDIDATE, marked source.peer when a bot posted it in a thread where it is
  this bot's peer: one a person named beside this bot, or one a bot's line
  called in (note-called-peers). Never this bot's own line."
  [host candidate]
  (note-known-bots host candidate)
  (note-called-peers host candidate)
  (def thread (source-field candidate "thread_id"))
  (def user (source-field candidate "user_id"))
  (when (and thread user (candidate-bot? candidate) (not= user (host-self-id host))
             (assoc-of user (thread-peers host thread (candidate-room host candidate))))
    (put (candidate-source candidate) "peer" true))
  candidate)

(defn peer-run
  "[ACTION REASON] once CANDIDATE is counted in its thread's talk: a person's
  line starts a new talk and a peer's final answer closes it; a peer's ask
  after the final answer is only the thread's context, and one that wakes
  this bot is kept as a wake of the talk (talk-wakes) and carries its number
  (source.peer_turn). No count of wakes runs out: a talk ends in its final
  answer."
  [host candidate action reason]
  (def thread (source-field candidate "thread_id"))
  (def key (and thread (peer-key host thread)))
  (defn context [why] (if (= action :answer) [:observe why] [action reason]))
  (cond
    (or (nil? key) (= action :reject)) [action reason]
    (not (candidate-bot? candidate))
    (do (put talk-wakes key nil)
      (put talk-finals key nil)
      # The person's line opens a task the board's results so far fold none
      # of the answers of (board-answer-text).
      (host-call :note-thread-ask host thread (source-field candidate "message_id"))
      [action reason])
    (not (candidate-peer? candidate)) [action reason]
    (opens-final-answer? (get candidate "text"))
    (do (close-talk host thread (or (source-field candidate "message_id") true))
      (context "talk_closed"))
    (talk-finals key) (context "talk_closed")
    (not= action :answer) [action reason]
    (do (def wakes (or (talk-wakes key) @[]))
      (array/insert wakes 0 @[(source-field candidate "message_id") candidate])
      (put talk-wakes key wakes)
      (put (candidate-source candidate) "peer_turn" (length wakes))
      [action reason])))

(defn talk-final?
  "Whether LANE's answer TEXT, built on HEARD -- the peer line it answers, or
  nil -- is the final answer of its thread's talk: the thread has peers and
  its talk is open, and TEXT opens as a final answer once this bot has heard
  a peer in the talk."
  [host lane text heard]
  # A first answer that calls itself final would close the talk on peers
  # still working the ask: agreement needs a peer's answer to agree with.
  (def thread (get-in lane [:target :thread-id]))
  (truthy? (and thread (string? text) (not (host-call :silent-answer? text))
                (thread-peers host thread)
                (not (talk-closed? host thread))
                (opens-final-answer? text)
                (or heard (talk-wakes (peer-key host thread))))))

(defn talk-answer-text
  "TEXT as LANE posts it: under the heading when it is its talk's FINAL
  answer; in a thread with peers, without the FINAL ANSWER line of one that
  could not be, so no peer reads it as the final answer."
  [host lane text final]
  (cond final (final-answer-text text)
        (and (opens-final-answer? text) (thread-peers host (get-in lane [:target :thread-id])))
        (final-answer-body text)
        text))

(defn peers-paragraph
  "What PEERS are to a lane in their thread, and how it talks to them."
  [peers]
  (def names (map |(string "@" ($ 1)) peers))
  (def one (= 1 (length peers)))
  (string "This thread is shared with " (names-list names) ": " (if one "another bot" "other bots")
          ", called in beside you by the person who asked. " (if one "It reads" "They read")
          " what you post here, and what " (if one "it posts" "they post")
          " reaches you as the thread's context. A line of " (if one "its" "theirs")
          " that mentions you, or replies to a message of yours, is an ask and wakes you: answer it with "
          "what moves the work on. To hand " (if one "it" "one of them")
          " a question or a part of the work, write " (names 0) " in your answer: "
          (if one "it" "that one") " answers here. What a peer posts while you work reaches your running "
          "turn, and your answer then goes up as a reply to it, which wakes it: say only what you add, "
          "correct or dispute, never a second copy of what it said, and answer exactly NO_REPLY when you "
          "have nothing to add. " (talk-end-sentences)))

(defn peers-where
  "WHERE, and when CANDIDATE's thread has peers, what they are to the lane;
  then whose the ask is when it reached other bots (owner-paragraph)."
  [host candidate where]
  # A thread whose bots hold slots is a team's board, and its lane is told
  # the board's rules (board-paragraph); peers without slots are only peers.
  (def thread (source-field candidate "thread_id"))
  (def room (candidate-room host candidate))
  (def peers (thread-peers host thread room))
  (string/join (filter |(not (util/blank? $))
                       [(cond (empty? (or peers [])) (or where "")
                              (host-call :thread-slots host thread room)
                              (string where " " (host-call :board-paragraph host thread peers room))
                              (string where " " (peers-paragraph peers)))
                        (or (owner-paragraph host candidate) "")])
               " "))

(defn take-over-ask
  "Answer CANDIDATE, an ask the bots ranked before this one left alone."
  [host candidate]
  (note-asked-peers host candidate)
  (host-call :answer-message host (host-call :woken-ask host candidate)))

(defn defer-to-owner
  "When another bot owns CANDIDATE's ask (ask-rank), leave it to that bot
  and watch: take it over once this bot's grace ends with no bot ranked
  before it seen in the thread. True when deferred."
  [host candidate]
  (def rank (ask-rank host candidate))
  (def at (and rank (index-of (host-self-id host) rank)))
  (when (and at (pos? at))
    (def before (array/slice rank 0 at))
    (def key (or (source-field candidate "thread_id") (source-field candidate "message_id")))
    (def since (- (util/now-ms) owner-activity-slack-ms))
    # The bots it reached are the thread's peers here too -- the thread an
    # ask opens carries the ask's own id, as on Discord -- so the owner's
    # lines are its context and its later lines have an owner.
    (note-thread-peers host key (ask-reach host candidate))
    (when (source-field candidate "thread_id")
      (save-thread-peers host key (candidate-room host candidate)))
    (def grace (* at owner-grace-seconds))
    (go-quiet (string (host :id) " ask owner grace")
              (fn []
                (ev/sleep grace)
                (when (host :running)
                  (host-call :enqueue host nil
                             (fn []
                               (try (unless (active-since? host key before since)
                                      (take-over-ask host candidate))
                                 ([e] (tasks/log (host :id) " could not take over "
                                                 (source-field candidate "message_id") ": " e))))))))
    true))

(defn ask-for-final-answer
  "When LANE's answer to WOKE -- a peer's line that woke it in its thread's
  open talk -- was silence, ask the lane once for the talk's final answer:
  it had nothing to add, so nothing between it and its peers is open, and a
  talk ends in its final answer, never in silence."
  [host lane woke]
  (def thread (get-in lane [:target :thread-id]))
  (when-let [candidate (and thread (not (talk-closed? host thread)) (take-wake host thread woke))]
    # A job of its own, once this turn has settled and given its slot back;
    # a final answer a peer posted meanwhile closed the talk and asks nothing.
    (host-call :enqueue host nil
               (fn []
                 (unless (talk-closed? host thread)
                   (host-call :continue-lane host lane (host-call :final-answer-ask host candidate lane)))))))
