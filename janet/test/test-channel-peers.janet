# test-channel-peers.janet -- bots that share a thread, and a team's board,
# in the channel kit on its own: a thread's peers and how a talk between
# them ends in one final answer, the @NAME of a peer spelled as its
# mention, the one bot that owns an ask several reach and the one that
# takes it over, a team's slots, its board posts and the lines that reach a
# running turn, the scorer as the only source of a score, the best result
# writing the one answer, and promotion by compare-and-swap. Ported from the
# cells hub's rooms/nodecode-channel-kit tests (peers-test, owner-test,
# team-test).
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/cells)
(import /nodecode/boot)
(import /test/mock)

(def home (scratch-home "channel-peers"))
(os/setenv "XDG_CACHE_HOME" (util/path-join home "cache"))
(def provider (mock/start @[]))
(mock-config home (provider :url) "anthropic" {})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(cells/install "channel-kit")
(def kit (get-in cells/state [:cells "channel-kit" :env]))
(defn k [sym] (def b (kit sym)) (or (get b :value) (get-in b [:ref 0]) (error (string "no " sym))))
(defn set-k [sym value] (put-in kit [sym :ref 0] value))
(def host-calls (k 'host-calls))

(def self "999")

(defmacro check-error
  "Check that FORM raises an error whose text carries WORDS."
  [words form]
  ~(check (string/find ,words (try (do ,form "no error") ([e] (string e)))) ,(string "refused: " words)))

(defn make-host
  "A bare host speaking as SELF on platform test, its posts recorded."
  [&named require-mention allowed-users]
  (def executor ((k 'make-recording-executor)))
  @{:id "test" :running true :lanes @{} :workers @[] :addresses @{} :answer-words 0 :book ((k 'make-room-book))
    :executor executor :text-limit 2000 :owners @[]
    :platform @{:id "test" :session-prefix "chat" :mention (fn [id] (string "<@" id ">"))
                :message-id-of (fn [body] (get body "id"))
                :address-of (fn [target id] (string (target :channel-id) "/" id))
                :plan-message (fn [target chunk &named reply-to mentions]
                                ((k 'rest-plan) "POST" "/post" "send_message" false 5
                                  @{"text" (chunk :text) "mentions" mentions "reply_to" reply-to}))}
    :policy ((k 'make-inbound-policy) :allowed-channels ["100"] :self-id self :allowed-users (or allowed-users ["u1"])
             :channel-match :discord :mention-target self :mention-test (k 'discord-mention?)
             :require-mention (truthy? require-mention))})

(defn candidate
  "A line USER said in thread THREAD of channel 100."
  [text &named user bot message name thread bots reply-user]
  (def source @{"platform" "test" "chat_kind" "thread" "channel_id" (or thread "42") "parent_channel_id" "100"
                "thread_id" (or thread "42") "user_id" (or user "777") "user_name" (or name "alpha")
                "is_bot" (if (nil? bot) true bot) "message_id" (or message "9")})
  (when bots (put source "mentioned_bots" (seq [[id n] :in bots] @{"id" id "name" n})))
  (def c @{"text" text "source" source})
  (when reply-user (put c "reply" @{"id" "1" "user_id" reply-user "text" "?"}))
  c)

(defn seat-team
  "HOST's THREAD shared with PEERS, every bot in the slot the order names."
  [host thread peers]
  ((k 'note-thread-peers) host thread peers)
  (put (k 'thread-slots-table) ((k 'peer-key) host thread) @[self ;(map first peers)]))

(defn forget [host thread]
  ((k 'forget-board) host thread)
  (each t [(k 'thread-peers-table) (k 'talk-wakes)] (put t ((k 'peer-key) host thread) nil)))

(defn running-lane [host &opt turn]
  (def lane @{:session-id "chat-100-t42-m5" :target @{:channel-id "100" :thread-id "42"}
              :trigger-message-id "5" :active-turn-id (or turn "turn-1") :last-active-ms (util/now-ms)
              :reactions @{} :ended-turn-ids @[]})
  (put (host :lanes) (lane :session-id) lane)
  lane)

# What the host would do with an ask: recorded, never run.
(def steered @[])
(def answered @[])
(put host-calls :build-ask (fn [host c lane-id continuing &named]
                             @{:prompt (get c "text") :lane lane-id :message-id (get-in c ["source" "message_id"])}))
(put host-calls :continue-lane (fn [host lane ask &named heard] (array/push steered [lane ask heard])))
(put host-calls :answer-message (fn [host c] (array/push answered c) :answer))

(deftest "a final answer: read past mentions and markup, posted under its heading"
  (def opens? (k 'opens-final-answer?))
  (check (opens? "FINAL ANSWER\nit works"))
  (check (opens? "<@1> @beta **Final answer:** it works") "past mentions, bold")
  (check (opens? "## final answer\nok"))
  (check (not (opens? "My final answers are below")) "a word that runs on is no heading")
  (check (not (opens? "the final answer is 4")) "only an answer that opens with it")
  (check (= "it works" ((k 'final-answer-body) "<@1> FINAL ANSWER:\n it works")))
  (check (= "**Final answer**\nit works" ((k 'final-answer-text) "FINAL ANSWER\nit works"))))

(deftest "an answer names its peers: @NAME spelled as the mention, outside code"
  (def host (make-host))
  (seat-team host "42" [["777" "alpha"]])
  (def target @{:channel-id "100" :thread-id "42"})
  (def spell (k 'peer-addressed-text))
  (check (= "over to <@777>, please" (spell host target "over to @Alpha, please")) "case aside")
  (check (= "mail ada@alpha.dev" (spell host target "mail ada@alpha.dev")) "an address is no mention")
  (check (= "@alphabet" (spell host target "@alphabet")) "a longer word is another name")
  (check (= "see `@alpha` and <@777>" (spell host target "see `@alpha` and @alpha")) "a name in code stays a name")
  (check (deep= @["777"] ((k 'addressed-bot-ids) host target "ask <@777>")))
  (check (empty? ((k 'addressed-bot-ids) host target "`<@777>`")) "nor does code reach anyone")
  # A bot this kit has seen elsewhere is named before any thread calls it a peer.
  ((k 'note-known-bots) host (candidate "hi" :user "555" :name "gamma" :thread "77"))
  (check (= "hi <@555>" (spell host @{:channel-id "100"} "hi @gamma")) "a known bot is named before it is a peer")
  # host-post is the one door: what it spells, it lets through.
  (def [ok] ((k 'host-post) host target "@alpha, your turn"))
  (check ok)
  (def body (get-in (last ((host :executor) :plans)) [:body]))
  (check (= "<@777>, your turn" (body "text")))
  (check (deep= @["777"] (body "mentions")) "the bot it names may be pinged")
  (forget host "42"))

(deftest "peers: a peer's line is context, its mention an ask; a bot no thread calls in stays out"
  (def host (make-host))
  (seat-team host "42" [["777" "alpha"]])
  (def policy (host :policy))
  (defn decide [c] (first ((k 'decide-inbound) policy ((k 'mark-peer) host c))))
  (check (= :observe (decide (candidate "noted"))) "a peer's line is context")
  (check (= :answer (decide (candidate "<@999> your turn"))) "and its mention an ask")
  (check (= :reject (decide (candidate "<@999> your turn" :user "555"))) "a bot that is no peer is refused")
  # A bot an allowed person's line calls in: the line of this bot's own that
  # mentions it makes it a peer (by id alone).
  (def host2 (make-host :allowed-users ["u1" "888"]))
  ((k 'mark-peer) host2 (candidate "<@888> take a look" :user self :name "me" :thread "43"
                                 :bots [["888" "beta"]]))
  (check (deep= @[["888" "beta"]] ((k 'thread-peers) host2 "43")) "this bot's mention calls an allowed bot in")
  ((k 'mark-peer) host2 (candidate "<@999> help" :user "888" :name "beta" :thread "44"))
  (check (deep= @[["888" "beta"]] ((k 'thread-peers) host2 "44")) "an allowed bot's mention of this one calls its author in")
  ((k 'mark-peer) host2 (candidate "<@999> help" :user "666" :name "rogue" :thread "45"))
  (check (nil? ((k 'thread-peers) host2 "45")) "a bot this one would not take an ask from calls no one in")
  (each t ["42" "43" "44" "45"] (forget host t)))

(deftest "peers outlast the process: kept in the thread room's state"
  (def host (make-host))
  (def room "chat-100-t46")
  ((k 'ensure-room) room)
  ((k 'note-thread-peers) host "46" [["777" "alpha"]] room)
  ((k 'save-thread-peers) host "46" room)
  (forget host "46")
  (check (deep= @[["777" "alpha"]] ((k 'thread-peers) host "46" room)) "read back from the room")
  (forget host "46"))

(deftest "a talk: a peer's wake is numbered, its final answer closes the talk, a person opens it again"
  (def host (make-host))
  (seat-team host "42" [["777" "alpha"]])
  (defn run [c] ((k 'peer-run) host ((k 'mark-peer) host c) ;((k 'decide-inbound) (host :policy) c)))
  (def wake (candidate "<@999> what do you think?" :message "20"))
  (check (deep= [:answer nil] (run wake)))
  (check (= 1 (get-in wake ["source" "peer_turn"])) "the wake carries its number")
  (check (string/find "wakes you with the line below" (get ((k 'woken-ask) host wake) "text")) "and is framed as a wake")
  (def lane @{:target @{:channel-id "100" :thread-id "42"} :session-id "chat-100-t42-m5"})
  (check ((k 'talk-final?) host lane "FINAL ANSWER\n42" "20") "an answer after a wake that opens so is final")
  (check (not ((k 'talk-final?) host lane "the answer is 42" "20")) "one that does not open so is not")
  (check (= "42" ((k 'talk-answer-text) host lane "FINAL ANSWER\n42" false)) "a final answer that cannot be loses its line")
  # Silence on the wake asks once for the final answer.
  (array/clear steered)
  ((k 'ask-for-final-answer) host lane "20")
  (check (= 1 (length steered)) "silence on a wake asks for the talk's final answer")
  (check (string/find "you answered NO_REPLY" (get-in steered [0 1 :prompt])))
  (check (nil? (get-in steered [0 1 :message-id])) "binding no address")
  ((k 'ask-for-final-answer) host lane "20")
  (check (= 1 (length steered)) "once")
  # The peer's final answer closes the talk: a later mention is context.
  (check (= :observe (first (run (candidate "FINAL ANSWER\nit is 42" :message "21")))) "a final answer is context")
  (check ((k 'talk-closed?) host "42"))
  (check (deep= [:observe "talk_closed"] (run (candidate "<@999> one more thing" :message "22"))) "the talk is closed")
  (check (not ((k 'talk-final?) host lane "FINAL ANSWER\n43" "22")) "and nothing after it is final")
  # A person's line opens it again.
  (run (candidate "<@999> and now?" :user "u1" :bot false :message "23"))
  (check (not ((k 'talk-closed?) host "42")) "a person's line opens the talk again")
  (forget host "42"))

(deftest "a team's slots follow the order the person named the bots in"
  (def order (k 'mention-order))
  (check (deep= @["3" "1" "2"] (order "<@3> then <@!1> and <@2>" ["1" "2" "3"])))
  (check (deep= @["2" "1"] (order "only <@2>" ["1" "2"])) "an id the text never names goes last")
  (check (deep= @["9" "30" "100"] (order "<@&5> go" ["100" "9" "30"])) "ids no text names go by id")
  (def host (make-host))
  (def ask |(candidate $0 :user "u1" :bot false :thread "61" :bots $1))
  (check (deep= @["777" "999" "888"] ((k 'note-thread-slots) host "61" (ask "<@777> <@999> <@888> go" [["777" "alpha"] ["888" "beta"]])))
         "slots are the order the person named the bots in")
  (check (deep= @["777" "999" "888" "555"] ((k 'note-thread-slots) host "61" (ask "<@555> <@999> <@888> more" [["555" "new"] ["888" "beta"]])))
         "a later ask adds a bot at the end and moves none")
  (check (= 2 ((k 'slot-of) host "61" "999")))
  ((k 'note-thread-peers) host "61" [["777" "alpha"] ["888" "beta"]])
  (def brief ((k 'peers-where) host (ask "go" []) "Where: a thread."))
  (check (string/find "This thread is a team's board: the person named 4 bots together. You are s2; @alpha is s1, @beta is s3" brief) brief)
  (check (string/find "channel_board_verify (thread \"61\"" brief) "the brief names the tools")
  (check (string/find "The talk ends in one final answer" brief))
  (forget host "61"))

(deftest "a line said in a team's thread reaches the running turn, framed as what it is"
  (def host (make-host :require-mention true))
  (seat-team host "42" [["777" "alpha"]])
  (def lane (running-lane host))
  (array/clear steered)
  (check (= :observe ((k 'handle-candidate) host (candidate "**CLAIM** s2 · bisect the config loader"))))
  (check (= 1 (length steered)) "a peer's post steered the running turn")
  (check (= lane (get-in steered [0 0])))
  (check (string/find "A CLAIM post from your peer s2, alpha" (get-in steered [0 1 :prompt])))
  (check (nil? (get-in steered [0 1 :message-id])) "and binds no address")
  ((k 'handle-candidate) host (candidate "alpha, check the tests too" :user "u1" :bot false :message "10" :name "alice"))
  (check (= 2 (length steered)) "a person's line said to someone else steered it too")
  (check (string/find "to someone else" (get-in steered [1 1 :prompt])))
  (check (not (some |($ 2) steered)) "a board post or a person's line is nothing to reply to")
  ((k 'handle-candidate) host (candidate "**ADOPT** s2 · score 1/2 · reran it" :message "12"))
  (check (= 2 (length steered)) "an ADOPT waits for the next ask")
  ((k 'handle-candidate) host (candidate "my whole answer" :message "13"))
  (check (= 3 (length steered)) "a peer's untagged line steers it")
  (check (= "13" (get-in steered [2 2])) "and the answer replies to it")
  (put lane :active-turn-id nil)
  ((k 'handle-candidate) host (candidate "done here" :message "11"))
  (check (= 3 (length steered)) "a settled lane is not steered")
  (put (host :lanes) (lane :session-id) nil)
  (forget host "42"))

(deftest "one bot owns an ask several reach; the next takes it over when the owner stays silent"
  (def host (make-host))
  # Two bots posted in the thread; the person's next line names neither.
  ((k 'note-thread-post) host "50" "777" "alpha" "1000")
  ((k 'note-thread-post) host "50" self "me" "1002")
  ((k 'note-thread-post) host "50" "888" "beta" "1001")
  (def line (candidate "what now?" :user "u1" :bot false :thread "50" :message "1003"))
  (check (deep= @[self "888" "777"] ((k 'ask-rank) host line)) "whoever posted last owns it")
  (check (string/find "it is yours: you own it." ((k 'owner-paragraph) host line)))
  (check (deep= @["888" self "777"] ((k 'ask-rank) host (candidate "and you?" :user "u1" :bot false :thread "50"
                                                                   :message "1004" :reply-user "888")))
         "the author of the message it answers first")
  (check (nil? ((k 'ask-rank) host (candidate "<@999> you" :user "u1" :bot false :thread "50" :message "1005")))
         "a line that names this bot is its own")
  (check (nil? ((k 'ask-rank) host (candidate "<@777> <@888> both" :user "u1" :bot false :thread "50" :message "1006"
                                              :bots [["777" "alpha"] ["888" "beta"]])))
         "several bots named by name are a team")
  # A line beta owns: this bot defers, then takes it over -- or not.
  (def theirs (candidate "over to you" :user "u1" :bot false :thread "50" :message "1007" :reply-user "888"))
  (set-k 'owner-grace-seconds 0.05)
  (array/clear answered)
  (check ((k 'defer-to-owner) host theirs) "deferred to its owner")
  (check (string/find "stayed silent for" ((k 'owner-paragraph) host theirs)))
  (check (wait-until |(= 1 (length answered)) 5) "taken over once the owner stayed silent")
  (def again (candidate "still there?" :user "u1" :bot false :thread "50" :message "1008" :reply-user "888"))
  (check ((k 'defer-to-owner) host again))
  ((k 'note-bot-presence) host [:seen "888" "50"])
  (ev/sleep 0.3)
  (check (= 1 (length answered)) "an owner seen at work keeps it")
  (set-k 'owner-grace-seconds 90)
  (check ((k 'message-id<) "1700000000.000200" "1700000000.0003") "a Slack ts by its number")
  (check ((k 'message-id<) "999999999999999999" "1000000000000000000") "a snowflake by its number")
  (check (not ((k 'message-id<) "1288" "1287"))))

(deftest "a board post keeps the slot its poster holds; the best result writes the one answer"
  (def host (make-host))
  (seat-team host "42" [["777" "alpha"] ["888" "beta"]])
  (def note |((k 'note-board-post) host ((k 'mark-peer) host (candidate $0 :user $1 :message $2 :name "x"))))
  (def key ((k 'scorer-key) "./score.sh"))
  (check (note "**SCORER** s2 · `./score.sh`" "777" "100"))
  (check (nil? (note "**FINDING** s3 · score 9/9 · mine" "777" "101")) "a post claiming another bot's slot is not kept")
  (note (string "**FINDING** s2 · score 3/4 · scorer " key " · faster parse") "777" "102")
  (note (string "**FINDING** s3 · score 2/4 · scorer " key " · cache") "888" "103")
  (def lane @{:target @{:channel-id "100" :thread-id "42"} :trigger-message-id "104"})
  (def [said leader] ((k 'board-answer-text) host lane "my answer" "104"))
  (check (= "SILENT" said) "a bot a peer outscored answers silently")
  (check (= "777" (leader :user)))
  (check (= "Answer folded: s2 leads this task at 3/4, so its answer is the one posted" ((k 'folded-line) leader)))
  # A person's later line opens a task the earlier results fold nothing of.
  ((k 'note-thread-ask) host "42" "105")
  (check (= "my answer" (first ((k 'board-answer-text) host lane "my answer" "106"))) "a new task folds nothing")
  (def standing ((k 'board-standing) host "42" key))
  (check (deep= @["777" "888"] (map |($ :user) standing)) "best first")
  (check (= "3/4" ((k 'scorer-score) "progress /scratch/score-141/7\nscore: 3/4\n")))
  (check (= "0.5" ((k 'scorer-score) "warming up\n0.5\n")) "the last line alone")
  (check (nil? ((k 'scorer-score) "cat: /proc/2714128/environ")) "never a number out of a sentence")
  (check (nil? ((k 'scorer-score) "3/0")) "a score with no value")
  (check ((k 'full-score?) "4/4"))
  (check ((k 'scorer-cut?) :timeout))
  (check ((k 'scorer-cut?) 137))
  (check (not ((k 'scorer-cut?) 1)))
  (forget host "42"))

(deftest "the scorer is the only source of a score; a post carries it; promote is a compare-and-swap"
  (def host (make-host))
  (seat-team host "42" [["777" "alpha"]])
  (def lane (running-lane host))
  (put (k 'hosts) "test" host)
  (def dir (util/path-join home "work"))
  (util/mkdirp dir)
  (spit (util/path-join dir "score.sh") "echo checking >&2\necho 'score: 2/4'\n")
  (check-error "carries a measured score" ((k 'board-post) "42" "finding" "faster" :platform "test"))
  (def r ((k 'board-verify) "42" :command "sh score.sh" :directory dir :platform "test"))
  (check (= "2/4" (r :score)))
  (check (r :improved))
  (check (not (r :solved)))
  (check (string/find "stderr:\nchecking" (r :output)) "stderr is shown, never read")
  (check (= "score 2/4" ((k 'board-card-line) (lane :session-id))) "the score is on the card")
  (def posted ((k 'board-post) "42" "finding" "faster parse" :platform "test"))
  (check (posted :posted))
  (def words (get-in (last ((host :executor) :plans)) [:body "text"]))
  (check (string/has-prefix? (string "**FINDING** s1 · score 2/4 · scorer " ((k 'scorer-key) "sh score.sh") " · faster parse") words) words)
  (check-error "SOLVED takes a verify that reached the target" ((k 'board-post) "42" "solved" "done" :platform "test"))
  (spit (util/path-join dir "score.sh") "echo 4/4\n")
  (check (((k 'board-verify) "42" :command "sh score.sh" :directory dir :platform "test") :solved) "M/M solves")
  (check (= "score 4/4" ((k 'board-card-line) (lane :session-id))) "the newest, the best")
  (spit (util/path-join dir "score.sh") "sleep 5\necho 9/9\n")
  (check-error "cut off" ((k 'board-verify) "42" :command "sh score.sh" :directory dir :timeout 0.3 :platform "test"))
  (def read ((k 'board-read) "42" :platform "test"))
  (check (= 1 (read :you)))
  (check (= 1 (length (read :posts))))
  # Promote: a repository, two commits, the better result held.
  (def repo (util/path-join home "repo"))
  (util/mkdirp repo)
  (defn git [& args] (util/run ["git" "-C" repo "-c" "user.name=t" "-c" "user.email=t@t" ;args]))
  (git "init" "-q")
  (spit (util/path-join repo "a") "1")
  (git "add" "a") (git "commit" "-q" "-m" "one")
  (def first-sha (string/trim ((git "rev-parse" "HEAD") :out)))
  (def p ((k 'board-promote) "42" repo first-sha :platform "test"))
  (check (p :promoted) (p :said))
  (check (= (string "board/42-" ((k 'scorer-key) "sh score.sh")) (p :branch)))
  (check (= first-sha (string/trim ((git "rev-parse" (p :branch)) :out))))
  (put (k 'board-scores) ((k 'peer-key) host "42")
       @[@{:score "1/4" :value 0.25 :at 1 :scorer ((k 'scorer-key) "sh score.sh")}])
  (spit (util/path-join repo "a") "2")
  (git "commit" "-q" "-am" "two")
  (def worse ((k 'board-promote) "42" repo "HEAD" :platform "test"))
  (check (not (worse :promoted)) "a worse result never overwrites a better one")
  (check (= first-sha (string/trim ((git "rev-parse" (p :branch)) :out))))
  (put (k 'hosts) "test" nil)
  (put (host :lanes) (lane :session-id) nil)
  (forget host "42"))

((provider :close))
(finish)
