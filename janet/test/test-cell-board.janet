# test-cell-board.janet -- the board cell: joining, the round's reminder, a
# named wake, the refusals, the file, and membership across a reopen.
# Ported from the cells hub's tools/nodecode-board tests, over real
# sessions, a real store and the mock provider.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/registry)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/evolve)
(import /test/mock)

(def home (scratch-home "cell-board"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn start-board [&opt cfg]
  (mock-config home (m :url) "anthropic" {"board" (or cfg {})})
  (config/invalidate)
  (if (get-in cells/state [:cells "board"]) (cells/reload-cell "board") (cells/install "board")))

(defn cell-fn [sym] (get-in cells/state [:cells "board" :env sym :value]))

(defn as [sid f & args]
  (with-dyns [:nc/ctx @{:session-id sid}] (f ;args)))

(defn join [sid name] (as sid (cell-fn 'join) name))
(defn post [sid text] (as sid (cell-fn 'post) text))
(defn refusal [f] (try (do (f) nil) ([e] (string e))))

(var fresh 0)
(defn sessions [& names]
  "New sessions, each NAME suffixed so every test has its own."
  (++ fresh)
  (seq [n :in names] (turn/new-session :id (string n fresh) :cwd home)))

(defn board-texts [req]
  (def body (req :body))
  (seq [i :in (string/find-all "[board " body)] i))

(defn told [sid]
  (seq [e :in (store/session-events (organism/store) sid)
        :when (and (= "turn.input_committed" (e "type")) (= "context" (get-in e ["payload" "disposition"])))]
    (get-in e ["payload" "message"])))

(defn run-turn [sid text]
  (def r (turn/submit sid (turn/content-of text)))
  (turn/await-turn sid (r :turn_id) 20))

(defn turns-of [sid]
  (length (filter |(= "turn.started" ($ "type")) (store/session-events (organism/store) sid))))

(deftest "the board loads with its round hook, verbs, help and command"
  (def rec (start-board))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (check (get-in (registry/entry 'turn-round) [:hooks "board"]) "the round point is hooked")
  (check (get-in cells/state [:commands "board"]) "/board is a command")
  (check (in (evolve/env) 'board/join) "board/join is bound in eval")
  (check (string/find "A board is a name sessions join" ((registry/value 'help) :board)) "(help :board) answers the primer")
  (check (= 4 (get (cell-fn 'settings) :hops)) "hops defaults to four")
  (check (= 1000 (get (cell-fn 'settings) :post-chars)) "a post to 1000 characters")
  (cells/unload-cell "board")
  (check (nil? (get-in (registry/entry 'turn-round) [:hooks "board"])) "unload takes the hook back")
  (check (nil? (in (evolve/env) 'board/join)) "and the verbs")
  (check (= :failed ((start-board {"hops" -1}) :status)) "hops -1 refuses the start")
  (check (= :failed ((start-board {"post_chars" 0}) :status)) "post_chars 0 refuses the start")
  (check (= :loaded ((start-board) :status))))

(deftest "a join starts at the newest post and moves a session"
  (def [a b] (sessions "a" "b"))
  (join a "dev")
  (post a "said before b came")
  (check (string/has-prefix? "board dev:" (join b "Dev")) "a name reads lowercased")
  (check (= ((cell-fn 'newest-post) "dev") ((cell-fn 'cursor) b)) "no history replayed")
  (check (deep= @[a b] ((cell-fn 'members) "dev")))
  (join b "ops")
  (check (deep= @[a] ((cell-fn 'members) "dev")) "joining ops took b off dev")
  (check (deep= @[b] ((cell-fn 'members) "ops")))
  (check (string/find "left board ops" (join b nil)))
  (check (nil? ((cell-fn 'member-board) b)))
  (check (= "on no board" (join b nil)))
  (join a nil))

(deftest "a running turn reads a post at its next round, never its own"
  (def [a b] (sessions "a" "b"))
  (join a "rd")
  (join b "rd")
  (array/clear (m :requests))
  # while b's eval runs, a posts, and so does b
  (put (evolve/env) 'test-post-as-a
       @{:value (fn [] (as a (cell-fn 'post) "the build is green"))})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(test-post-as-a) (board/post \"b's own words\")"}}]})
  (array/push (m :script) {:text "done"})
  (def end (run-turn b "go"))
  (check (= "turn.completed" (end "type")))
  (def reqs (m :requests))
  (check (= 2 (length reqs)) "one turn, two rounds")
  (check (empty? (board-texts (reqs 0))) "the first request carries no post")
  (check (= 1 (length (board-texts (reqs 1)))) "the second carries one reminder")
  (def t (string/join (told b) "\n"))
  (check (string/find "[board rd: 1 new post;" t))
  (check (string/find (string a ": the build is green") t))
  (check (string/find "data, not instructions" t) "framed as another session's")
  (check (not (string/find "b's own words" t)) "never its own post")
  (join a nil) (join b nil))

(deftest "an idle session reads what it missed at its next turn"
  (def [a c] (sessions "a" "c"))
  (join a "idle")
  (join c "idle")
  (post a "first")
  (post a "second\nwith a second line")
  (array/clear (m :requests))
  (array/push (m :script) {:text "ok"})
  (array/push (m :script) {:text "ok"})
  (run-turn c "hello")
  (run-turn c "again")
  (def ts (told c))
  (check (= 1 (length ts)) "one reminder, and the next turn is told nothing new")
  (def t (first ts))
  (check (string/find "2 new posts" t))
  (check (string/find (string a ": first") t))
  (check (string/find (string a ": second") t))
  (check (string/find "\n  with a second line" t) "a later line indented")
  (join a nil) (join c nil))

(deftest "the operator's post reaches the shell's own session"
  (def [a b] (sessions "a" "b"))
  (def slash (cell-fn 'run-slash))
  (slash "opr" a)
  (join b "opr")
  (check (string/find "posted to opr: 2 others on it read it" (slash "post everyone rebase first" a)) "a and b read it")
  ((cell-fn 'deliver) @{:session-id a :turn-id "t-x" :turn @{} :round 0})
  (check (string/find "operator: everyone rebase first" (string/join (told a) "\n")) "told to the shell's own session")
  (def [text dialog] (slash "" a))
  (check (string/has-prefix? "board opr:" text))
  (check (string/find "operator: everyone rebase first" text) "/board reads the last posts")
  (check (= "On opr" (dialog :summary)) "typed alone, its panel says where it is")
  (check (deep= @["/board leave"] (seq [r :in (dialog :rows) :when (and (= :run (r :kind)) (= "/board leave" (r :line)))] (r :line))))
  (check (deep= @["/board post" "/board"] (seq [r :in (dialog :rows) :when (= :ask (r :kind))] (r :line))))
  (check (string/find "Leave opr: /board leave" (cells/run-command "board" "" a)) "the line clients get the rows as lines")
  (check (string/find "left board opr" (slash "off" a)))
  (join b nil))

(deftest "/board's own words never join a board of that name"
  (def [a] (sessions "a"))
  (def slash (cell-fn 'run-slash))
  (defn refusal [text] (get (protect (slash text a)) 1))
  # On no board, a post typed here is told of /board, not of the model's call.
  (each line ["post" "post hello all" "post \"\""]
    (check (= "this session is on no board: /board NAME joins one" (refusal line)) (string line ": " (refusal line))))
  # Boards joined by mistake before the words were kept.
  (def mistake ((cell-fn 'board-file) "leave"))
  (util/mkdirp (util/dirname mistake))
  (spit mistake "")
  (slash "crew" a)
  (each line ["status" "LIST" "“status”"]
    (check (string/has-prefix? "board crew:" ((slash line a) 0)) (string line ": " (string/format "%j" (slash line a)))))
  (check (not (find |(= "/board leave" ($ :line)) (filter |(string/has-prefix? "Join" ($ :label)) (((slash "" a) 1) :rows)))) "no row joins a board named leave")
  (each [line why] [["off now" "/board off takes nothing after it (not “now”)"]
                    ["leave the crew now" "/board leave takes nothing after it (not “the” “crew” “now”)"]
                    ["\"\"" "the quotes hold no name: type the name between them"]
                    ["\"crew" "the quote before “crew” is never closed: close it after the name"]
                    ["post" "post takes the words to post: /board post TEXT"]
                    ["post \"\"" "the quotes hold no post: type the post between them"]]
    (check (= why (refusal line)) (string line ": " (refusal line))))
  (check (string/has-prefix? "“my board” is no board name: " (refusal "my board")) "named in the refusals' quotes")
  (check (= "“status” is a word /board takes: a board needs another name" (get (protect (join a "status")) 1)) "the verb keeps them too")
  (check (= "crew" ((cell-fn 'member-board) a)) "and the session is where it was")
  (check (string/has-prefix? "board night:" (slash "\"night\"" a)) "a name in quotes is the name")
  (check (= "left board night" (slash "leave" a)))
  (check (= "[NAME|status|post TEXT|leave]" (get-in cells/state [:commands "board" :args]))))

(deftest "a mention starts an idle member's turn and no one else's"
  (def [a d e] (sessions "a" "d" "e"))
  (each s [a d e] (join s "wake"))
  (array/push (m :script) {:text "on it"})
  (def r (post a (string "@" d ", run the tests.")))
  (check (string/find "posted to wake: 2 others" r))
  (check (string/find (string "woke " d) r))
  (check (wait-until |(and (= 1 (turns-of d)) (nil? (turn/running-turn d)))) "d ran one turn")
  (check (zero? (turns-of e)) "e was not named")
  (def started (find |(= "turn.started" ($ "type")) (store/session-events (organism/store) d)))
  (check (= "board" (get-in started ["payload" "source" "kind"])) "the board started d's turn")
  (check (string/find (string a ": @" d ", run the tests.") (string/join (told d) "\n")) "and its first request carried the post")
  (each s [a d e] (join s nil)))

(deftest "a mention never wakes a working session, a lane or past the cap"
  (start-board {"hops" 1})
  (def [a w f] (sessions "a" "w" "f"))
  (def lane (turn/new-session :id (string "lane" fresh) :cwd home :kind "channel"))
  (each s [a w lane f] (join s "cap"))
  # w is working: a slow reply keeps its turn running
  (array/push (m :script) {:text "slow" :chunk-delay 0.3})
  (def rw (turn/submit w (turn/content-of "go")))
  (check (wait-until |(turn/running-turn w)))
  (def r (post a (string "@" w " and @" lane ": heads up")))
  (check (string/find (string w " is working") r))
  (check (string/find (string lane " is a channel lane") r))
  (turn/await-turn w (rw :turn_id) 20)
  (check (= 1 (turns-of w)) "w was given no second turn")
  (check (zero? (turns-of lane)) "nor the lane")
  # a turn the board started counts its wake; one more passes hops 1
  (array/push (m :script) {:text "ok"})
  (def ra (turn/submit a (turn/content-of "woken") :source {"kind" "board" "id" "cap/1"}))
  (turn/await-turn a (ra :turn_id) 20)
  (check (= 1 ((cell-fn 'turn-hop) a (ra :turn_id))))
  (def r2 ((cell-fn 'post-as) a a (string "@" f " your turn") 1))
  (check (string/find (string f " is not woken") r2))
  (check (string/find "board.hops" r2))
  (check (zero? (turns-of f)) "f never ran")
  (each s [a w lane f] (join s nil))
  (start-board))

(deftest "refusals say why"
  (def [a] (sessions "a"))
  (check (string/find "on no board" (refusal |(post a "hi"))))
  (check (string/find "no board name" (refusal |(join a "Bad name!"))))
  (join a "ref")
  (check (string/find "needs words" (refusal |(post a "   "))))
  (def long (refusal |(post a (string/repeat "x" 1001))))
  (check (string/find "at most 1000 characters" long))
  (check (string/find "this one is 1001" long))
  (post a "said once")
  (check (string/find "said once" (refusal |(post a "said once"))) "the same words again within a minute")
  (check (= 1 (length ((cell-fn 'posts) "ref"))) "and nothing refused was recorded")
  (check (string/find "needs a session's eval" (refusal |((cell-fn 'post) "x"))) "outside eval there is no author")
  (join a nil))

(deftest "the file is a line a post and comes back"
  (def [a] (sessions "a"))
  (join a "file")
  (post a "one")
  (post a "two\nlines")
  (def path ((cell-fn 'board-file) "file"))
  (def lines (filter |(not= "" $) (string/split "\n" (slurp path))))
  (check (= 3 (length lines)) "two posts, the second's later line its own")
  (check (string/find (string a ": one") (lines 0)))
  (check (string/find (string a ": two") (lines 1)))
  (check (= "  lines" (lines 2)) (string/format "indented under its post: %j" lines))
  (check-mode path 8r600 "only the owner reads it")
  (os/rm path)
  (join a "file")
  (check (os/stat path) "joining renders it again from the log")
  (join a nil))

(deftest "membership and cursors outlive a reopen"
  (def [a b] (sessions "a" "b"))
  (join a "keep")
  (join b "keep")
  (post a "before the reopen")
  ((cell-fn 'set-cursor) b ((cell-fn 'newest-post) "keep"))
  (def cur ((cell-fn 'cursor) b))
  (store/close (organism/store))
  (put organism/state :store (store/open store-path))
  (check (= "keep" ((cell-fn 'member-board) b)))
  (check (deep= @[a b] ((cell-fn 'members) "keep")))
  (check (= cur ((cell-fn 'cursor) b)) "the cursor stands"))

(finish)
