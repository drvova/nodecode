# test-gateway-control.janet -- the gateway's control surface a client with
# no shell drives (WP4): the headless slash catalog and its answers, the
# routes upstream serves beside it (config sections, update, account,
# overview, prompts, images, history, header), identity and health, the
# operator token's sources, the standing board on subscribe, the command
# result's envelope, the facts kept as evidence only, and the desktop
# notice at a turn's end.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream's tui/commands/headless.lisp, bare.lisp,
# context-view.lisp (SLASH), gateway.lisp (identity, prompts, history,
# header, the board), health.lisp, status.lisp, images.lisp, update.lisp,
# account-login.lisp, notify.lisp and client-update.lisp's token.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/config)
(import /nodecode/paths)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/gateway)
(import /nodecode/client)
(import /nodecode/notify)
(import /nodecode/api)
(import /nodecode/fork)
(import /nodecode/import/worlds)
(import /test/mock)

(def home (scratch-home "gateway-control"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(config/invalidate)
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)
(def port (gateway/start))

(defn st [] (organism/store))

(defn slash [line &opt sid & kvs]
  (cells/api "POST" "/api/gateway/slash" (merge {"line" line} (if sid {"session_id" sid} {}) (table ;kvs))))

(defn refused [f] (try (do (f) nil) ([e] (string e))))

(var ws-count 0)
(defn workspace []
  (def d (util/path-join home (string "project" (++ ws-count))))
  (util/mkdirp d)
  d)

(defn ask [sid text]
  (array/push (m :script) {:text (string "answer to " text)})
  (def r (turn/submit sid (turn/content-of text)))
  (def end (turn/await-turn sid (r :turn_id) 20))
  (check (= "turn.completed" (get end "type")) (string text " completes"))
  (r :turn_id))

(defn attach
  "A client subscribed to SID; its frames collect in :frames."
  [sid]
  (def conn (client/connect port))
  (def frames @[])
  (ev/go (fn [] (forever (def f (try ((conn :recv)) ([_] nil))) (unless f (break)) (array/push frames f))))
  ((conn :send) {"type" "client_command"
                 "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (put conn :frames frames)
  conn)

(defn kinds [conn] (seq [f :in (conn :frames)] (get-in f ["payload" "type"])))

# ------------------------------------------------------------- the catalog

(deftest "GET slash: the builtins a room runs, in /help order, then the index's `$'"
  (def cs ((cells/api "GET" "/api/gateway/slash") "commands"))
  (def names (map |($ "name") cs))
  (check (deep= (array/slice names 0 19)
                @["help" "clear" "rename" "undo" "redo" "models" "evict" "context" "status" "usage"
                  "cells" "generations" "snapshot" "snapshots" "doctor" "backup" "profile" "import" "think"])
         (string/format "%j" names))
  (check (not (index-of "fork" names)) "a shell's own move is not offered")
  (def by (tabseq [c :in cs] (c "name") c))
  (check (= false ((by "help") "session")) "/help acts on no session")
  (check (= true ((by "undo") "session")))
  (check (= "$" ((by "index") "trigger")) "the index opens on $")
  (check (string/has-prefix? "What you keep" ((by "index") "description"))))

(deftest "POST slash: help, unknown, a shell's own, aliases"
  (def help ((slash "/help") "text"))
  (check (string/has-prefix? "/help — Show commands and key bindings\n/clear — " help) help)
  (check (string/find "\n/index — What you keep" help))
  (check (= "unknown command /nope; /help lists them" ((slash "/nope") "text")))
  (check (= "/fork needs an interactive shell" ((slash "/fork") "text")))
  (def status ((slash "/status") "text"))
  (check (string/has-prefix? "Nodecode status\nNeeds attention  known runtime facts · no diagnostic probes\n" status) status)
  (check (string/find "\nDefault model  mock/m1" status) status)
  (check (string/find "\nToday · this store  API-equivalent estimates · read " status))
  (check (string/find "\nCalls / turns / failed  " status))
  (check (not (string/find "Refresh snapshots" status)) "the panel's refresh row is no line of the text")
  (check (string/find "/undo has no ambient session here" (or (refused |(slash "/undo")) "")) "no session: refused with the reason"))

(deftest "the head moves: undo, redo, clear, as text"
  (def sid (turn/new-session :cwd (workspace)))
  (check (= "nothing to undo" ((slash "/undo" sid) "text")))
  (ask sid "first thing")
  (ask sid "second\nthing")
  (check (= "rewound to before: second thing" ((slash "/undo" sid) "text")))
  (check (string/has-prefix? "redone: the head is back on " ((slash "/redo" sid) "text")))
  (check (= "nothing to redo" ((slash "/redo" sid) "text")))
  (check (= "cleared: the session is back at its start; /redo brings it back" ((slash "/new" sid) "text")) "an alias")
  (check (= "nothing to clear: the session is at its start" ((slash "/clear" sid) "text"))))

(deftest "btw: a side question answered over the recent turns, the session untouched but for its spend"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "rename the parser module")
  (def before (length (store/session-events (st) sid)))
  (array/push (m :script) {:text "You asked to rename the parser module."})
  (def a (cells/api "POST" "/api/gateway/btw" {"session_id" sid "question" "what did I ask?"
                                                "history" [{"question" "earlier?" "answer" "an earlier answer"}]}))
  (check (= "You asked to rename the parser module." (a "text")))
  (def body (string/format "%j" ((last (m :requests)) :json)))
  (check (string/find "answer a quick side question" body) "the /btw instruction")
  (check (string/find "Person: rename the parser module" body) "the recent turns' words")
  (check (string/find "Assistant: answer to rename the parser module" body))
  (check (string/find "Side question: earlier?" body) "the thread so far")
  (check (string/find "Side question: what did I ask?" body))
  (check (empty? (or (get-in (last (m :requests)) [:json "tools"]) [])) "no tools")
  (def added (array/slice (store/session-events (st) sid) before))
  (check (deep= @["side_call.usage"] (map |($ "type") added)) "nothing but the call's spend is written")
  (check (= "btw" (get-in (last added) ["payload" "purpose"])))
  (array/push (m :script) {:text "From a room."})
  (check (= "From a room." ((slash "/btw what now?" sid) "text")) "a room runs it as a slash command")
  (check (string/find "btw needs a session" (or (refused |(cells/api "POST" "/api/gateway/btw" {"question" "x"})) "")))
  (array/push (m :script) {:status 400 :body "{\"error\":{\"message\":\"the model is down\"}}"})
  (def failed (or (refused |(cells/api "POST" "/api/gateway/btw" {"session_id" sid "question" "still there?"})) ""))
  (check (and (string/find "the model is down" failed) (not (string/find "<struct" failed))) failed)
  (check (string/find "question must be" (or (refused |(cells/api "POST" "/api/gateway/btw" {"session_id" sid})) ""))))

(deftest "btw: only the turns the conversation still holds, a fork's inherited ones among them"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "SECRET first prompt")
  (ask sid "second prompt")
  (slash "/undo" sid)
  (check (string/find "SECRET first" (api/btw-context sid)))
  (check (not (string/find "second prompt" (api/btw-context sid))) "an undone turn is gone")
  (def child (util/random-id "s-" 8))
  (cells/api "POST" "/api/gateway/sessions" {"session_id" child "parent" sid})
  (gateway/materialize-standby child)
  (ask child "child prompt")
  (check (string/find "Person: SECRET first prompt" (api/btw-context child)) "a fork sees its parent's turns")
  (check (string/find "Person: child prompt" (api/btw-context child)) "then its own")
  (slash "/clear" sid)
  (check (not (string/find "SECRET" (api/btw-context sid))) "a cleared session shows nothing of before")
  (array/push (m :script) {:text "Nothing yet."})
  (cells/api "POST" "/api/gateway/btw" {"session_id" sid "question" "what did I ask?"})
  (check (not (string/find "SECRET" (string/format "%j" ((last (m :requests)) :json)))) "nor does /btw's call"))

(deftest "a fork standing by shows its parent's turns up to the turn it forks at"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "parent's first prompt")
  (def child (util/random-id "s-" 8))
  (cells/api "POST" "/api/gateway/sessions" {"session_id" child "parent" sid})
  (ask sid "parent's later prompt")
  (defn prompts [id]
    (seq [e :in (gateway/visible-events id) :when (= "turn.input_committed" (e "type"))]
      (get-in e ["payload" "message"])))
  (check (deep= @["parent's first prompt"] (prompts child)) "before its first prompt, the parent's turns to the fork")
  (array/push (m :script) {:text "The parent's."})
  (check (= "The parent's." ((cells/api "POST" "/api/gateway/btw" {"session_id" child "question" "whose?"}) "text"))
         "/btw on it answers")
  (check (string/find "Person: parent's first prompt" (string/format "%j" ((last (m :requests)) :json)))
         "from the turns it carries")
  (check (store/session (st) child) "and makes it durable, as a first prompt does")
  (check (deep= @["parent's first prompt"] (prompts child)) "the same once it is durable")
  (check (deep= @["parent's first prompt" "parent's later prompt"] (prompts sid)) "the parent keeps its own"))

(deftest "/context on a fork standing by reads the turns it carries"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "parent's prompt")
  (def child (util/random-id "s-" 8))
  (cells/api "POST" "/api/gateway/sessions" {"session_id" child "parent" sid})
  (def r (slash "/context" child))
  (check (get-in r ["context" "parts"]) (string/format "%j" r))
  (def units (get-in r ["context" "units"] []))
  (check (= 1 (length units)) (string/format "the parent's turn is in its window: %j" units))
  (def parent-history (find |(= "history" ($ "key")) (get-in (slash "/context" sid) ["context" "parts"])))
  (check (= (parent-history "tokens") ((find |(= "history" ($ "key")) (get-in r ["context" "parts"])) "tokens"))
         "measured as the parent's is")
  (check (store/session (st) child) "the fork is durable now, as /btw makes it")
  (ask child "the fork's own prompt")
  (def carried ((first units) "turn_id"))
  (def ev (cells/api "POST" (string "/api/gateway/sessions/" child "/evict") {"through" carried}))
  (check (= 1 (ev "evicted_turn_count")) (string/format "a carried turn can be evicted from the fork: %j" ev))
  (check (= 1 (length (get-in (slash "/context" sid) ["context" "units"]))) "the parent keeps it")
  (def fresh (util/random-id "s-" 8))
  (cells/api "POST" "/api/gateway/sessions" {"session_id" fresh})
  (check (string/find "no prompt" (or (refused |(slash "/context" fresh)) "")) "a fresh session says it holds nothing yet")
  (check (nil? (store/session (st) fresh)) "and stays standing by"))

(deftest "/context: the standing prompt opens to the pieces it is built from"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "hello there")
  (def r (slash "/context prompt" sid))
  (def part (find |(= "prompt" ($ "key")) (get-in r ["context" "parts"] [])))
  (check part (string/format "%j" r))
  (def items (part "items"))
  (def names (map |($ "text") items))
  (check (index-of "instructions" names) (string/join names " "))
  (check (index-of "folder" names) "a section by its name")
  (check (> (length items) 1) "more than the one line that repeated the part")
  (check (= (part "tokens") (sum (map |($ "tokens") items))) "the pieces add up to the part")
  (check (>= ((first items) "tokens") ((last items) "tokens")) "the biggest first"))

(deftest "btw: bounded -- the context cut on a character, the question and the thread capped"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid (string/repeat "é" 7000))
  (def c (api/btw-context sid))
  (check (<= (length c) (+ 3 api/btw-context-cap)) "the context holds its cap")
  (check (string/has-prefix? "…é" c) "cut on a character's start, no orphan byte")
  (check (string/find "at most" (or (refused |(cells/api "POST" "/api/gateway/btw"
                                                         {"session_id" sid "question" (string/repeat "x" (inc api/btw-question-cap))}))
                                    ""))
         "a question over its cap is refused")
  (array/push (m :script) {:text "ok"})
  (cells/api "POST" "/api/gateway/btw"
             {"session_id" sid "question" "newest?"
              "history" (seq [i :range [0 200]] {"question" (string "Q" i) "answer" (string/repeat "a" 100)})})
  (def req (last (m :requests)))
  (def user (get-in req [:json "messages" 0 "content" 0 "text"]))
  (check (< (length user) (+ api/btw-context-cap api/btw-thread-cap 200)) "the thread is capped")
  (check (string/find "Side question: Q199" user) "its newest exchanges kept")
  (check (not (string/find "Side question: Q0\n" user)) "its oldest dropped")
  (check (= api/btw-max-tokens (get-in req [:json "max_tokens"])) "a brief answer's ceiling"))

(deftest "admin: a detached op runs on its own fiber, the client's later commands answered first"
  (def conn (client/connect port))
  (def admin (gateway/state :admin))
  (def gate (ev/chan 1))
  (put gateway/state :admin (fn [op args] (if (= op "slow") (do (ev/take gate) "slow done") (admin op args))))
  (defer (put gateway/state :admin admin)
    ((conn :send) {"type" "client_command" "command" {"type" "admin" "op" "slow" "detached" true
                                                      "command_id" "c-slow" "correlation_id" "c-slow"}})
    (def r (try (ev/with-deadline 5 (client/command conn {"type" "organism_report"})) ([_] nil)))
    (ev/give gate true)
    (check (= "accepted" (get r "status")) "answered while the detached op waits")
    (def done (client/command conn {"type" "organism_report"}
                              (fn [f] (put conn :slow (get-in f ["payload" "result" "message"])))))
    (check (= "accepted" (done "status")))
    (check (= "slow done" (or (conn :slow) (get-in ((conn :recv)) ["payload" "result" "message"]))) "the op's result follows")
    ((conn :close))))

(deftest "rename: the dialog typed alone, a name, the made name back"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "name me")
  (def bare (slash "/rename" sid))
  (check (= "Name this session" (get-in bare ["dialog" "title"])))
  (check (= "/rename" (get-in bare ["dialog" "rows" 0 "ask" "line"])) "the ask row runs /rename TEXT")
  (check (= "/rename default" (get-in bare ["dialog" "rows" 1 "run" "enter"])))
  (check (string/has-prefix? "Name this session\nNow: name me\n- Type a new name -- " (bare "text")) (bare "text"))
  (check (= "renamed: Ledger work" ((slash "/rename Ledger work" sid) "text")))
  (def named ((slash "/rename Ledger" sid) "text"))
  (check (= "renamed: Ledger" named) named)
  (check (= "Ledger" (get (store/session (st) sid) "title")))
  # 64 characters, not bytes: a long name in a wide script keeps whole characters.
  (def long (string/repeat "日本語" 30))
  (slash (string "/rename " long) sid)
  (def kept (get (store/session (st) sid) "title"))
  (check (= (string/slice long 0 (* 3 64)) kept) (string "64 whole characters: " (length kept) " bytes")))

(deftest "evict and think: bare dialogs, a percent, an unoffered word"
  (def sid (turn/new-session :cwd (workspace)))
  (def d (slash "/evict" sid))
  (check (= "Evict context" (get-in d ["dialog" "title"])))
  (check (= "/evict 50" (get-in d ["dialog" "rows" 0 "run" "enter"])))
  (check (= "/evict offers no such choice; /evict alone shows what it does" ((slash "/evict lots" sid) "text")))
  (check (= "nothing to evict" ((slash "/compact 50" sid) "text")))
  (ask sid "one") (ask sid "two") (ask sid "three")
  (check (= "Evicted 1 turn (50% of history context) · 2 turns retained" ((slash "/evict 50" sid) "text")))
  (def think (slash "/think" sid))
  (check (or (get-in think ["dialog" "rows"]) (string/find "offers no reasoning control" (think "text"))))
  (check (string? ((slash "/effort" sid) "text"))))

(deftest "status, cells, generations: upstream's words"
  (def lines (api/status-lines nil nil))
  (check (= ["Runtime" "Reading the gateway…"] (tuple/slice (lines 1) 0 2)) "no snapshot yet")
  (def text (api/status-report-text @{"as_of" 0 "identity" @{"error" "down"} "health" @[] "notices" @[]
                                      "activity" @{"sessions" @[]}} @{"error" "no usage"}))
  (check (string/find "\n! Identity  unavailable — down\n" text) text)
  (check (string/find "\n! Usage  unavailable — no usage" text))
  (check (string/find "No reported warnings  in the reported health facts and standing notices" text))
  (def cells-text (api/render-cells))
  (check (or (string/has-prefix? "cell " cells-text) (string/has-prefix? "no cells: " cells-text)) cells-text)
  (check (= "Say what it should do, starting “Make a cell named ledger that …”: the agent asks what it still needs, then builds it as a cell of its own, on at once."
            ((slash "/cells new ledger") "text")))
  (check (string/find "“Make a cell that tracks spend…”" ((slash "/cells new tracks spend") "text")))
  (def none (slash "/generations"))
  (check (or (= "No generation sealed yet: the first is sealed once a launch's folder proves." (none "text"))
             (string/has-prefix? "Generations · " (none "text"))) (none "text"))
  (check (= "Generations" (get-in none ["dialog" "title"])))
  (check (string/has-prefix? "There is no generation 999: " ((slash "/generations 999") "text")))
  (when-let [now ((api/generations-json) "now")]
    (unless (= :null now)
      (def ask (slash (string "/generations " now)))
      (check (string/has-prefix? "You are on " (ask "text")) (ask "text"))
      (check (string/find "\nNothing moves: the folder stands here." (ask "text")))
      (check (= "esc back" (get-in ask ["dialog" "hint"])))))
  (check (= "generations: no such change; /generations alone lists them" ((slash "/generations x y z") "text"))))

(deftest "bare dialogs: models, usage, cells, profile, import, as a room draws them"
  (def sid (turn/new-session :cwd (workspace)))
  (def models (slash "/models" sid))
  (check (= "Models" (get-in models ["dialog" "title"])) (models "text"))
  (check (string/has-prefix? "Main mock/m1 · auxiliary same as main · decider " (get-in models ["dialog" "summary"])))
  (check (deep= @["Main" "Auxiliary" "Decider"] (map |($ "label") (get-in models ["dialog" "tabs"]))))
  (def m1 (find |(= "/models mock m1" (get-in $ ["run" "enter"])) (get-in models ["dialog" "rows"])))
  (check (and m1 (= "●" (m1 "mark")) (= "main" (m1 "key"))) "the model in use, marked")
  (check (find |(= "/models aux default" (get-in $ ["run" "enter"])) (get-in models ["dialog" "rows"])))
  (check (find |(= "/models decider none" (get-in $ ["run" "enter"])) (get-in models ["dialog" "rows"])))
  (def usage (slash "/usage" sid))
  (check (deep= @["/usage today" "/usage 7d" "/usage 30d" "/usage all"]
            (map |(get-in $ ["run" "enter"]) (get-in usage ["dialog" "rows"]))))
  (check (string/has-prefix? "Usage\n" (usage "text")) (usage "text"))
  (def c (slash "/cells" sid))
  (check (= "Cells" (get-in c ["dialog" "title"])))
  (check (= "/cells new" (get-in (last (get-in c ["dialog" "rows"])) ["run" "enter"])))
  (def pr (slash "/profile" sid))
  (check (= "Profiles" (get-in pr ["dialog" "title"])))
  (check (string/find " · this one is " (get-in pr ["dialog" "summary"])))
  (check (= "/profile default" (get-in pr ["dialog" "rows" 0 "run" "enter"])))
  (def home-row (slash "/profile default" sid))
  (check (= "default" (get-in home-row ["dialog" "title"])) (home-row "text"))
  (check (string/find "/profile export default" (string/format "%j" (home-row "dialog"))))
  (def sw (slash "/profile switch work" sid))
  (check (= "/profile use work" (get-in sw ["dialog" "rows" 0 "run" "enter"])))
  (set worlds/*agent-home* (util/path-join home "no-agents"))
  (def im (slash "/import" sid))
  (check (= "Import" (get-in im ["dialog" "title"])))
  (check (= "/import all" (get-in im ["dialog" "rows" 0 "run" "enter"])))
  (check (= "/import --source" (get-in im ["dialog" "rows" 1 "ask" "line"])) "no agent here: the field next")
  (check (= "/import --sources" (get-in (last (get-in im ["dialog" "rows"])) ["run" "enter"])))
  (check (= "no repository source here: /import brings one's skills and MCP servers" ((slash "/import --sources") "text")))
  (check (string/find "unknown word --nope: /import alone offers what it reads" (or (refused |(slash "/import --nope")) "")))
  (check (string/find "is not a world this build knows" (or (refused |(slash "/import nowhere-at-all")) "")))
  (def box (util/path-join home "box"))
  (util/mkdirp (util/path-join box ".codex"))
  (spit (util/path-join box ".codex/config.toml") "model = \"gpt-5\"\n")
  (spit (util/path-join box ".codex/AGENTS.md") "# Codex rules\n\nSmall diffs.\n")
  (set worlds/*agent-home* box)
  (def offer (slash "/import" sid))
  (check (= "Codex" (get-in offer ["dialog" "rows" 0 "detail"])) "the agents found, named")
  (check (= "/import codex" (get-in offer ["dialog" "rows" 1 "run" "enter"])))
  (check (= "~/.codex/" (get-in offer ["dialog" "rows" 1 "detail"])))
  (def preview (slash "/import codex" sid))
  (check (string/has-prefix? "import Codex (dry run): " (preview "text")) (preview "text"))
  (check (string/find " — the report is in " (preview "text")))
  (check (= "/import codex --yes" (get-in preview ["dialog" "rows" 0 "run" "enter"])) (string/format "%j" (preview "dialog")))
  (check (= "Codex" (get-in preview ["dialog" "context"])))
  (set worlds/*agent-home* nil)
  (def g (cells/api "GET" "/api/gateway/slash"))
  (def names (map |($ "name") (g "commands")))
  (check (< (index-of "profile" names) (index-of "import" names) (index-of "think" names)) "import between profile and think")
  (check (= false ((find |(= "import" ($ "name")) (g "commands")) "session")) "import needs no session"))

(deftest "the index: the picker, a reload, a search"
  (def bare (slash "/index"))
  (check (= "Index" (get-in bare ["dialog" "title"])))
  (check (string/find " hot · " (bare "text")))
  (def rows (get-in bare ["dialog" "rows"]))
  (check (= "/index" (get-in rows [(- (length rows) 2) "ask" "line"])))
  (check (= "/index reload" (get-in (last rows) ["run" "enter"])))
  (check (= "index: pinned again at this conversation's next request" ((slash "/index reload") "text")))
  (check (string/has-prefix? "nothing kept mentions \"zzqx-nothing\"" ((slash "/index zzqx-nothing") "text"))))

(deftest "a cell's command: the draft it reads, its effects, the effects the caller performs"
  (var seen nil)
  (put-in cells/state [:commands "drafty"]
          (cells/command-entry "drafty"
                               (fn [args sid &named draft]
                                 (set seen [(dyn :slash-effects) draft])
                                 ["copied" nil [[:clipboard draft] [:draft "new" :how :append]]])
                               "Copies the draft" [:reads [:draft] :session false]))
  (def entry (find |(= "drafty" ($ "name")) ((cells/api "GET" "/api/gateway/slash") "commands")))
  (check (deep= @["draft"] (entry "reads")))
  (check (= false (entry "session")))
  (def r (slash "/drafty" nil "draft" "the composer's text" "effects" ["clipboard" "teleport"]))
  (check (= "copied" (r "text")))
  (check (deep= @[@{"clipboard" "the composer's text"} @{"draft" "new" "how" "append"}] (r "effects")) (string/format "%j" (r "effects")))
  (check (deep= [@[:clipboard] "the composer's text"] seen) "a name it does not know is dropped")
  (put-in cells/state [:commands "drafty"] nil))

# ------------------------------------------------------------- the routes

(deftest "config: the core's sections listed, a write, a probe"
  (def listing (cells/api "GET" "/api/gateway/config"))
  (def notify (find |(= "notify" ($ "key")) (listing "sections")))
  (check notify "the notify section is the core's")
  (def r (cells/api "POST" "/api/gateway/config" {"path" ["notify" "scope"] "value" "all"}))
  (check (= "set notify.scope" (r "said")) (r "said"))
  (check (= "all" (config/get-in ["notify" "scope"])))
  (check (string/find "notify.scope offers no choices"
                      (or (refused |(cells/api "POST" "/api/gateway/config/probe" {"path" ["notify"] "field" "scope"})) "")))
  (cells/api "POST" "/api/gateway/config" {"path" ["notify"] "remove" true})
  (check (nil? (config/get-in ["notify"]))))

(deftest "identity: eval among the tools, the standing notices, the runtime"
  (organism/notice "kept standing" :key "test-board")
  (def id (cells/api "GET" "/api/gateway/identity"))
  (check (= "eval" (first (id "tools"))))
  (check (index-of "kept standing" (id "notices")))
  (check (has-key? id "runtime"))
  (organism/notice nil :key "test-board"))

(deftest "health: the sessions the store holds"
  (def facts (cells/api "GET" "/api/gateway/health"))
  (def s (find |(= "sessions" ($ "key")) facts))
  (check (and s (scan-number (s "detail"))) (string/format "%j" facts)))

(deftest "doctor: the config parses, each dotted key nothing reads, each section wanting"
  (def path (paths/config-path))
  (def text (slurp path))
  (def cfg (json/decode-jsonc text))
  (put cfg "goal.check_seconds" 1920)
  (spit path (json/encode cfg 2))
  (config/invalidate)
  (def facts ((cells/api "POST" "/api/gateway/doctor") "facts"))
  (def c (find |(= "config" ($ "key")) facts))
  (check (string/has-prefix? "parses · " (c "detail")) (c "detail"))
  (def mk (find |(= "misplaced-key" ($ "key")) facts))
  (check (= "goal.check_seconds" (get mk "label")))
  (check (= "read by nothing: a dot does not nest a key" (get mk "detail")))
  (check (= "write it nested: \"goal\": {\"check_seconds\": 1920}" (get mk "remedy")) (get mk "remedy"))
  (def said ((slash "/doctor") "text"))
  (check (string/find "goal.check_seconds" said) said)
  (spit path text)
  (config/invalidate))

(deftest "overview: each section of its own"
  (def o (cells/api "GET" "/api/gateway/overview"))
  (each k ["as_of" "identity" "mode" "health" "notices" "activity"] (check (has-key? o k) k))
  (check (not (has-key? o "target")))
  (def sid (turn/new-session :cwd (workspace)))
  (check (get-in (cells/api "GET" (string "/api/gateway/overview?session_id=" sid)) ["target" "provider"])))

(deftest "prompts newest first, each with its lane; history pages; the header"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "older prompt")
  (ask sid "newer prompt")
  (def ps ((cells/api "GET" "/api/gateway/prompts") "prompts"))
  (check (= "newer prompt" ((first ps) "text")))
  (check (= "tui" ((first ps) "lane")))
  (def all (cells/api "GET" (string "/api/gateway/sessions/" sid "/history")))
  (check (= sid (all "session_id")))
  (check (false? (all "has_more")))
  (def page (cells/api "GET" (string "/api/gateway/sessions/" sid "/history?limit=2")))
  (check (page "has_more") "an older page waits")
  (def older (cells/api "GET" (string "/api/gateway/sessions/" sid "/history?before=" (page "next_before") "&limit=512")))
  (check (false? (older "has_more")))
  (check (not (find |(= "turn.provider_request" ($ "kind")) (all "frames"))) "evidence is no frame")
  (def h (cells/api "GET" (string "/api/gateway/sessions/" sid "/header")))
  (check (= "older prompt" (h "title")) (h "title"))
  (check (pos? (h "through")))
  (check (dictionary? (h "session_usage"))))

(deftest "images, update, account: their words, their refusals"
  (check (string? ((cells/api "GET" "/api/gateway/images") "text")))
  (check (string/find "save takes" (or (refused |(cells/api "POST" "/api/gateway/images/save" {})) "")))
  (def u (cells/api "POST" "/api/gateway/update" {"check" true}))
  (check (string? (u "text")))
  (check (indexed? (u "held")))
  (check (string/find "mode must be" (or (refused |(cells/api "POST" "/api/gateway/account/login" {"mode" "x"})) ""))))

# ------------------------------------------------------------- the wire

(deftest "subscribe: the board, the result's envelope, no evidence streamed"
  (def dir (workspace))
  (def sid (turn/new-session :cwd dir))
  (ask sid "hello")
  (organism/notice "a standing word" :key "test-standing" :level :warning)
  (def c (attach sid))
  (check (wait-until |(index-of "organism.notices" (kinds c))) "the board")
  (def board (find |(= "organism.notices" (get-in $ ["payload" "type"])) (c :frames)))
  (check (find |(= "test-standing" ($ "key")) (get-in board ["payload" "notices"])))
  (check (wait-until |(find |(and (= "organism.notice" (get-in $ ["payload" "type"]))
                                  (= "test-standing" (get-in $ ["payload" "key"]))) (c :frames)))
         "each standing entry said")
  (def replay (find |(= "session_stream_resumed" (get-in $ ["payload" "type"])) (c :frames)))
  (check (not (find |(index-of ($ "kind") ["turn.provider_request" "session.titled"])
                    (get-in replay ["payload" "accumulated_frames"]))))
  (check (= dir (get-in replay ["payload" "cwd"])) "the replay names the session's folder")
  ((c :send) {"type" "client_command" "command" {"type" "run_command" "name" "help" "session_id" sid "command_id" "c-1"}})
  (def res (wait-until |(find |(= "gateway_turn_command_result" (get-in $ ["payload" "type"])) (c :frames))))
  (check (= sid (get res "session_id")) "the session beside the result")
  (check (= 0 (get res "sequence")))
  (check (string/has-prefix? "/help — " (get-in res ["payload" "result" "message"])))
  ((c :send) {"type" "client_command" "command" {"type" "list_commands" "command_id" "c-2"}})
  (def listed (wait-until |(find |(= "list_commands" (get-in $ ["payload" "result" "command"])) (c :frames))))
  (check (find |(= "/undo" ($ "name")) (get-in listed ["payload" "result" "response" "commands"])))
  (organism/notice nil :key "test-standing")
  ((c :close)))

(deftest "subscribe: a fork's replay carries the turns it inherits, standing by or durable"
  (def sid (turn/new-session :cwd (workspace)))
  (ask sid "the parent's prompt")
  (def child (util/random-id "s-" 8))
  (cells/api "POST" "/api/gateway/sessions" {"session_id" child "parent" sid})
  (ask sid "after the fork")
  (defn replayed [id]
    (def c (attach id))
    (def r (wait-until |(find |(= "session_stream_resumed" (get-in $ ["payload" "type"])) (c :frames))))
    ((c :close))
    (seq [f :in (get-in r ["payload" "accumulated_frames"] [])
          :when (= "turn.input_committed" (get-in f ["event" "type"]))]
      (get-in f ["event" "payload" "message"])))
  (check (deep= @["the parent's prompt"] (replayed child)) "before its first prompt")
  (gateway/materialize-standby child)
  (ask child "the fork's own")
  (check (deep= @["the parent's prompt" "the fork's own"] (replayed child)) "then its own after them")
  (check (deep= @["the parent's prompt" "after the fork"] (replayed sid)) "the parent's are its own"))

# ------------------------------------------------------------- notify

(deftest "a shell attaching mid-fork is sent each running call's last progress frame"
  (def sid (turn/new-session :cwd (workspace)))
  (def frame {"type" "session_fork_progress" "session_id" sid "tool_call_id" "call-9"
              "forks" [{"index" 1 "task" "look"}]})
  (put-in fork/state [:calls "call-9"] @{:session sid :sent (json/encode frame)})
  (def conn (attach sid))
  (wait-until |(index-of "session_fork_progress" (kinds conn)) 5)
  (def got (find |(= "session_fork_progress" (get-in $ ["payload" "type"])) (conn :frames)))
  (check (= "call-9" (get-in got ["payload" "tool_call_id"])))
  (check (= sid (get-in got ["payload" "session_id"])))
  (put-in fork/state [:calls "call-9"] nil)
  ((conn :close)))

(deftest "status rows ride the board: every shell, never the model, cleared with their cell"
  (def sid (turn/new-session :cwd (workspace)))
  (def conn (attach sid))
  (wait-until |(index-of "organism.notices" (kinds conn)) 5)
  (check (= "codex: 41% of the week" (organism/status-row "codex: 41% of the week" :key "codex-sub")))
  (organism/status-row "two\nlines" :key "ticker" :session-id sid :draft "run the tests" :verb "use")
  (defn last-rows [] (get-in (last (filter |(= "organism.notices" (get-in $ ["payload" "type"])) (conn :frames))) ["payload" "rows"]))
  (wait-until |(= 2 (length (or (last-rows) []))) 5)
  (def rows (last-rows))
  (check (deep= @["codex-sub" "ticker"] (map |($ "key") rows)))
  (check (= "two lines" ((rows 1) "text")) "one line")
  (check (= sid ((rows 1) "session_id")))
  (check (= "run the tests" ((rows 1) "draft")))
  (check (nil? ((rows 0) "session_id")) "no session, no field")
  (check (not (find |(and (= "organism.notice" (get-in $ ["payload" "type"]))
                          (string/find "codex: 41%" (get-in $ ["payload" "text"] ""))) (conn :frames))) "no toast")
  (check (nil? (get-in organism/state [:notices "codex-sub"])) "the model's board carries no row")
  (check (string/find "not both" (or (refused |(organism/status-row "x" :key "k" :draft "a" :run "/b")) "")))
  (check (string/find "slash line" (or (refused |(organism/status-row "x" :key "k" :run "weather")) "")))
  (check (string/find "neither" (or (refused |(organism/status-row "x" :key "k" :verb "open")) "")))
  (organism/status-row nil :key "codex-sub")
  (organism/status-row "" :key "ticker")
  (wait-until |(empty? (or (last-rows) [1])) 5)
  (check (empty? (last-rows)) "nil or empty clears")
  (with-dyns [:nc/cell @{:name "ticker-cell"}] (organism/status-row "BTC 91k" :key "btc" :run "/btc open"))
  (organism/status-row "mine" :key "mine")
  (with-dyns [:nc/cell @{:name "other-cell"}] (organism/status-row nil :key "btc"))
  (check (= 2 (length (organism/state :rows))) "another cell's clear leaves it")
  (organism/end-cell-rows "ticker-cell")
  (check (deep= @["mine"] (map first (organism/state :rows))) "its cell stopped: its rows go")
  (organism/status-row nil :key "mine")
  ((conn :close)))

(deftest "notify: a turn's end pops once, by scope, its words"
  (def launched @[])
  (def real notify/launch)
  (set notify/launch (fn [argv] (array/push launched argv)))
  (def ws (workspace))
  (def sid (turn/new-session :cwd ws))
  (ask sid "no section, no notice")
  (check (empty? launched))
  (config/set-in! ["notify"] @{"command" ["say" "{title}: {body}"]})
  (ask sid "attached scope, nobody attached")
  (check (empty? launched) "nobody received it")
  (config/set-in! ["notify" "scope"] "all")
  (ask sid "all scope")
  (check (deep= @[@["say" (string "Nodecode: Ready for input — " (util/basename ws))]] launched) (string/format "%j" launched))
  (notify/turn-end @{"type" "turn.completed" "turn_id" (get-in notify/state [:turn]) "session_id" sid} true)
  (check (= 1 (length launched)) "one notice a turn")
  (notify/turn-end @{"type" "turn.failed" "turn_id" "t-x" "session_id" sid "payload" {"error" "boom\nmore"}} true)
  (check (= (string "Nodecode: Turn failed — " (util/basename ws) ": boom") ((last launched) 1)))
  (notify/turn-end @{"type" "turn.cancelled" "turn_id" "t-y" "session_id" sid} true)
  (check (= 2 (length launched)) "a cancel is silent")
  (check (deep= ["notify-send" "--app-name=Nodecode" "{title}" "{body}"] (notify/default-command "b" :linux)))
  (check (nil? (notify/default-command "b" :windows)) "Windows: no program, its own notice")
  (check (= "powershell.exe" (first (notify/default-command "b" :wsl))) "WSL crosses into Windows through PowerShell")
  (config/set-in! ["notify"] nil)
  (set notify/launch real))

# ------------------------------------------------------------- the token

(deftest "the operator token: the environment, the file, the config, as upstream resolves it"
  (def saved [(os/getenv "NODECODE_GATEWAY_OPERATOR_TOKEN") (os/getenv "NODECODE_OPERATOR_TOKEN")])
  (os/setenv "NODECODE_GATEWAY_OPERATOR_TOKEN" nil)
  (os/setenv "NODECODE_OPERATOR_TOKEN" nil)
  (def file-token (util/trim (slurp (paths/token-path))))
  (check (= "operator-token" (util/basename (paths/token-path))) "upstream's file name")
  (check (= file-token (client/operator-token)) "the file")
  (check (= file-token (gateway/operator-token)) "the gateway minted it there")
  (check-mode (paths/token-path) 8r600)
  (os/setenv "NODECODE_OPERATOR_TOKEN" "from-env-2")
  (check (= "from-env-2" (client/operator-token)))
  (os/setenv "NODECODE_GATEWAY_OPERATOR_TOKEN" "from-env-1")
  (check (= "from-env-1" (client/operator-token)) "the gateway's own name first")
  (os/setenv "NODECODE_GATEWAY_OPERATOR_TOKEN" nil)
  (os/setenv "NODECODE_OPERATOR_TOKEN" nil)
  (os/rename (paths/token-path) (string (paths/token-path) ".aside"))
  (config/set-in! ["gateway" "operator_token"] "from-config")
  (check (= "from-config" (client/operator-token)) "the shared config last")
  (config/set-in! ["gateway" "operator_token"] nil)
  (check (nil? (client/operator-token)))
  (os/rename (string (paths/token-path) ".aside") (paths/token-path))
  (os/setenv "NODECODE_GATEWAY_OPERATOR_TOKEN" (saved 0))
  (os/setenv "NODECODE_OPERATOR_TOKEN" (saved 1)))

# ------------------------------------------------------------- the listing

(deftest "a model pick checked against the provider's own listing"
  (def cache (util/path-join home "provider-models.json"))
  (spit cache (json/encode {"mock" {"fetched_at" (os/time) "base_url" (m :url) "error" :null
                                    "models" [{"id" "m1"} {"id" "m2"}]}}))
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" cache)
  (def want "mock lists no model \"nope\"; pick one it lists: m1, m2 (or declare it under providers.mock.models if mock serves it unlisted)")
  (check (= want (api/model-unoffered "mock" "nope")))
  (check (nil? (api/model-unoffered "mock" "m2")) "an id the listing offers")
  (def default-refused (refused |(cells/api "POST" "/api/gateway/model" {"model" "nope"})))
  (check (string/find want (or default-refused "")) default-refused)
  (check (= "m1" (config/get-in ["general" "default_model" "model"])) "a refused pick moves nothing")
  (def sid (turn/new-session :cwd (workspace)))
  (check (string/find want (or (refused |(cells/api "POST" (string "/api/gateway/sessions/" sid "/model") {"model" "nope"})) "")))
  (check (string/find want (or (refused |(slash "/models nope" sid)) "")) "the headless pick")
  (check (string/find want (or (refused |(cells/api "POST" "/api/gateway/auxiliary-model" {"model" "nope"})) "")) "the auxiliary pick")
  (config/set-in! ["providers" "mock" "models"] [{"id" "nope"}])
  (check (nil? (api/model-unoffered "mock" "nope")) "an id providers.<id>.models declares passes on sight")
  (config/set-in! ["providers" "mock" "models"] nil)
  (spit cache (json/encode {"mock" {"fetched_at" (os/time) "base_url" (m :url) "error" :null
                                    "models" (seq [i :range [0 15]] {"id" (string "x" (+ 10 i))})}}))
  (check (string/has-suffix? "x21 and 3 more (or declare it under providers.mock.models if mock serves it unlisted)"
                             (or (api/model-unoffered "mock" "nope") "")) "twelve shown, the rest counted")
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" "")
  (check (nil? (api/model-unoffered "mock" "nope")) "no listing answers: any id"))

(deftest "(help :image) is on the manual while the gateway serves"
  (def text (organism/help-topic :image))
  (check (and text (string/find (string "owns the store " store-path " and serves its gateway") text)) text)
  (check (string/find "another profile is another home and another organism, run with `nodecode -p NAME'" text))
  (check (find |(= :image ($ 0)) (organism/state :help-topics)) "its line rides the help section"))

(deftest "a connection's commands can compile patterns that name :d -- /usage and /status said `unknown rule'"
  (def conn (client/connect port))
  (def admin (gateway/state :admin))
  # A route compiles its pattern where it runs: on the connection's fiber.
  (put gateway/state :admin (fn [op args] (string ((peg/match ~(<- :d+) (string (args 0))) 0))))
  (defer (put gateway/state :admin admin)
    (def r (client/command conn {"type" "admin" "op" "digits" "args" ["2026-12"]}))
    (check (= "2026" (get-in r ["response" "value"])) (string/format "%j" r)))
  ((conn :close)))

(deftest "an admin op's refusal reaches the client as its words, not a struct"
  (def conn (client/connect port))
  (def admin (gateway/state :admin))
  (put gateway/state :admin
       (fn [op args] (cells/api "POST" "/api/gateway/btw" {"session_id" "s-nothere" "question" "q"})))
  (defer (put gateway/state :admin admin)
    (def r (client/command conn {"type" "admin" "op" "api" "args" [] "detached" true}))
    (check (= "rejected" (r "status")))
    (check (string/find "btw needs a session" (string (r "message"))) (string/format "%j" r)))
  ((conn :close)))

(deftest "a cleared setting's null lives through the admin lane's raw body"
  (cells/api "POST" "/api/gateway/auxiliary-model" {"provider" "mock" "model" "m1"})
  (check (= "m1" ((cells/api "GET" "/api/gateway/auxiliary-model") "model")) "picked")
  (check (refused |(cells/api "POST" "/api/gateway/auxiliary-model" (json/decode "{\"model\": null}")))
         "decoded as a lane frame is, the null is gone: refused")
  (cells/api "POST" "/api/gateway/auxiliary-model" (json/decode "{\"model\": null}" true))
  (check (= :null ((cells/api "GET" "/api/gateway/auxiliary-model") "model")) "kept, it clears: Same as main"))

((m :close))
(finish)
