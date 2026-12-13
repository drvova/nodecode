# test-restart.janet -- an update's restart, end to end: an installed
# layout holding two builds that say different versions, `serve` on the
# first with a client mid-session, `update' to the second, the organism
# handing its home over once idle -- the same port, the session and its
# history on the new build, the client back through the reconnect ladder --
# and a successor that dies, after which the build before serves again,
# `current' names it and the rollback is on the record.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/client)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/gateway :as gw)
(import /nodecode/tui/model :as tm)
(import /nodecode/tui/frame)
(import /test/mock)

(when (not-on-windows "the restart end to end"
                      "its layout links current with os/symlink and a sh script plays the dying build; test-windows covers Windows' junction layout")
  (finish))

(def home (scratch-home "restart"))
(def account (util/path-join home "account"))
(util/mkdirp account)
(def m (mock/start))
(mock-config home (m :url) "anthropic" {"update" {"mode" "off"}})
(def store-path (util/path-join home "history.jsonl"))

# The layout: <rel>/<label>/nodecode beside `current'.  aaaa111 is the build
# under test; bbbb222 the same program built as another version (its version
# string, the one thing that differs, patched in a copy: same length, so the
# image is otherwise byte for byte the build's); cccc333 answers --version and
# dies when asked to serve.
(def built (first (bin)))
(def rel (util/path-join home "rel"))
(defn lay-out [lbl bytes]
  (def d (util/path-join rel lbl))
  (util/mkdirp d)
  (spit (util/path-join d "nodecode") bytes)
  (os/chmod (util/path-join d "nodecode") 8r755)
  (def r (util/run [(util/path-join d "nodecode") "--version"]))
  (spit (util/path-join d "version") (r :out)))
(def image (slurp built))
(def first-version (built-version))
(def next-version (other-version first-version))
(def dying-version (other-version next-version))
(lay-out "aaaa111" image)
(lay-out "bbbb222" (string/replace-all first-version next-version image))
(lay-out "cccc333" (string "#!/bin/sh\nif [ \"$1\" = --version ]; then echo nodecode " dying-version "; exit 0; fi\necho cccc333 will not serve >&2\nexit 3\n"))
(os/symlink "aaaa111" (util/path-join rel "current"))

(def env (merge (os/environ)
                {"NODECODE_HOME" home "HOME" account "NODECODE_MODELS_CATALOG_URL" ""
                 # No release host: everything this test runs is laid out already.
                 "NODECODE_BASE_URL" (string "file://" (util/path-join home "no-host"))}))

(defn current-label [] (util/basename (os/readlink (util/path-join rel "current"))))
(defn owner [] (store/read-owner store-path))
(defn serving [] (when (store/owned-elsewhere? store-path) (get (owner) "port")))
(defn token [] (util/trim (slurp (util/path-join home "operator-token"))))

(defn wait-frame [conn pred &opt seconds]
  (try (ev/with-deadline (or seconds 20)
         (var hit nil)
         (while (nil? hit)
           (def f ((conn :recv)))
           (when (nil? f) (break))
           (when (pred f) (set hit f)))
         hit)
    ([_] nil)))

(defn ptype [f]
  (if (= "session_stream_event" (get-in f ["payload" "type"]))
    (get-in f ["payload" "frame" "event" "type"])
    (get-in f ["payload" "type"])))

(defn closed?
  "Whether CONN's stream ends within SECONDS, the frames before it read."
  [conn seconds]
  (try (ev/with-deadline seconds (while ((conn :recv))) true) ([_] false)))

(defn subscribe [conn sid]
  ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (wait-frame conn |(= "session_stream_resumed" (ptype $))))

(defn run-turn [conn sid text reply]
  (array/push (m :script) {:text reply})
  (def r (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" text}}))
  (and (= "accepted" (r "status"))
       (wait-frame conn |(index-of (ptype $) ["turn.completed" "turn.failed"]))))

(defn release [port] ((client/http-get port "/api/gateway/release" :token (token)) 1))

(defn facts [type]
  (filter |(= type ($ "type")) (map json/decode (filter |(not (empty? $)) (util/lines (slurp store-path))))))

(def first-proc (os/spawn [(util/path-join rel "current" "nodecode") "serve" "--store" store-path] :pe env))
(def port (wait-until serving 30))
(def first-pid (get (owner) "pid"))
(var sid nil)
(var conn nil)

(deftest "serve runs the build `current' names"
  (check port "the organism publishes its port")
  (check (= "aaaa111" ((release port) "label")))
  (set conn (client/connect port :token (token)))
  (check (= first-version (get-in (client/command conn {"type" "organism_report"}) ["response" "version"]))))

(deftest "a client mid-session"
  (set sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" home}}) ["response" "session_id"]))
  (check sid)
  (subscribe conn sid)
  (def done (run-turn conn sid "remember the word heron" "heron, kept"))
  (check (= "turn.completed" (ptype done)) "the first turn completes on the first build"))

# A line shell of the first build, attached to the session through the swap.
(var shell nil)
(def shell-out @"")
(deftest "a line shell attaches"
  (set shell (os/spawn [(util/path-join rel "aaaa111" "nodecode") "resume" sid] :pe
                       (merge env {"NODECODE_LINE_SHELL" "1" :in :pipe :out :pipe :err :pipe})))
  (ev/go (fn [] (while (ev/read (shell :out) 4096 shell-out))))
  (check (wait-until |(string/find "resumed" shell-out) 20) (string shell-out)))

# The full-screen TUI's lane, its frames folded into a model as the program does.
(var lane nil)
(var lane-fiber nil)
(def lane-messages @[])
(def tui-model (tm/make-model :session-id "pending"))
(deftest "a TUI lane attaches"
  (def [l _ _] (gw/attach store-path :session sid))
  (set lane l)
  (put tui-model :session-id sid)
  (put tui-model :client lane)
  (frame/update tui-model (msg/window-size 80 24))
  (set lane-fiber (ev/go (fn [] (gw/read-loop lane (fn [message]
                                     (array/push lane-messages (message :type))
                                     (def [_ cmd] (frame/update tui-model message))
                                     (when (function? cmd) (cmd)))))))
  (gw/subscribe lane)
  (check (wait-until |(index-of :gateway-frame lane-messages) 10)))

(deftest "update hands the home to the new build once idle"
  (def r (client/command conn {"type" "admin" "op" "update" "args" ["bbbb222" false]}))
  (def text (json/decode (get-in r ["response" "value"] "{}")))
  (check (string/find "runs at the gateway's restart, once no turn is running" (text "text")) (text "text"))
  (check (= "bbbb222" (current-label)) "current names the new build")
  # The stream ends when the organism lets go; the ladder brings the client back.
  (check (closed? conn 40) "the stream ends when the organism lets go")
  (def again (client/reattach store-path :seconds 60))
  (check again "the client is back through the reconnect ladder")
  (set conn again)
  (check (= 0 (os/proc-wait first-proc)) "the first build exits once it handed over")
  (def new-pid (get (owner) "pid"))
  (check (and new-pid (not= new-pid first-pid)) "a new process serves")
  (check (= port (serving)) "on the port the first one had")
  (check (= "bbbb222" ((release port) "label")) "as the new release")
  (check (= next-version (get-in (client/command conn {"type" "organism_report"}) ["response" "version"]))
         "reporting the new build's version")
  (def resumed (subscribe conn sid))
  (def kinds (map |(get-in $ ["event" "type"]) (get-in resumed ["payload" "accumulated_frames"] [])))
  (check (index-of "turn.completed" kinds) "the session's history is intact")
  (check (string/find "heron, kept" (json/encode (get-in resumed ["payload" "accumulated_frames"] [])))
         "with the first build's answer")
  (check (wait-until |(string/find "reconnected" shell-out) 30) "the line shell reconnects by itself")
  (check (wait-until |(index-of :gateway-reattached lane-messages) 30) "the TUI's lane reconnects by itself")
  (check (< (index-of :gateway-lost lane-messages) (index-of :gateway-reattached lane-messages)))
  (check (not (tui-model :disconnected)) "and the TUI says it is connected again")
  (check (= "reconnected" (get-in tui-model [:composer-status :text])) (string/format "%j" (tui-model :composer-status)))
  (check (not (lane :closed)) "its lane rides the new connection")
  (check (string/find "the organism went away; reconnecting" shell-out) (string shell-out))
  (array/push (m :script) {:text "the shell's answer, after the swap"})
  (ev/write (shell :in) "asked from the shell\n")
  (check (wait-until |(string/find "the shell's answer, after the swap" shell-out) 20) "and its next line runs a turn there")
  (wait-until |(string/find "rounds" (string/slice shell-out (or (string/find "after the swap" shell-out) 0))) 10)
  (ev/close (shell :in))
  (check (= 0 (os/proc-wait shell)) "the shell ends as ever")
  (def done (run-turn conn sid "and now?" "still heron"))
  (check (= "turn.completed" (ptype done)) "the session continues on the new build")
  (def up (facts "organism.upgraded"))
  (check (some |(and (= "restart" (get-in $ ["payload" "mode"])) (= "bbbb222" (get-in $ ["payload" "to"]))) up)
         "the restart is on the record"))

(deftest "a successor that dies leaves the build before serving"
  (def pid (get (owner) "pid"))
  (def r (client/command conn {"type" "admin" "op" "update" "args" ["cccc333" false]}))
  (check (= "accepted" (r "status")) (string/format "%j" r))
  (check (closed? conn 40) "the stream ends when the organism lets go")
  (def again (client/reattach store-path :seconds 60))
  (check again "the client is back")
  (set conn again)
  (check (= pid (get (owner) "pid")) "the same process serves again, its own build run in its place")
  (check (= "bbbb222" ((release port) "label")) "as the release before")
  (check (= "bbbb222" (current-label)) "and current names it again")
  (check (= next-version (get-in (client/command conn {"type" "organism_report"}) ["response" "version"])))
  (def rb (find |(= "rollback" (get-in $ ["payload" "mode"])) (facts "organism.upgraded")))
  (check rb "the rollback is on the record")
  (check (and rb (string/find "exited with code 3" (get-in rb ["payload" "line"]))) (get-in rb ["payload" "line"]))
  (subscribe conn sid)
  (def done (run-turn conn sid "still there?" "yes"))
  (check (= "turn.completed" (ptype done)) "the session goes on"))

(defn api [method path &opt body]
  (def r (client/command conn {"type" "admin" "op" "api" "args" [method path (or body {})]}))
  (json/decode (get-in r ["response" "value"] "null")))

(deftest "the restart route runs this organism again in its own place"
  (def pid (get (owner) "pid"))
  (def svc (api "GET" "/api/gateway/service"))
  (check (= true (get-in svc ["restart" "able"])) (string/format "%j" svc))
  (def r (api "POST" "/api/gateway/restart"))
  (check (= "it lets the store go and runs its own command line again: this build, with config.jsonc as it is now"
            (r "text")) (string/format "%j" r))
  (check (closed? conn 40) "the stream ends when the organism lets go")
  (def again (client/reattach store-path :seconds 60))
  (check again "the client is back")
  (set conn again)
  (check (= pid (get (owner) "pid")) "the same process serves, its own build run in its place")
  (check (= port (serving)) "on the port it had")
  (subscribe conn sid)
  (def done (run-turn conn sid "after the restart?" "here"))
  (check (= "turn.completed" (ptype done)) "the session goes on"))

(deftest "a turn the restart cuts off runs on after the boot"
  (def pid (get (owner) "pid"))
  (array/clear (m :requests))
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 30)" "yield_time_ms" 60000}}]})
  (array/push (m :script) {:text "Back again; the count is done."})
  (def r (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" "count slowly to thirty"}}))
  (check (= "accepted" (r "status")) (string/format "%j" r))
  (def tid (get-in r ["response" "turn_id"]))
  (check (wait-frame conn |(= "turn.tool_call_started" (ptype $))) "the turn is in its tool call")
  (api "POST" "/api/gateway/restart")
  (check (closed? conn 40) "the stream ends when the organism lets go")
  (def again (client/reattach store-path :seconds 60))
  (check again "the client is back")
  (set conn again)
  (check (= pid (get (owner) "pid")) "the same process serves, its own build run in its place")
  (def resumed (subscribe conn sid))
  (def replayed (find |(and (= tid (get-in $ ["event" "metadata" "turn_id"])) (= "turn.completed" (get-in $ ["event" "type"])))
                     (get-in resumed ["payload" "accumulated_frames"] [])))
  # The mock answers at once: the turn may have ended before the client is back.
  (check (or replayed (= "active" (get-in resumed ["payload" "admission_state"])))
         "the reattached client sees the turn running, or its end")
  (def done (or replayed
                (wait-frame conn |(and (= "turn.completed" (ptype $)) (= tid (get-in $ ["payload" "frame" "turn_id"]))) 30)))
  (check done "the same turn completes after the boot")
  (check (= 1 (length (filter |(= tid ($ "turn_id")) (facts "turn.started")))) "started once")
  (check (find |(= tid ($ "turn_id")) (facts "turn.suspended")) "suspended by the boot")
  (check (find |(= tid ($ "turn_id")) (facts "turn.resume_claimed")) "and claimed by it")
  (check (find |(and (= tid ($ "turn_id")) (= "interrupted by process restart" (get-in $ ["payload" "result"])))
               (facts "turn.tool_result"))
         "its cut-off call closed")
  (def body (get (last (m :requests)) :body ""))
  (check (string/find "nodecode is running again" body) "the model is told it is back")
  (check (string/find "it restarted for a restart" body) body)
  (check (string/find "It picks up the turn the stop cut off." body) "and that it picks the turn up")
  (check (= "Back again; the count is done."
            (get-in (last (filter |(= tid ($ "turn_id")) (facts "turn.assistant_message_completed"))) ["payload" "blocks" 0 "text"]))
         "its answer is the resumed round's")
  # The boot briefs the user it is back, in the model's words: one side call
  # on the note, its words said to every client and to one that attaches.
  (check (wait-until |(find |(string/find "It picks up the turn the stop cut off." ($ :body)) (m :notes)) 20)
         "the note goes to the model")
  (def note-req (find |(string/find "It picks up the turn the stop cut off." ($ :body)) (m :notes)))
  (check (string/find "Brief the user, in your own words and as yourself, that you are back" (note-req :body))
         "under upstream's instruction")
  (def fresh (client/connect port :token (token)))
  ((fresh :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (def said (wait-frame fresh |(= "organism.note" (ptype $)) 20))
  (check (= "Back on my feet, none the worse for the nap." (get-in said ["payload" "text"])) "a client that attaches hears it")
  ((fresh :close)))

(deftest "a client never starts an organism while one hands over"
  (spit (store/owner-path (util/path-join home "other.jsonl"))
        (json/encode {"pid" (os/getpid) "handover" "x"}))
  (check (client/handing-over? (util/path-join home "other.jsonl")))
  (check (not (client/handing-over? store-path)) "a serving organism is not handing over"))

(when lane-fiber (ev/cancel lane-fiber "done"))
(when lane (try ((get-in lane [:conn :close])) ([_] nil)))
(when conn ((conn :close)))
(when-let [p (get (owner) "pid")] (os/execute ["kill" (string p)] :p))
(wait-until |(not (store/owned-elsewhere? store-path)) 10)
((m :close))
(finish)
