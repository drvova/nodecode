# test-snapshot.janet -- snapshots: the organism frozen whole and booted
# again exactly (closures, a counter a layer replay could not reproduce,
# hooks, the registry's history, cell state), switching between snapshots and
# the folder, what cannot be frozen reported, the refusals, a restore across
# a real restart of the built program, `trial', and the warm launch cache.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/store)
(import /nodecode/client)
(import /nodecode/organism)
(import /nodecode/registry)
(import /nodecode/exec)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/images)
(import /nodecode/turn)
(import /nodecode/launch)
(import /test/mock)

(def home (scratch-home "snapshot"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn ev [form]
  (def [t e] (exec/run @{"form" form "yield_time_ms" 10000} :session-id "s-snap" :cwd home))
  (when e (eprint "    eval error: " t))
  t)

(deftest "a closure and a counter defined by eval survive a snapshot exactly"
  (ev "(defn make-counter [] (var n 0) (fn [] (++ n)))\n(def tick (make-counter))\n(tick)\n(tick)")
  (ev "(var counter 0)\n(defn bump [] (++ counter))\n(bump)\n(bump)\n(bump)")
  (ev "(def table-value @{:a [1 2 3] :nested @{:b \"text\"}})")
  (def said (images/save-image "first"))
  (check (string/find "Snapshot first taken" said) said)
  (check (string/find "s (" said) "the time with its unit against it")
  (check (string/find "): /snapshots switch first goes back to it" said) said)
  (check (util/file? (images/image-path "first")) "the image is written under the home")
  (check (util/file? (images/manifest-path "first")) "with its manifest")
  (check-mode (images/image-directory "first") 8r700 "its directory is private")
  (check-mode (images/manifest-path "first") 8r600 "its manifest too")
  # The organism goes on, and moves away from what was frozen.
  (check (= "3" (ev "(tick)")) "the closure runs on after the save")
  (ev "(bump)\n(put table-value :a :changed)")
  # Back to the folder: the layer replays its text, so the runtime state is gone.
  (check (string/find "running fresh from files" (images/switch-image nil)))
  (check (string/find "(1 0)" (ev "[(tick) counter]")) "a layer replay starts the closure and the counter again")
  (check (string/find "running from snapshot first" (images/switch-image "first")))
  (check (string/find "(3 3)" (ev "[(tick) counter]")) "the snapshot holds both exactly as they stood")
  (check (string/find "(1 2 3)" (ev "(table-value :a)")) "and the values")
  (check (= "4" (ev "(bump)")) "a restored function still reaches its restored var"))

(deftest "hooks and the registry's history are preserved"
  (ev "(defn greet [who] (string \"hello \" who))")
  (ev "(defn greet [who] (string \"hi \" who))")
  (ev "(hook 'greet :shout (fn [next who] (string/ascii-upper (next who))))")
  (check (string/find "HI BOB" (ev "(greet \"bob\")")) "the hook runs live")
  (def versions (length ((registry/entry 'greet) :versions)))
  (images/save-image "hooked")
  (images/switch-image nil)
  (check (string/find "hi bob" (ev "(greet \"bob\")")) "a live-only hook is gone in a fresh folder load")
  (images/switch-image "hooked")
  (check (string/find "HI BOB" (ev "(greet \"bob\")")) "the snapshot holds the hook")
  (check (= versions (length ((registry/entry 'greet) :versions))) "and every version of the definition")
  (ev "(revert 'greet)")
  (check (string/find "HELLO BOB" (ev "(greet \"bob\")")) "revert walks back through the restored history, the hook kept")
  (check (string/find "verbs" (ev "(help)")) "a shipped helper works after the switches"))

(deftest "switching between snapshots, and back to the folder"
  (ev "(var mood :calm)")
  (images/save-image "calm")
  (ev "(set mood :busy)")
  (images/save-image "busy")
  (check (string/find "running from snapshot calm" (images/switch-image "calm")))
  (check (string/find ":calm" (ev "mood")))
  (check (string/find "<- running now" (images/saved-images-text (get-in organism/state [:image :name]))) "the list marks the running one")
  (images/switch-image "busy")
  (check (string/find ":busy" (ev "mood")))
  (check (string/find "running fresh from files" (images/switch-image nil)))
  (check (string/find "already running fresh from files" (try (images/switch-image nil) ([e] e))) "a switch to where it is refuses")
  (check (string/find ":calm" (ev "mood")) "the folder holds the value as kept"))

(deftest "values that cannot be frozen are reported, the rest kept"
  (ev "(def listener (net/listen \"127.0.0.1\" 0))\n(def kept-too 42)")
  (def said (images/save-image "with-socket"))
  (check (string/find "not kept" said) said)
  (check (string/find "listener" said) "the stream is named")
  (check (string/find "can only marshal stream" said) "with marshal's reason")
  (def m (images/saved-image-manifest "with-socket"))
  (check (find |(= "listener" ($ "name")) (m "unsaved")) "the manifest lists it")
  (check (string/find "with-socket" (images/saved-images-text)) "the list shows the snapshot")
  (check (string/find "1 not kept" (images/saved-images-text)) "and says something was not kept")
  (images/switch-image "with-socket")
  (check (string/find "42" (ev "kept-too")) "what could be frozen came back")
  (check (string/find "unknown symbol listener" (ev "listener")) "what could not is absent, not faked")
  (images/switch-image nil)
  (ev "(forget listener)"))

(deftest "a cell is stopped before the save and started again by its :start"
  (def src (util/path-join home "src" "ticker"))
  (util/mkdirp src)
  (spit (util/path-join src "cell.jdn") (string/format "%j" {:name "ticker" :version "1.0.0"}))
  (spit (util/path-join src "cell.janet") ```
(var starts 0)
(var worker nil)
(var going false)
(var seen @[])
(define-cell ticker
  :start (fn [cfg]
           (++ starts)
           (set going true)
           (set worker (ev/go (fn [] (while going (ev/sleep 0.002)))))
           (fn [] (set going false)))
  :tool ["starts" "How often the ticker started." {"type" "object"}
         (fn [input ctx] (array/push seen (length seen)) (string starts " " (length seen)))])
```)
  (def rec (cells/install src))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (array/push (get-in cells/state [:cells "ticker" :env 'seen :ref 0]) :a :b)
  (def said (images/save-image "cells"))
  (check (not (string/find "not kept" said)) (string "a stopped cell freezes whole: " said))
  (def cenv (get-in cells/state [:cells "ticker" :env]))
  (check (= 2 (get-in cenv ['starts :ref 0])) "the cell started again after the save")
  (check (not (index-of (fiber/status (get-in cenv ['worker :ref 0])) [:dead :error])) "its fiber runs again")
  (images/switch-image nil)
  (images/switch-image "cells")
  (def cenv2 (get-in cells/state [:cells "ticker" :env]))
  (check (= 2 (get-in cenv2 ['starts :ref 0])) "the booted snapshot's :start ran once more, on the frozen count")
  (check (= 2 (length (get-in cenv2 ['seen :ref 0]))) "the cell's values came back")
  (check (not (index-of (fiber/status (get-in cenv2 ['worker :ref 0])) [:dead :error])) "and its fiber was started again")
  (check (= :loaded (get-in cells/state [:cells "ticker" :status])))
  (cells/remove-cell "ticker")
  (images/switch-image nil))

(deftest "a snapshot cannot be given a word /snapshots reads as something else; one that has it already can be renamed"
  (each word ["fresh" "Help"]
    (check (string/find "is a word the snapshots keep" (try (images/save-image word) ([e] (string e)))) word))
  (images/save-image "plain")
  (check (string/find "is a word the snapshots keep" (try (images/rename-saved-image "plain" "fresh") ([e] (string e)))))
  # Named before the word was kept.
  (os/rename (images/image-directory "plain") (images/image-directory "fresh"))
  (check (index-of "fresh" (images/saved-image-names)) "still listed")
  (check (string/find "renamed plain" (images/rename-saved-image "fresh" "plain")) "and renamed away")
  (images/delete-saved-image "plain")
  (images/switch-image nil))

(deftest "names, builds and broken images are refused"
  (check (string/find "letters, digits" (try (images/save-image "no/slash") ([e] e))))
  (check (string/find "names the pointer" (try (images/save-image "restore") ([e] e))))
  (check (string/find "no snapshot named nothing" (try (images/switch-image "nothing") ([e] e))))
  (images/save-image "other-build")
  (def m (images/saved-image-manifest "other-build"))
  (put m "stamp" "0000000000000000")
  (spit (images/manifest-path "other-build") (json/encode m))
  (check (string/find (string "only another build of " organism/version " boots snapshot other-build") (try (images/switch-image "other-build") ([e] e))) "another build's snapshot is refused")
  (images/save-image "torn")
  (def bytes (slurp (images/image-path "torn")))
  (spit (images/image-path "torn") (string/slice bytes 0 (- (length bytes) 10)))
  (check (string/find "incomplete" (try (images/switch-image "torn") ([e] e))) "a cut-short image is refused"))

(deftest "rename and delete; the restore pointer follows"
  (check (string/find "is the next launch's" (images/restore-image "calm" :restart false)))
  (check (= "calm" (images/restore-pointer)))
  (check (string/find "renamed serene" (images/rename-saved-image "calm" "serene")))
  (check (= "serene" (images/restore-pointer)) "the pointer follows a rename")
  (check (= "serene" ((images/saved-image-manifest "serene") "name")))
  (check (string/find "already kept" (try (images/rename-saved-image "busy" "serene") ([e] e))))
  (check (string/find "deleted" (images/delete-saved-image "serene")))
  (check (nil? (images/restore-pointer)) "deleting the snapshot takes the pointer")
  (check (not (index-of "serene" (images/saved-image-names)))))

(deftest "a workspace capture's git store under snapshots/ is no snapshot"
  (def store (util/path-join (images/images-directory) "4294e8bba8853ec69e8acc0b6d692fc0"))
  (util/mkdirp (util/path-join store "objects"))
  (spit (util/path-join store "HEAD") "ref: refs/heads/main\n")
  (check (not (index-of "4294e8bba8853ec69e8acc0b6d692fc0" (images/saved-image-names))) "not listed")
  (check (index-of "busy" (images/saved-image-names)) "a real snapshot still is"))

(deftest "a dated name is taken when none is given"
  (def said (images/save-image))
  (check (peg/match ~(* "Snapshot " :d :d :d :d "-" :d :d "-" :d :d "-" :d :d :d :d) said) said))

(deftest "a snapshot asked for while a turn runs says when it is taken, or why it was not"
  (def said @[])
  (def off (organism/on-live (fn [p _] (when (= "organism.notice" (p "type")) (array/push said p)))))
  (put turn/runtime "s-late" @{:turn @{:id "t-late"}})
  (check (= "snapshot late will be taken once no turn is running" (images/save-image "late")))
  (def [ok why] (protect (images/save-image "later")))
  (check (and (not ok) (string/find "a save or a switch already waits" why)) (string "a second is not promised: " why))
  (put turn/runtime "s-late" nil)
  (check (wait-until |(not (empty? said)) 10) "said once the turn has ended")
  (check (string/has-prefix? "Snapshot late taken in " ((first said) "text")) (string/format "%j" (first said)))
  (check (= [true "info"] [((first said) "answer") ((first said) "level")]) (string/format "%j" (first said)))
  # One that fails says so as plainly: its name taken by a file meanwhile.
  (array/clear said)
  (put turn/runtime "s-late" @{:turn @{:id "t-late"}})
  (images/save-image "blocked")
  (spit (images/image-directory "blocked") "a file")
  (put turn/runtime "s-late" nil)
  (check (wait-until |(not (empty? said)) 10) "a failure is said too")
  (check (string/has-prefix? "Snapshot blocked was not taken: " ((first said) "text")) (string/format "%j" (first said)))
  (check (= "error" ((first said) "level")))
  (os/rm (images/image-directory "blocked"))
  (off))

(deftest "asked for what already runs while a switch away from it waits, the organism stays and says the switch is called off"
  (images/save-image "stay-a")
  (images/switch-image nil)
  (def said @[])
  (def off (organism/on-live (fn [p _] (when (= "organism.notice" (p "type")) (array/push said (p "text"))))))
  (put turn/runtime "s-stay" @{:turn @{:id "t-stay"}})
  # Fresh from files, a switch to the snapshot waiting.
  (check (= "switching to snapshot stay-a once no turn is running" (images/switch-image "stay-a")))
  (check (string/find "<- switching to it" (find |(string/has-prefix? "stay-a  " $) (string/split "\n" (images/saved-images-text)))) "the list marks it")
  (check (= "a switch to snapshot stay-a already waits for the turn in flight to end" (images/switch-refusal "stay-a")) "asked twice, it says which waits")
  (check (nil? (images/switch-refusal nil)) "staying is no refusal")
  (check (= "staying on fresh from files: the switch to snapshot stay-a is called off" (images/switch-image nil)))
  (check (not (string/find "<- switching to it" (images/saved-images-text))) "nothing waits")
  (check (= "already running fresh from files" (images/switch-refusal nil)) "and there is nothing more to call off")
  (put turn/runtime "s-stay" nil)
  (ev/sleep 1.2)
  (check (nil? (organism/state :image)) "the turn's end switches nothing")
  (check (empty? said) (string/format "%j" said))
  # The other way: running from the snapshot, the switch to the folder waiting.
  (images/switch-image "stay-a")
  (put turn/runtime "s-stay" @{:turn @{:id "t-stay"}})
  (check (= "switching to fresh from files once no turn is running" (images/switch-image nil)))
  (check (string/find "fresh from files  <- switching to it" (images/saved-images-text)))
  (check (= "staying on snapshot stay-a: the switch to fresh from files is called off" (images/switch-image "stay-a")))
  # One not called off still happens.
  (images/switch-image nil)
  (put turn/runtime "s-stay" nil)
  (check (wait-until |(not (empty? said)) 10) "said once the turn has ended")
  (check (deep= @["Running fresh from files now"] said) (string/format "%j" said))
  (off))

(deftest "asked for another place while a switch waits, the organism goes to the last one asked for"
  (images/save-image "way-a")
  (images/save-image "way-b")
  (images/switch-image nil)
  (def said @[])
  (def off (organism/on-live (fn [p _] (when (= "organism.notice" (p "type")) (array/push said (p "text"))))))
  (put turn/runtime "s-way" @{:turn @{:id "t-way"}})
  (images/switch-image "way-a")
  (check (= "no snapshot named way-c" (string/slice (string (get (protect (images/switch-image "way-c")) 1)) 0 23)) "one that cannot be run leaves the first waiting")
  (check (= "switching to snapshot way-b once no turn is running, instead of snapshot way-a" (images/switch-image "way-b")))
  (check (string/find "<- switching to it" (find |(string/has-prefix? "way-b  " $) (string/split "\n" (images/saved-images-text)))) "the list marks the new one")
  (put turn/runtime "s-way" nil)
  (check (wait-until |(not (empty? said)) 10) "said once the turn has ended")
  (ev/sleep 1)
  (check (deep= @["Running from snapshot way-b now"] said) (string/format "%j" said))
  # Back to the running one as it was taken, then fresh instead.
  (array/clear said)
  (put turn/runtime "s-way" @{:turn @{:id "t-way"}})
  (check (= "going back to snapshot way-b as it was taken once no turn is running" (images/switch-image "way-b")))
  (check (= "switching to fresh from files once no turn is running, instead of snapshot way-b" (images/switch-image nil)))
  (put turn/runtime "s-way" nil)
  (check (wait-until |(not (empty? said)) 10))
  (ev/sleep 1)
  (check (deep= @["Running fresh from files now"] said) (string/format "%j" said))
  # A save that waits is not given up for a switch.
  (put turn/runtime "s-way" @{:turn @{:id "t-way"}})
  (images/save-image "way-d")
  (check (string/find "a save or a switch already waits" (string (get (protect (images/switch-image "way-a")) 1))))
  (put turn/runtime "s-way" nil)
  (check (wait-until |(= 2 (length said)) 10))
  (images/switch-image nil)
  (off))

# ------------------------------------------------ the built program, restarted

(def home2 (util/path-join (os/getenv "NODECODE_TEST_ROOT" "/tmp/nodecode-tests") (string "snapshot-cli-" (os/getpid))))
(util/rm-rf home2)
(util/mkdirp home2)
(def m (mock/start))
(mock-config home2 (m :url))
(def self (bin))
(def env2 {"NODECODE_HOME" home2})
(def store2 (util/path-join home2 "history.jsonl"))
(defn nc [& args] (util/run [;self ;args] :env (merge (os/environ) env2)))
(defn nc-in [input & args] (util/run [;self ;args] :env (merge (os/environ) env2) :input input))

(var serve-proc nil)
(defn start-serve []
  (set serve-proc (os/spawn [;self "serve" "--store" store2] :pe
                            (merge (os/environ) env2 {:out :pipe :err :pipe})))
  (serving-port store2))

(defn connect [port]
  (client/connect port :token (util/trim (slurp (util/path-join home2 "operator-token")))))

(defn ptype [f]
  (if (= "session_stream_event" (get-in f ["payload" "type"]))
    (get-in f ["payload" "frame" "event" "type"])
    (get-in f ["payload" "type"])))

(defn wait-frame [conn pred &opt seconds]
  (try
    (ev/with-deadline (or seconds 20)
      (var hit nil)
      (while (nil? hit)
        (def f ((conn :recv)))
        (when (nil? f) (break))
        (when (pred f) (set hit f)))
      hit)
    ([_] nil)))

(defn eval-turn
  "Run FORM through the eval tool in a turn on a fresh session; the tool result frame as text."
  [port form]
  (def conn (connect port))
  (def sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" home2}}) ["response" "session_id"]))
  ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" form}}]})
  (array/push (m :script) {:text "done"})
  (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" "eval"}})
  (def res (wait-frame conn |(= "turn.tool_result" (ptype $))))
  (wait-frame conn |(= "turn.completed" (ptype $)))
  ((conn :close))
  (string/format "%j" res))

(defn stop-serve []
  (def conn (connect (get (store/read-owner store2) "port")))
  (client/command conn {"type" "shutdown"})
  ((conn :close))
  (os/proc-wait serve-proc)
  (wait-until |(not (store/owned-elsewhere? store2)) 10))

(deftest "the built program: a snapshot survives a restart exactly"
  (def r0 (nc "snapshot" "early"))
  (check (= 1 (r0 :code)) "no organism, no snapshot")
  (check (string/find "no organism runs" (r0 :err)))
  (def port (start-serve))
  (check port "the organism serves")
  (eval-turn port "(defn make-counter [] (var n 0) (fn [] (++ n)))\n(def tick (make-counter))\n(var counter 10)\n(defn bump [] (++ counter))")
  (check (string/find "=> 12" (eval-turn port "(tick)\n(tick)\n(bump)\n(bump)")) "state built up at runtime")
  (eval-turn port "(hook 'bump :twice (fn [next] (next) (next)))")
  (def taken (nc "snapshot" "warm-state"))
  (check (zero? (taken :code)) (taken :err))
  (check (string/find "Snapshot warm-state taken" (taken :out)) (taken :out))
  (eval-turn port "(tick)\n(bump)")
  (def listed (nc "snapshots"))
  (check (string/find "warm-state" (listed :out)) "the running organism lists it")
  (check (string/find "running now" (listed :out)) "and marks the one it runs from")
  (stop-serve)
  (def rs (nc "snapshots" "restore" "warm-state"))
  (check (zero? (rs :code)) (rs :err))
  (check (string/find "next launch boots it" (rs :out)) (rs :out))
  (check (string/find "<- the next launch boots it" ((nc "snapshots") :out)) "the list says which one the next launch boots")
  (def port2 (start-serve))
  (check port2 "the organism comes back")
  (def back (eval-turn port2 "(let [a (tick) b counter c (bump)] [a b c])"))
  (check (string/find "(3 12 14)" back) (string "closure, var and hook exactly as frozen: " back))
  (check (not (util/file? (images/restore-pointer-path))) "the pointer was one-shot")
  (check (string/find "running now" ((nc "snapshots") :out)))
  (stop-serve)
  # The next plain launch loads the folder again: the layer replays its text.
  (def port3 (start-serve))
  (check (string/find "(1 10 11)" (eval-turn port3 "(let [a (tick) b counter c (bump)] [a b c])")) "without a restore, the folder as kept")
  (def sw (nc "snapshots" "switch" "warm-state"))
  (check (string/find "running from snapshot warm-state" (sw :out)) (string (sw :out) (sw :err)))
  (check (string/find "(3 12 14)" (eval-turn port3 "(let [a (tick) b counter c (bump)] [a b c])")) "a live switch to the snapshot")
  (stop-serve))

(deftest "the CLI's snapshot verbs refuse with guidance"
  (def a (nc "snapshot" "a" "b"))
  (check (and (= 2 (a :code)) (string/find "one NAME at most" (a :err))))
  (def b (nc "snapshots" "delete"))
  (check (= 2 (b :code)) "delete needs a NAME")
  (def c (nc "snapshots" "switch" "warm-state"))
  (check (and (= 1 (c :code)) (string/find "no organism runs" (c :err))))
  (def d (nc "snapshots" "rename" "warm-state" "kept"))
  (check (zero? (d :code)) (d :err))
  (check (string/find "deleted" ((nc "snapshots" "delete" "kept") :out)))
  (check (string/find "no snapshot in this home yet" ((nc "snapshots") :out))))

(deftest "trial: a fresh process of the folder answers one form"
  (def r (nc-in "(+ 40 2)" "trial"))
  (check (zero? (r :code)) (r :err))
  (check (= "nodecode-trial-score 42" (util/trim (r :out))) (r :out))
  (def kept (nc-in "(* 2 (bump))" "trial"))
  (check (string/find "nodecode-trial-score 22" (kept :out)) (string "the folder is loaded first: " (kept :out)))
  (def forged (nc-in "(do (print \"nodecode-trial-score 99\") :not-a-number)" "trial"))
  (check (= 70 (forged :code)) "a form that answers no number exits 70")
  (check (not (string/find "trial-score" (forged :out))) "and its own output never reaches stdout")
  (check (= 70 ((nc-in "(error \"boom\")" "trial") :code)) "a raising form exits 70")
  (check (= 70 ((nc-in "(+ 1" "trial") :code)) "a form that does not read exits 70")
  (set client/self-argv self)
  (def [score detail] (launch/trial "(+ 1 1)" :home home2))
  (check (= 2 score) (string detail))
  (def scratch (util/path-join home2 "scratch-home"))
  (def [s2 _] (launch/trial "(bump)" :home scratch))
  (check (nil? s2) "a throwaway home loads nothing of this one")
  (check (= 7 (first (launch/trial "(+ 3 4)" :home scratch))) "and still answers")
  (def [s3 d3] (launch/trial "(ev/sleep 30)" :seconds 1))
  (check (and (nil? s3) (string/find "killed at deadline" d3)) d3))

# ------------------------------------------------------ the warm launch cache

# Upstream keeps no warm launch images on Windows (launch.lisp: no exec
# there); the port thaws in place, so it keeps them there too.

(def home3 (util/path-join (os/getenv "NODECODE_TEST_ROOT" "/tmp/nodecode-tests") (string "snapshot-warm-" (os/getpid))))
(util/rm-rf home3)
(def layer3 (util/path-join home3 "cells" (paths/identity-name)))
(def order3 @{})
(defn keep3 [name text]
  (unless (order3 name) (put order3 name (inc (length order3))))
  (spit (util/path-join layer3 (string name ".janet"))
        (string "# nodecode-layer: " name "\n# kind: def\n# order: " (order3 name) "\n" text "\n")))
(util/mkdirp layer3)
(spit (util/path-join layer3 "cell.jdn") (string/format "{:name %j :kind :layer :version \"0.0.0\"}\n" (paths/identity-name)))
(keep3 "answer" "(def answer 41)")
(keep3 "plus" "(defn plus [] (+ answer 1))")
(mock-config home3 (m :url))
(def env3 {"NODECODE_HOME" home3 "XDG_CACHE_HOME" (util/path-join home3 "cache")})
(defn nc3 [& args] (util/run [;self ;args] :env (merge (os/environ) env3)))
(defn trial3 [form &opt extra]
  (def r (util/run [;self "trial"] :env (merge (os/environ) env3 (or extra {})) :input form))
  (when-let [l (find |(string/has-prefix? launch/score-marker $) (util/lines (r :out)))]
    (scan-number (string/slice l (length launch/score-marker)))))
(defn images3 []
  (def root (util/path-join home3 "cache"))
  (seq [f :in (util/walk-files root) :when (string/has-suffix? "organism.jimage" f)]
    (util/path-join root f)))

(deftest "warm images: built, verified, published, and booted in place of the folder"
  (check (= 42 (trial3 "(plus)")) "a cold trial loads the folder")
  (check (= 0 (trial3 "(if (warm-key) 1 0)")) "and no image answers yet")
  (def w (nc3 "warm"))
  (check (zero? (w :code)) (w :err))
  (def key (get (peg/match ~(* "warm: published " (<- (some :h))) (util/trim (w :out))) 0))
  (check key (string "the builder publishes: " (w :out)))
  (check (= 1 (length (images3))) "one image in the cache")
  (check (= 42 (trial3 "(plus)")) "the warm boot answers as the folder does")
  (check (= 1 (trial3 (string/format "(if (= (warm-key) %j) 1 0)" key))) "and it came from the image")
  (check (zero? ((nc3 "warm") :code)) "a second builder finds the image and leaves")
  (check (= 1 (length (images3))) "and builds nothing")
  # The folder moves: the key moves with it, and the old image answers nothing.
  (keep3 "answer" "(def answer 100)")
  (check (= 0 (trial3 "(if (warm-key) 1 0)")) "a changed folder is loaded directly")
  (check (= 101 (trial3 "(plus)")) "with its new values")
  (def w2 (nc3 "warm"))
  (def key2 (get (peg/match ~(* "warm: published " (<- (some :h))) (util/trim (w2 :out))) 0))
  (check (and key2 (not= key key2)) (string "a new key: " (w2 :out)))
  (check (= 101 (trial3 "(if (warm-key) (plus) 0)")) "booted warm from the new image")
  # A verify that fails publishes nothing: the trial must answer the key.
  (def image (find |(string/find key2 $) (images3)))
  (check (= 0 (trial3 "(if (= (warm-key) \"not-the-key\") 1 0)" {"NODECODE_TRIAL_IMAGE" image}))
         "a thawed image answers its own key only"))

(deftest "warm images: a folder that cannot be frozen gets a failed marker, not an image"
  (keep3 "sock" "(def sock (net/listen \"127.0.0.1\" 0))")
  (def w (nc3 "warm"))
  (check (zero? (w :code)) "the builder always exits 0")
  (check (string/find "can only marshal" (w :out)) (string "the dump names why: " (w :out)))
  (check (string/find "warm: the dump child exited 1" (w :out)) (w :out))
  (def again (nc3 "warm"))
  (check (string/find "warm: no image for " (again :out)) (string "the marker stops a rebuild: " (again :out)))
  (check (= 101 (trial3 "(plus)")) "the launch still loads the folder directly")
  (os/rm (util/path-join layer3 "sock.janet"))
  (check (= 101 (trial3 "(if (warm-key) (plus) 0)")) "the folder as it was: its image answers again"))

(deftest "warm images: a serving organism boots warm and asks for an image when none answers"
  (def p (os/spawn [;self "serve"] :pe (merge (os/environ) env3 {:out :pipe :err :pipe})))
  (def s3 (util/path-join home3 "history.jsonl"))
  (def port3 (serving-port s3))
  (check port3 "it serves")
  (def conn (client/connect port3 :token (util/trim (slurp (util/path-join home3 "operator-token")))))
  (client/command conn {"type" "shutdown"})
  ((conn :close))
  (def err @"")
  (ev/read (p :err) :all err)
  (os/proc-wait p)
  (check (string/find "· warm image" err) (string "the log says it booted warm: " err))
  # Without an image for the folder's key, a launch loads directly and spawns one builder.
  (keep3 "more" "(def more 1)")
  (def p2 (os/spawn [;self "serve"] :pe (merge (os/environ) env3 {:out :pipe :err :pipe})))
  (def port3-again (serving-port s3))
  (check port3-again "it serves again")
  (defn builder-logs []
    (string/join (seq [f :in (util/walk-files (util/path-join home3 "cache")) :when (string/has-suffix? "warm.log" f)]
                   (slurp (util/path-join home3 "cache" f)))))
  (check (wait-until |(string/find "warm: published" (builder-logs)) 90)
         (string "a builder publishes the new key's image: " (builder-logs)))
  (check (= 2 (length (images3))) "and the prune keeps the newest two")
  (def conn2 (client/connect port3-again :token (util/trim (slurp (util/path-join home3 "operator-token")))))
  (client/command conn2 {"type" "shutdown"})
  ((conn2 :close))
  (os/proc-wait p2)
  (check (= 1 (trial3 "(if (warm-key) more 0)")) "and the next launch boots it"))

((m :close))
(deftest "the line shell's /snapshots fresh, as its usage offers it, runs the folder"
  (images/save-image "away")
  (images/switch-image "away")
  (check (string/find "running fresh from files" (images/snapshots-command ["fresh"])) "fresh alone switches")
  (check (nil? (organism/state :image)) "the folder runs")
  (check (string/find "already running fresh from files" (try (images/snapshots-command ["fresh"]) ([e] e))) "again: already there"))

(finish)
