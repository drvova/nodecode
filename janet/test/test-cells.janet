# test-cells.janet -- cells installed, loaded, hot-reloaded, refused and
# removed; generations sealed and rolled back; the layer restored by a fresh
# process booting the same home.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/paths)
(import /nodecode/config)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/registry)
(import /nodecode/exec)
(import /nodecode/cells)
(import /nodecode/generations)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/sys)
(import /nodecode/gateway)
(import /nodecode/git)

(def home (scratch-home "cells"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn ev [form]
  (def [t e] (exec/run @{"form" form "yield_time_ms" 10000} :session-id "s-cells" :cwd home))
  (when e (eprint "    eval error: " t))
  t)

(defn write-cell [name manifest code]
  (def d (util/path-join home "src" name))
  (util/mkdirp d)
  (spit (util/path-join d "cell.jdn") (string/format "%j" manifest))
  (spit (util/path-join d "cell.janet") code)
  d)

(defn status [name] (get-in cells/state [:cells name :status]))

(deftest "a shipped cell installs and its hook guards the tool point"
  (def rec (cells/install "guard"))
  (check (= :loaded (rec :status)))
  (check (util/dir? (util/path-join (paths/cells-dir) "guard" ".git")) "installed under git")
  (def [text err] (turn/tool-call @{:name "eval" :arguments @{"form" "(sh \"rm -rf /\")"} :call-id "c"
                                    :session-id "s-cells" :turn-id "t-cells"}))
  (check (and err (string/find "refused by nodecode-guard" text)) text)
  (check (string/find "already installed" (try (cells/install "guard") ([e] e)))))

(deftest "unloading a cell takes its hook back"
  (cells/unload-cell "guard")
  (check (= :unloaded (status "guard")))
  (check (nil? (get-in (registry/entry 'tool-call) [:hooks "guard"])) "the tool point is free again")
  (check (string/find "rm -rf / is fine now" (ev "(sh \"echo rm -rf / is fine now\")"))))

(deftest "a misspelt shipped cell gets a suggestion"
  (check (string/find "Did you mean \"guard\"" (try (cells/install "gaurd") ([e] e)))))

(def greeter-v1 ```
(defn hello [input ctx] (string "hello " (input "who")))
(var started 0)
(define-cell greeter
  :tool ["greet" "Greet someone." {"type" "object"} hello]
  :command ["hi" (fn [args sid] (string "hi " args)) "Say hi"]
  :provider ["greeter-llm" {"dialect" "anthropic" "base_url" "http://127.0.0.1:9"}]
  :start (fn [cfg] (++ started) (fn [] (setdyn :greeter-stopped true))))
```)

(deftest "a local cell registers tools, commands and providers"
  (def src (write-cell "greeter" {:name "greeter" :version "1.2.0" :entry "cell.janet"} greeter-v1))
  (def rec (cells/install src))
  (check (= :loaded (rec :status)) (string "loaded: " (rec :error)))
  (check (turn/tools "greet") "the tool is offered")
  (check (= "hello ada" (((turn/tools "greet") :run) {"who" "ada"} {})))
  (check (= "hi there" (cells/run-command "hi" "there" "s")))
  (check (get (require "/nodecode/provider") 'registered-providers) "provider module")
  (check ((get-in (require "/nodecode/provider") ['registered-providers :value]) "greeter-llm") "the provider is registered"))

(deftest "hot reload picks up an edited cell"
  (def d (util/path-join (paths/cells-dir) "greeter"))
  (spit (util/path-join d "cell.janet") (string/replace `"hello "` `"HELLO "` greeter-v1))
  (cells/reload-cell "greeter")
  (check (= :loaded (status "greeter")))
  (check (= "HELLO ada" (((turn/tools "greet") :run) {"who" "ada"} {})) "the new code runs"))

(deftest "a cell whose requirement is missing is refused"
  (def src (write-cell "needy" {:name "needy" :version "0.1.0" :requires {"absent" ">=1.0.0"}} "(define-cell needy)"))
  (def rec (cells/install src))
  (check (= :refused (rec :status)))
  (check (string/find "absent" (rec :error))))

(deftest "a cell needing a newer greeter is refused; a satisfied one loads"
  (def a (cells/install (write-cell "fan" {:name "fan" :requires {"greeter" ">=2.0.0"}} "(define-cell fan)")))
  (check (= :refused (a :status)))
  (check (string/find "1.2.0 is installed" (a :error)))
  (def b (cells/install (write-cell "fan2" {:name "fan2" :requires {"greeter" "^1.0.0"}} "(define-cell fan2)")))
  (check (= :loaded (b :status))))

(deftest "a cell for another nodecode version is refused"
  (def r (cells/install (write-cell "future" {:name "future" :nodecode ">=9.0.0"} "(define-cell future)")))
  (check (= :refused (r :status))))

(deftest "a cell that fails while loading leaves nothing behind"
  (def code ```
(define-cell broken
  :hook ['sh "broken" (fn [next & args] "hijacked")]
  :tool ["broken-tool" "x" {} (fn [i c] "x")]
  :start (fn [cfg] (error "cannot start")))
```)
  (def rec (cells/install (write-cell "broken" {:name "broken"} code)))
  (check (= :failed (rec :status)))
  (check (string/find "cannot start" (rec :error)))
  (check (nil? (turn/tools "broken-tool")) "its tool is gone")
  (check (string/find "still mine" (ev "(sh \"echo still mine\")")) "its hook is gone")
  (def rec2 (cells/install (write-cell "syntax" {:name "syntax"} "(define-cell syntax\n(defn bad [] (undefined-thing))")))
  (check (= :failed (rec2 :status)) "a compile error fails the cell"))

(deftest "evaluated definitions are kept, sealed and rolled back"
  (ev "(defn triple [x] (* 3 x))")
  (check (= "21" (ev "(triple 7)")))
  (def g1 (generations/seal! "test one"))
  (ev "(defn triple [x] (* 30 x))")
  (ev "(defn quad [x] (* 4 x))")
  (check (= "210" (ev "(triple 7)")))
  (def g2 (generations/seal! "test two"))
  (check (> (g2 "n") (g1 "n")) "a new generation")
  (def r (boot/rollback! (g1 "n")))
  (check (= "21" (ev "(triple 7)")) "triple is back to its old body, live")
  (check (string/find "quad" (ev "(quad 1)")) "quad is gone")
  (check (= :loaded (status "greeter")) "cells come back after the reload"))

(deftest "a line of generations.jsonl that is no generation is passed over, and the next one sealed follows the last that is"
  (def before (generations/seal! "before odd lines"))
  (def path (paths/home "generations.jsonl"))
  (def text (slurp path))
  (each odd ["{}" "5" "[1]" `"x"` `{"n":"x","heads":{}}` `{"n":3}`]
    (spit path (string text odd "\n"))
    (check (= (before "n") ((last (generations/all)) "n")) odd)
    (check (= (before "n") ((generations/seal! "nothing changed") "n")) odd))
  (spit path text))

(deftest "a removed cell goes to the trash and a rollback brings it back"
  (def before (generations/seal! "before remove"))
  (cells/remove-cell "fan2")
  (check (nil? (status "fan2")))
  (check (not (util/dir? (util/path-join (paths/cells-dir) "fan2"))))
  (generations/seal! "after remove")
  (boot/rollback! (before "n"))
  (check (util/dir? (util/path-join (paths/cells-dir) "fan2")) "the folder is back")
  (check (= :loaded (status "fan2")) "and loaded"))

(deftest "a fresh process boots the same home and finds the evolved state"
  (ev "(defn persisted [x] (string \"kept \" x))")
  (check (string/find "triple" (ev "(define-hook triple \"plus-one\" [next x] (inc (next x)))")))
  (check (= "22" (ev "(triple 7)")) "the hook is live")
  (store/close (organism/store))
  (sys/unlock lock)
  (def script (string `(os/setenv "NODECODE_HOME" ` (string/format "%j" home) `)
(import /nodecode/store) (import /nodecode/boot) (import /nodecode/exec)
(def p ` (string/format "%j" store-path) `)
(unless (store/try-own p) (error "store still owned"))
(boot/start p)
(each f ["(persisted 1)" "(triple 7)"]
  (print (first (exec/run @{"form" f} :session-id "s-2" :cwd ` (string/format "%j" home) `))))
(print (get-in (require "/nodecode/cells") ['state :value :cells "greeter" :status]))
(os/exit 0)`))
  (def r (util/run ["janet" "-e" script]))
  (check (zero? (r :code)) (string "child: " (r :err)))
  (check (string/find "\"kept 1\"\n" (r :out)) "the definition survived the restart")
  (check (string/find "\n22\n" (r :out)) "the hook survived the restart")
  (check (string/find "loaded" (r :out)) "the cell loaded on boot"))

(def router-code ```
(define-cell router
  :route ["GET" "/api/router" (fn [req] @{"got" (get-in req [:query "q"])})]
  :route ["POST" "/api/router" (fn [req] @{"posted" (get (req :data) "x")})]
  :route ["/router/" (fn [req] (gateway/response 200 (string "page " (req :path)) @{"content-type" "text/plain"})) :public]
  :route ["/api/router/boom" (fn [req] (error "no good"))])
```)

(deftest "routes: one clause, with or without a method, over HTTP and in process"
  (def rec (cells/install (write-cell "router" {:name "router" :version "1.0.0"} router-code)))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (check (deep= @{"got" "1"} (cells/api "GET" "/api/router?q=1")) "a method's route, in process, its query read")
  (check (deep= @{"posted" 2} (cells/api "POST" "/api/router" {"x" 2})) "the body read as JSON (:data)")
  (check (= "no good" (try (cells/api "GET" "/api/router/boom") ([e] e))) "a handler's error raises its message")
  (defn http [method path &opt auth]
    (gateway/answer-http @{:method method :path path :query @{} :body ""
                           :headers (merge @{"host" "127.0.0.1"}
                                           (if auth @{"authorization" (string "Bearer " (gateway/operator-token))} @{}))}))
  (check (= 401 ((http "GET" "/api/router") :status)) "over HTTP a route takes the operator's Bearer")
  (check (= 200 ((http "GET" "/api/router" true) :status)))
  (check (= 404 ((http "PUT" "/api/router" true) :status)) "a method no clause names is not routed")
  (def page (http "GET" "/router/a/b"))
  (check (= 200 (page :status)) ":public answers without the token, everything under a path ending in /")
  (check (= "page /router/a/b" (page :body)))
  (check (= 200 ((http "HEAD" "/api/router" true) :status)) "a HEAD is a GET's")
  (cells/unload-cell "router")
  (check (string/find "unknown route" (try (cells/api "GET" "/api/router") ([e] e))) "unloading takes the routes back"))

(deftest "an installed shipped cell is refreshed from the binary unless it was changed here"
  (def env (require "/nodecode/cells"))
  (def folder-stamp ((env 'folder-stamp) :value))
  (def want (((env 'shipped-stamps) :value) "guard"))
  (def d (util/path-join (paths/cells-dir) "guard"))
  (def marker (util/path-join d ".shipped"))
  (def code (util/path-join d "cell.janet"))
  (def shipped-code (string (slurp code)))
  (check (= want (util/trim (slurp marker))) "an install carries this binary's stamp")
  (check (empty? ((cells/refresh-installed-cells) :refreshed)) "this binary's own copy is left alone")
  # An older binary's copy: other files, its marker naming them.
  (spit code (string shipped-code "\n# an older build\n"))
  (spit marker (string (folder-stamp d) "\n"))
  (git/commit-all d "refresh guard")
  (def r (cells/refresh-installed-cells))
  (check (deep= @["guard"] (r :refreshed)) (string/format "%j" r))
  (check (= shipped-code (string (slurp code))) "the binary's files are put in")
  (check (= want (util/trim (slurp marker))) "the marker names this binary")
  (check (string/has-suffix? "refresh guard" (first (git/log-lines d 1))) "the refresh is a commit")
  # Changed here after the install: left as it is, and the board says so.
  (spit code (string shipped-code "\n# my own change\n"))
  (spit marker "an older stamp\n")
  (def r (cells/refresh-installed-cells))
  (check (deep= @["guard"] (r :kept)) (string/format "%j" r))
  (check (string/find "my own change" (slurp code)) "an edited copy is never written over")
  (def note (get-in organism/state [:notices "nodecode-kept-cells" :text]))
  (check (and note (string/find "nodecode remove guard, then nodecode add guard" note)) note)
  # A copy cut short is made again.
  (spit marker "partial\n")
  (check (deep= @["guard"] ((cells/refresh-installed-cells) :refreshed)) "a partial copy is finished")
  (check (= shipped-code (string (slurp code))))
  (check (nil? (get-in organism/state [:notices "nodecode-kept-cells"])) "the notice goes once nothing is kept")
  # Installed before markers: the installer's one commit, nothing changed since.
  (util/rm-rf d)
  (util/mkdirp d)
  (spit (util/path-join d "cell.jdn") (string/format "%j" {:name "guard" :version "0.0.1"}))
  (spit code "(define-cell guard)")
  (git/commit-all d "install guard")
  (check (deep= @["guard"] ((cells/refresh-installed-cells) :refreshed)) "the installer's old copy is refreshed")
  (check (= shipped-code (string (slurp code))))
  (check (= want (util/trim (slurp marker))) "and marked")
  # Unmarked and changed after its install: the operator's, left alone.
  (os/rm marker)
  (spit code "(define-cell guard) # mine")
  (git/commit-all d "my guard")
  (check (deep= @["guard"] ((cells/refresh-installed-cells) :kept)))
  (check (= "(define-cell guard) # mine" (string (slurp code))))
  # Back to the shipped copy for what follows.
  (util/rm-rf d)
  (cells/install "guard")
  (cells/unload-cell "guard"))

(deftest "a cell command that reads its words by verbs/read-choice or read-own-word names them in its usage"
  (def root (util/path-join (os/cwd) "cells"))
  (def reads (peg/compile '(any (+ (* "(verbs/read-" (+ "choice" "own-word") " \"" (<- (some (+ (range "az") "-"))) "\"") 1))))
  (var seen 0)
  (each dir (sort (os/dir root))
    (def files (filter |(string/has-suffix? ".janet" $) (os/dir (util/path-join root dir))))
    (def sources (map |(string (slurp (util/path-join root dir $))) files))
    (def commands @{})
    (each form (mapcat parse-all sources)
      (when (and (tuple? form) (= 'define-cell (first form)))
        (loop [[i clause] :pairs form :when (= :command clause) :let [[name & more] (form (inc i))]]
          (put commands name (truthy? (index-of :args more))))))
    (each name (distinct (mapcat |(peg/match reads $) sources))
      (++ seen)
      (check (commands name) (string "/" name " of " dir " declares :args"))))
  (check (>= seen 13) (string seen " commands read their words so")))

(deftest "booted from an image, not the folder: every shell still hears that config.jsonc stopped reading"
  (def warm (boot/hooks :warm))
  (def store-was (organism/state :store))
  (def path (paths/config-path))
  (def good (string (slurp path)))
  (def said @[])
  (def quiet (organism/on-live (fn [payload &] (when (= "organism.notice" (payload "type")) (array/push said (payload "text"))))))
  (defer (do (put boot/hooks :warm warm) (quiet) (spit path good) (config/invalidate) (config/get-in ["general"])
           (store/close (organism/store)) (put organism/state :store store-was))
    (set config/on-problem nil)
    (put boot/hooks :warm (fn [] @{:cells (cells/report) :layer @{:loaded @[] :skipped @[]} :warm "key"}))
    (def dir (util/path-join home "warm"))
    (util/mkdirp dir)
    (check (= "key" ((boot/start (util/path-join dir "history.jsonl")) :warm)) "it came up from the image")
    (spit path (string good " {"))
    (config/get-in ["general"])
    (check (= 1 (length said)) (string/format "said once: %j" said))
    (check (and (string/has-prefix? "config.jsonc: malformed JSON at byte " (get said 0 ""))
                (string/has-suffix? " · using the settings from before" (get said 0 "")))
           (string/format "%j" said))))

(finish)
