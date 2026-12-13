# test-eval-verbs.janet -- the eval verbs WP5 brought over: patch, the
# running turn as a value, models, select-model and select-effort through
# the config writer, soul-md, watched snippets and multi-line text shown
# raw.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/evolve)
(import /nodecode/exec)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/checkpoint)
(import /test/mock)

(def home (scratch-home "eval-verbs"))
(def catalog-file (util/path-join home "models-api.json"))
(spit catalog-file (json/encode {"mock" {"id" "mock" "models" {"m1" {"id" "m1" "modalities" {"input" ["text"]}}
                                                               "m2" {"id" "m2" "reasoning" true "limit" {"context" 200000} "modalities" {"input" ["text" "image"]}}}}}))
(os/setenv "NODECODE_MODELS_CATALOG" catalog-file)
(def m (mock/start))
(mock-config home (m :url) "anthropic"
             {"providers" {"mock" {"sdk" "anthropic" "base_url" (m :url) "api_key" "k"
                                   "models" [{"id" "m1"} {"id" "m2"}]}}})
(spit (util/path-join home "config.jsonc")
      (string "// my settings\n" (slurp (util/path-join home "config.jsonc"))))
(config/invalidate)
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(def sid (turn/new-session :cwd home))

(defn ev [form &opt session]
  (exec/run @{"form" form "yield_time_ms" 5000} :session-id (or session sid) :cwd home))

(defn config-text [] (string (slurp (util/path-join home "config.jsonc"))))

(deftest "multi-line text is shown raw under a count"
  (def [t e] (ev `(string "one\ntwo\nthree")`))
  (check (not e))
  (check (string/find "[text: 3 lines, 13 characters]\none\ntwo\nthree" t) t)
  (def [t2] (ev `"just one line"`))
  (check (= `"just one line"` t2) "one line stays a value"))

(deftest "patch rewrites one subform of a kept definition"
  (ev "(defn patched-fn [x] (+ x 1))")
  (def [t e] (ev "(patch patched-fn (+ x 1) (+ x 2))"))
  (check (not e) t)
  (check (string/find "[patched patched-fn]" t) t)
  (def [t2] (ev "(patched-fn 1)"))
  (check (= "3" t2))
  (check (string/find "(+ x 2)" (evolve/definition-text 'patched-fn)) "the kept text is the patched one")
  (def [t3 e3] (ev "(patch patched-fn (* x 9) (* x 2))"))
  (check (and e3 (string/find "is not a subform of patched-fn's kept definition" t3)) t3)
  (def [t4 e4] (ev "(patch never-defined-fn 1 2)"))
  (check (and e4 (string/find "no kept definition to patch" t4)) t4))

(deftest "soul-md names the soul file"
  (def [t] (ev "(soul-md)"))
  (check (string/find (describe (util/path-join home "SOUL.md")) t) t))

(deftest "models lists the configured lanes and their ids"
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" (util/path-join home "provider-models.json"))
  (array/clear (m :script))
  (def [t] (ev "(models)"))
  (check (string/find `("mock" 2)` t) t)
  (check (provider/provider-models-entry "mock") "a stale listing was fetched first")
  (check (some |(string/find "/models" ($ :path)) (m :requests)) "the listing was asked of the provider")
  (def [t2] (ev `(models "mock")`))
  (check (string/find "mock: its listing failed" t2) (string "a failed listing says so: " t2))
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" "")
  (check (string/find `"m1"` t2) t2)
  (def [t3 e3] (ev `(models "nope")`))
  (check (and e3 (string/find "no provider \"nope\" is configured (configured: " t3)) t3))

(deftest "select-model pins the session and writes the default, comments kept"
  (def [t e] (ev `(select-model "m2")`))
  (check (not e) t)
  (check (string/find "pinned to mock/m2" t) t)
  (def text (config-text))
  (check (string/has-prefix? "// my settings\n" text) "the comment stands")
  (check (= "m2" (config/get-in ["general" "default_model" "model"])) text)
  (def [t2 e2] (ev `(select-model "m9")`))
  (check (and e2 (string/find "mock does not offer m9; it offers: m1, m2" t2)) t2)
  (def [t3 e3] (ev `(select-model "m1" :provider "ghost")`))
  (check (and e3 (string/find "no provider named ghost" t3)) t3)
  (def [t4] (ev `(select-model nil)`))
  (check (string/find "takes the default again" t4) t4)
  (def [t5 e5] (ev `(select-model "m1" :session-id "s-none")`))
  (check (and e5 (string/find "no session" t5)) t5))

(deftest "todos replaces the session's list as a fact, checked and capped"
  (def [t e] (ev `(todos [{:text "read" :status :done} {:text "fix" :status :in-progress} "test"])`))
  (check (not e) t)
  (def facts (filter |(= "session.todos" ($ "type")) (store/session-events (organism/store) sid)))
  (check (= 1 (length facts)) "one session.todos fact")
  (check (deep= @[@{"text" "read" "status" "done"} @{"text" "fix" "status" "in_progress"} @{"text" "test" "status" "pending"}]
                (get-in (last facts) ["payload" "items"]))
         "the items as kept, a bare string pending")
  (def [t2] (ev `(length (todos))`))
  (check (= "3" t2) (string "(todos) reads it back: " t2))
  (def [tc ec] (ev `(map |($ "status") (todos [{:text "a" :status :completed} {:text "b" :status "completed"} {:text "c" :status "in_progress"}]))`))
  (check (and (not ec) (= `@["done" "done" "in_progress"]` tc)) (string "completed is done: " tc))
  (def [t3 e3] (ev `(todos [{:text "x" :status :later}])`))
  (check (and e3 (string/find ":status is :pending, :in-progress or :done" t3)) t3)
  (def [t4 e4] (ev `(todos [{:status :done}])`))
  (check (and e4 (string/find "a todo is a string or" t4)) t4)
  (def [t5 e5] (ev `(todos (seq [i :range [0 31]] "x"))`))
  (check (and e5 (string/find "at most 30 items" t5)) t5)
  (def [t6 e6] (ev `(todos [(string/repeat "x" 201)])`))
  (check (and e6 (string/find "at most 200 bytes" t6)) t6)
  (def [t7 e7] (ev `(todos "x")`))
  (check (and e7 (string/find "takes a list" t7)) t7)
  (check (= 2 (length (filter |(= "session.todos" ($ "type")) (store/session-events (organism/store) sid))))
         "a refused list writes nothing")
  (def [_ e8] (ev `(todos [])`))
  (check (not e8))
  (check (empty? (get-in (last (store/session-events (organism/store) sid)) ["payload" "items"])) "(todos []) clears"))

(deftest "todos reads back only a list its head's chain still carries"
  (def sid2 (turn/new-session :cwd home))
  (def st (organism/store))
  (store/append st sid2 "turn.started" @{} :turn-id "t-todo")
  (store/append st sid2 "session.todos" @{"items" @[@{"text" "plan" "status" "pending"}]} :turn-id "t-todo")
  (def [t] (ev `(length (todos))` sid2))
  (check (= "1" t) (string "the turn's list: " t))
  (checkpoint/move-head st sid2 nil :reason "undo")
  (def [t2] (ev `(length (todos))` sid2))
  (check (= "0" t2) (string "the turn undone, its list with it: " t2)))

(deftest "select-effort climbs the ladder or refuses"
  (def [t e] (ev `(select-effort "high")`))
  (check (not e) t)
  (check (string/find "-> high" t) t)
  (check (= "high" (config/get-in ["general" "default_model" "effort"])))
  (def [t2 e2] (ev `(select-effort "ludicrous")`))
  (check e2 t2)
  (def [t3] (ev `(select-effort nil)`))
  (check (string/find "-> provider default" t3) t3)
  (check (nil? (config/get-in ["general" "default_model" "effort"])) "the effort member is removed")
  (check (string/has-prefix? "// my settings\n" (config-text))))

(deftest "turn is nil outside a turn and the running turn inside one"
  (def [t] (ev "(turn)"))
  (check (= "nil" t) t)
  (array/clear (m :script))
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(let [t (turn)] [(t :session-id) (t :rounds) (number? (t :seconds)) :ctx (t :context-tokens) :win (t :context-window) :cached (t :cached-input-tokens) :quiet (number? (t :quiet-seconds))])"}}]})
  (array/push (m :script) {:text "done"})
  (def r (turn/submit sid (turn/content-of "go")))
  (turn/await-turn sid (r :turn_id) 20)
  (def res (find |(= "turn.tool_result" ($ "type")) (store/session-events (organism/store) sid)))
  (def said (get-in res ["payload" "result"]))
  (check (string/find sid (string said)) (string said))
  (check (string/find "true" (string said)))
  (check (string/find ":ctx 100" (string said)) "the prompt the round placed in the window: input and cache reads")
  (check (string/find ":win " (string said)))
  (check (string/find ":win 200000" (string said)) (string "the window it ran under: " said))
  (check (string/find ":cached 0" (string said)))
  (check (string/find ":quiet true" (string said))))

(deftest "a watched snippet is shown again when its value changes"
  (def w "s-watch")
  (turn/new-session :id w :cwd home)
  (ev "(def watched-items @[1 2 3])" w)
  (def [t] (ev "(length watched-items)" w))
  (check (string/find "[watching: shown again when its value changes]" t) t)
  (def [t2] (ev "(array/push watched-items 4)" w))
  (check (string/find "[watched (length watched-items): 3 -> 4]" t2) t2)
  (def [t3] (ev "(+ 1 1)" w))
  (check (not (string/find "[watched (length" t3)) "nothing changed, nothing said"))

(deftest "look refuses a model models.dev says reads text only"
  (def pic (util/path-join (os/cwd) "test/fixtures/clear.gif"))
  (def text-only (turn/new-session :cwd home :target {"provider" "mock" "model" "m1"}))
  (def [t e] (ev (string/format "(look %j)" pic) text-only))
  (check (and e (string/find "m1 reads text only, by models.dev; (select-model ...) one whose input includes image, then look again" t)) t)
  (def seeing (turn/new-session :cwd home :target {"provider" "mock" "model" "m2"}))
  (def [t2 e2] (ev (string/format "(look %j)" pic) seeing))
  (check (and (not e2) (string/find "[image: " t2)) t2)
  (def unknown (turn/new-session :cwd home :target {"provider" "mock" "model" "m-unlisted"}))
  (def [t3 e3] (ev (string/format "(look %j)" pic) unknown))
  (check (not e3) (string "a model the catalog does not know is tried: " t3)))

(finish)
