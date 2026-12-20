# test-tui-lanes.janet -- composer lanes: a cell's :lane clause registers
# a lane, /api/gateway/lanes lists it and answers its rows, the shell's
# sigil table (sigils.json moves a lane, a taken sigil leaves the later
# lane closed), lane suggestions filter and complete, tokens paint
# recognised or unresolved, and start_turn carries the open table.  Ports
# upstream test/gateway/lanes-test.lisp, test/tui/composer-lanes-test.lisp
# and composer-sigils-test.lisp.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/cells)
(import /nodecode/gateway)
(import /nodecode/api)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/mouse)
(import /nodecode/tui/composer)
(import /nodecode/tui/composer-lanes :as lanes)
(import /nodecode/tui/editor)

(def home (scratch-home "tui-lanes"))
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)

(defn http [method path &opt body]
  (def r (gateway/answer-http @{:method method :path path :query @{} :body (if body (json/encode body) "")
                                :headers @{"host" "127.0.0.1" "authorization" (string "Bearer " (gateway/operator-token))}}))
  [(r :status) (try (json/decode (r :body)) ([_] (r :body)))])

(deftest "lanes: register, list and answer rows over the control surface"
  (cells/register-composer-lane "cell-a" "session" "#" (fn [] ["left" ["right" "teachingco"]]) :description "sessions")
  (cells/register-composer-lane "cell-b" "boom" "!" (fn [] (error "no world")))
  (def [status body] (http "GET" "/api/gateway/lanes"))
  (check (= 200 status))
  (check (deep= @["session" "boom"] (map |($ "name") (body "lanes"))) "oldest first")
  (check (= "#" (get-in body ["lanes" 0 "sigil"])))
  (check (= "sessions" (get-in body ["lanes" 0 "description"])))
  (def [_ rows] (http "POST" "/api/gateway/lanes" {"lane" "session"}))
  (check (deep= @[@["left" ""] @["right" "teachingco"]] (map |@[($ "text") ($ "detail")] (rows "rows"))))
  (def [_ boom] (http "POST" "/api/gateway/lanes" {"lane" "boom"}))
  (check (and (empty? (boom "rows")) (string/find "no world" (boom "error"))) "a lane's error rides beside no rows")
  (check (= 400 ((http "POST" "/api/gateway/lanes" {"lane" "nope"}) 0)) "an unknown lane refuses")
  (check (= 1 (cells/unregister-composer-lanes "cell-a")))
  (check (deep= @["boom"] (map |($ :name) (cells/state :lanes))))
  (cells/unregister-composer-lanes "cell-b"))

(deftest "lanes: unusable declarations refuse; rows are bounded and sanitized"
  (check (cells/register-composer-lane "c" "x" "#" (fn [] [])))
  (each [n s] [["" "#"] ["x" "ab"] ["x" "/"] ["file" "&"] ["x" "a"]]
    (check (try (do (cells/register-composer-lane "c" n s (fn [] [])) false) ([_] true)) (string "refuses " n " " s)))
  (cells/register-composer-lane "c" "many" "#" (fn [] (seq [i :range [0 2000]] (string "r" i))))
  (check (= cells/composer-lane-row-limit (length (cells/composer-lane-rows "many"))))
  (cells/register-composer-lane "c" "malformed" "#" (fn [] ["first" [:dotted 7] 42 "" [nil "bad"] ["last" "kept"]]))
  (check (deep= @[["first" ""] ["last" "kept"]] (cells/composer-lane-rows "malformed")))
  (cells/unregister-composer-lanes "c"))

(deftest "lanes: a cell's :lane clause registers while it runs"
  (def d (util/path-join home "src" "roomy"))
  (util/mkdirp d)
  (spit (util/path-join d "cell.jdn") (string/format "%j" {:name "roomy" :version "1.0.0"}))
  (spit (util/path-join d "cell.janet") "(define-cell roomy :lane [\"room\" \"%\" (fn [] [\"lobby\"]) :description \"rooms\"])")
  (def rec (cells/install d))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (check (= "%" ((cells/find-composer-lane "room") :sigil)) "the clause registered its lane")
  (check (deep= @[["lobby" ""]] (cells/composer-lane-rows "room")))
  (cells/unload-cell "roomy")
  (check (nil? (cells/find-composer-lane "room")) "stopping takes it out"))

(deftest "lanes: sigils from the wire read the shell's table"
  (check (nil? (gateway/sigils-from-wire nil)))
  (check (nil? (gateway/sigils-from-wire "#")))
  (check (deep= {"file" "@" "session" "#"} (gateway/sigils-from-wire @{"file" "@" "session" "#" "bad" "ab"}))))

(defn model-with [lanes-spec]
  (def model (m/make-model :session-id "lanes"))
  (frame/update model (msg/window-size 80 24))
  (put model :gateway-lanes (tuple/slice (seq [[n s] :in lanes-spec] {:name n :sigil s :description ""})))
  model)

(defn type-string [model s] (each c s (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c)))))

(deftest "lanes: the sigil table, its overrides and taken sigils"
  (def sigils (util/path-join home "sigils.json"))
  (def model (model-with [["session" "#"]]))
  (check (= "#" (lanes/composer-sigil model "session")))
  (check (= "@" (lanes/composer-sigil model "file")) "the file lane keeps @")
  (check (deep= ["session" "ri"] (lanes/composer-active-lane model "ask #ri")))
  (check (deep= ["session" "ri"] (lanes/composer-active-lane model "#ri")))
  (check (nil? (lanes/composer-active-lane model "x#include")) "inside a word it is text")
  (check (nil? (lanes/composer-active-lane model "ask #ri now")))
  (spit sigils "{\"session\": \"!\"}")
  (put model :sigils-read nil)
  (check (= "!" (lanes/composer-sigil model "session")) "sigils.json moves a lane")
  (check (nil? (lanes/composer-active-lane model "ask #ri")))
  (check (deep= ["session" "ri"] (lanes/composer-active-lane model "ask !ri")))
  (os/rm sigils)
  (def taken (model-with [["session" "@"] ["domain" "#"] ["room" "#"] ["bad" "a"]]))
  (check (= "@" (lanes/composer-sigil taken "file")))
  (check (nil? (lanes/composer-sigil taken "session")) "the file lane holds @")
  (check (= "#" (lanes/composer-sigil taken "domain")))
  (check (nil? (lanes/composer-sigil taken "room")) "the earlier lane holds #")
  (check (nil? (lanes/composer-sigil taken "bad")) "a letter opens nothing")
  (spit sigils "{\"file\": \"&\"}")
  (def moved (model-with [["session" "@"]]))
  (check (= "&" (lanes/composer-sigil moved "file")))
  (check (= "@" (lanes/composer-sigil moved "session")) "moving the file lane frees @")
  (os/rm sigils)
  (def both (model-with [["session" "#"] ["room" "#"]]))
  (check (deep= @{"file" "@" "session" "#"} (lanes/composer-sigils-json both)) "the open table, a closed lane not in force"))

(deftest "lanes: rows filter and complete; tokens paint recognised or unresolved"
  (def model (model-with [["session" "#"]]))
  (put model :lane-rows @[["session" [["right" "teachingco"] ["left" "pult"] ["previous" "nodecode-cells"]]]])
  (type-string model "ask #ri")
  (def rows (composer/composer-suggestions model))
  (check (deep= @["right"] (map |($ :text) rows)) "a prefix answers first")
  (check (= "teachingco" ((first rows) :detail)))
  (frame/update model (msg/key :tab))
  (check (= "ask #right " (editor/value (model :editor))) "Tab completes the lane's name after its sigil")
  (type-string model "#zz")
  (check (nil? (composer/composer-suggestions model)) "no row answers, no list")
  (check (deep= @[[4 10 :recognised] [11 14 :unresolved]] (lanes/composer-lane-spans model "ask #right #zz" (model :lane-rows)))
         "a token a row names is recognised")
  (check (deep= @["right" "previous"] (map |($ :text) (lanes/lane-suggestion-rows "r" [["right" ""] ["previous" ""]])))
         "prefix matches lead, then those holding the token")
  (theme/set-color-profile! :truecolor)
  (def painted (string/join (frame/compose-frame model) "\n"))
  (theme/set-color-profile! :none)
  (check (string/find "right" painted) "the composer paints the token"))

(deftest "lanes: the file lane stays the file lane's"
  (def model (model-with [["session" "#"]]))
  (put model :lane-rows @[["session" [["src" ""]]]])
  (set composer/catalog-source (fn [_] @["README.md" "src/main.janet"]))
  (type-string model "#x @sr")
  (check (deep= @["@src/main.janet"] (map |($ :text) (composer/composer-suggestions model))) "the token nearest the caret decides"))

(deftest "lanes: the @ menu lists ties shallow first, then by name"
  (def model (model-with [["session" "#"]]))
  (set composer/catalog-source (fn [_] @["src/sub/deep.txt" "src/util.c" "README.md" "src/main.c" "notes.txt"]))
  (type-string model "@")
  (check (deep= @["@notes.txt" "@README.md" "@src/main.c" "@src/util.c" "@src/sub/deep.txt"]
                (map |($ :text) (composer/composer-suggestions model)))
         (string/format "%q" (map |($ :text) (composer/composer-suggestions model)))))

(deftest "lanes: a long @ path keeps its file name in a narrow menu"
  (def model (model-with [["session" "#"]]))
  (frame/update model (msg/window-size 60 20))
  (set composer/catalog-source (fn [_] @["packages/frontend/components/navigation/sidebar/CollapsibleNavigationSidebarItem.tsx"]))
  (type-string model "@Coll")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (some |(string/find "…/sidebar/CollapsibleNavigationSidebarItem.tsx" $) rows) (string/join rows "\n")))

(deftest "lanes: Enter over the @ menu takes the highlighted file, and a second Enter sends"
  (def model (model-with [["session" "#"]]))
  (set composer/catalog-source (fn [_] @["README.md" "src/main.janet"]))
  (type-string model "read @REA")
  (frame/update model (msg/key :enter))
  (check (= "read @README.md " (editor/value (model :editor))) "the name completed, nothing sent")
  (type-string model " now")
  (check (= "read @README.md now" (editor/value (model :editor))) "a space typed after it is the space it left")
  (type-string model "  ")
  (check (= "read @README.md now  " (editor/value (model :editor))) "other spaces type as ever")
  (each _ "now  " (frame/update model (msg/key :backspace)))
  (check (empty? (or (composer/composer-suggestions model) [])) "the menu is done"))

(deftest "lanes: a click on an @ menu row takes it; the wheel over the menu moves its highlight"
  (def model (model-with [["session" "#"]]))
  (set composer/catalog-source (fn [_] @["README.md" "src/main.janet" "src/more.janet"]))
  (type-string model "see @")
  (frame/compose-frame model)
  (def dy (model :dropdown-y))
  (check (number? dy) "the menu's place is known")
  (frame/update model (msg/mouse :wheel 10 (+ 1 dy) :direction :down))
  (check (= 1 (model :suggestion-selection)) "the wheel moved the highlight")
  (frame/update model (put (msg/mouse :wheel 10 (+ 1 dy) :direction :up) :count 1))
  (frame/update model (put (msg/mouse :wheel 10 (+ 1 dy) :direction :down) :count 2))
  (check (= 2 (model :suggestion-selection)) "a folded burst moves a row a notch")
  (frame/update model (put (msg/mouse :wheel 10 (+ 1 dy) :direction :up) :count 1))
  (frame/compose-frame model)
  (def second-text ((get (composer/composer-suggestions model) 1) :text))
  (frame/update model (msg/mouse :click 10 (+ 2 dy) :button :left))
  (check (string/find (string/slice second-text 1) (editor/value (model :editor))) (editor/value (model :editor))))

(deftest "lanes: the @ menu offers a file made since the last @"
  (def model (model-with [["session" "#"]]))
  (def files @["README.md"])
  (set composer/catalog-source (fn [_] (array/slice files)))
  (type-string model "see @REA")
  (check (deep= @["@README.md"] (map |($ :text) (composer/composer-suggestions model))) "the file there")
  (array/push files "inner.txt")
  (frame/update model (msg/key :escape))
  (each _ "see @REA" (frame/update model (msg/key :backspace)))
  (type-string model "see @inn")
  (check (deep= @["@inner.txt"] (map |($ :text) (composer/composer-suggestions model))) "a file made since is offered"))

(deftest "lanes: an @ path lists that folder, folders first, and Tab on a folder descends"
  (def model (model-with [["session" "#"]]))
  (set composer/catalog-source (fn [_] @["README.md"]))
  (def seen @[])
  (set composer/path-listing-source
       (fn [folder]
         (array/push seen folder)
         (case folder
           (string (os/cwd) "/../") @[[".hidden" false] ["notes.md" false] ["src" true] ["zeta" true]]
           (string (os/cwd) "/../src/") @[["main.janet" false]]
           @[])))
  (type-string model "see @../")
  (check (deep= @["@../src/" "@../zeta/" "@../notes.md"] (map |($ :text) (composer/composer-suggestions model)))
         "the folder above, folders first, no hidden names")
  (check (= (string (os/cwd) "/../") (first seen)) "that folder was listed, read from the session's folder, not the catalog fuzzy-matched")
  (frame/update model (msg/key :tab))
  (check (= "see @../src/" (editor/value (model :editor))) "a folder taken leaves no space")
  (check (deep= @["@../src/main.janet"] (map |($ :text) (composer/composer-suggestions model))) "its entries follow")
  (frame/update model (msg/key :tab))
  (check (= "see @../src/main.janet " (editor/value (model :editor))) "a file taken ends the token")
  (editor/reset (model :editor))
  (type-string model "see @../.h")
  (check (deep= @["@../.hidden"] (map |($ :text) (composer/composer-suggestions model))) "a dot fragment shows dot names")
  (editor/reset (model :editor))
  (type-string model "see @REA")
  (check (deep= @["@README.md"] (map |($ :text) (composer/composer-suggestions model))) "a bare name still searches the catalog")
  (set composer/path-listing-source (fn [folder] @[])))

(deftest "lanes: the @ menu reaches past its eight rows, scrolling to them"
  (def model (model-with [["session" "#"]]))
  (set composer/catalog-source (fn [_] (seq [i :range [0 20]] (string "f" (if (< i 10) "0" "") i ".txt"))))
  (type-string model "@")
  (check (= 20 (length (composer/composer-suggestions model))) "every file is offered")
  (repeat 12 (frame/update model (msg/key :down)))
  (check (= "@f12.txt" ((composer/selected-suggestion model) :text)) "Down walks past the eighth")
  (frame/compose-frame model)
  (check (pos? ((model :dropdown-window) 0)) "the menu scrolled to it"))

(deftest "lanes: @ offers the files of the session's folder, where its tools run, not the shell's"
  (def model (model-with [["session" "#"]]))
  (def walked @[])
  (set composer/catalog-source (fn [folder] (array/push walked folder)
                                 (if (= folder "/elsewhere/work") @["calc.py"] @["zz-shell-only.txt"])))
  (put model :session-cwd "/elsewhere/work")
  (type-string model "see @")
  (check (deep= @["@calc.py"] (map |($ :text) (composer/composer-suggestions model))) "the session's files")
  (check (= "/elsewhere/work" (last walked)) (string/format "walked %q" walked))
  # Another session, in another folder: walked again there, whatever its age.
  (put model :session-cwd "/elsewhere/other")
  (type-string model "z")
  (check (deep= @["@zz-shell-only.txt"] (map |($ :text) (composer/composer-suggestions model))) "the new folder's files")
  (check (= "/elsewhere/other" (last walked)) (string/format "walked %q" walked))
  (def seen @[])
  (set composer/path-listing-source (fn [folder] (array/push seen folder) @[]))
  (editor/reset (model :editor))
  (type-string model "see @../")
  (composer/composer-suggestions model)
  (check (= "/elsewhere/other/../" (last seen)) (string/format "a relative path is read from the session's folder: %q" seen))
  (set composer/path-listing-source (fn [folder] @[])))

(finish)
