# test-activity.janet -- the tool-activity engine: shell commands named by
# what they read, search and run, snippets grouping only when every
# operator is known, receipts, cell tools worded by their arguments, the
# live bar's verb and its mark, and the receipts a real eval stamps.  Port
# of upstream test/engine/tool-summary-test.lisp, snippets in Janet.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/json)
(import /nodecode/exec)
(import /nodecode/activity :as a)

(scratch-home "activity")

(defn snippet [form &named metadata error] (a/tool-call-activity "eval" form :metadata metadata :error error))
(defn title [form &opt metadata] (a/activity-title (snippet form :metadata metadata)))
(defn changed [& paths] @{"workspace_diff" @{"files" (map |@{"path" $} paths)}})
(defn eval-args [form] (json/encode {"form" form}))

(deftest "activity: shell commands name what they read, search and run"
  (each [command expected]
    [["cat src/x.lisp" [[:read "src/x.lisp" nil]]]
     ["cd /repo && rg -n 'tool-row' src" [[:search "tool-row" nil]]]
     ["cd /repo; sed -n '1,80p' src/tui/ui.lisp" [[:read "src/tui/ui.lisp" "1-80"]]]
     ["head -n 40 README.md" [[:read "README.md" "1-40"]]]
     ["sed -i 's/a/b/' notes.txt" [[:edit "notes.txt" nil]]]
     ["ls -la src" [[:list "src" nil]]]
     ["ls" [[:list "." nil]]]
     ["just lint" [[:command "just lint" nil]]]
     ["rg foo src | head -20" [[:search "foo" nil]]]
     ["grep -rn -e needle ." [[:search "needle" nil]]]
     ["find . -name '*.lisp' -type f" [[:search "*.lisp" nil]]]
     ["find . -name '*.fasl' -delete" [[:command "find . -name '*.fasl' -delete" nil]]]
     ["cat a.txt > b.txt" [[:read "a.txt" nil] [:write "b.txt" nil]]]
     ["rg x 2>/dev/null" [[:search "x" nil]]]
     ["rg x 2>&1 | tail -5" [[:search "x" nil]]]
     ["timeout 60 rg -n x src" [[:search "x" nil]]]
     ["FOO=1 git status" [[:command "FOO=1 git status" nil]]]
     ["git grep -n pattern" [[:search "pattern" nil]]]
     ["bash -lc 'cd x && cat y'" [[:read "y" nil]]]
     ["rg \"$(cat list)\" src" [[:command "rg \"$(cat list)\" src" nil]]]
     ["sleep 5" [[:wait "5" nil]]]
     ["cat > out.txt <<'EOF'\nrm -rf /\njust lint\nEOF\nwc -l out.txt" [[:write "out.txt" nil] [:read "out.txt" nil]]]]
    (check (deep= (map tuple/slice (a/shell-command-entries command)) (map tuple/slice expected)) command)))

(deftest "activity: a title phrase carries the address it names"
  (each [phrase form]
    [[["Read" "src/x.lisp" "1-80" [:path "src/x.lisp"]] "(sh \"sed -n '1,80p' src/x.lisp\")"]
     [["Listed" "src" nil [:path "src"]] "(sh \"ls -la src\")"]
     [["Searched" "'needle'" nil nil] "(sh \"rg -n needle src\")"]
     [["Ran" "just lint" nil nil] "(sh \"just lint\")"]]
    (def got (first (a/activity-title-phrases (snippet form))))
    (check (deep= (tuple/slice (map |(if (= false $) nil $) got)) phrase) form))
  (check (deep= ["Read" "3 files" nil nil]
                (tuple/slice (map |(if (= false $) nil $) (first (a/activity-entries-phrases [[:read "a" nil] [:read "b" nil] [:read "c" nil]])))))
         "a count promises no click")
  (def long (string "src/" (string/repeat "x" 80) "/deep.janet"))
  (def phrase (first (a/activity-entries-phrases [[:read long nil]])))
  (check (< (length (phrase 1)) (length long)) "the words are cut to fit a title")
  (check (deep= [:path long] (phrase 3)) "the address is not")
  (check (= "Read 4 files, Searched 'tool-row'"
            (a/activity-entries-title [[:read "a" nil] [:read "b" nil] [:read "c" nil] [:read "d" nil] [:search "tool-row" nil]]))))

(deftest "activity: snippets group only when every operator is known"
  (each [form family groupable ttl]
    [["(sh \"rg -n foo src\")" :search true "Searched 'foo'"]
     ["(let [out (sh \"cat src/a.janet\")] (string/slice out 0 200))" :read true "Read src/a.janet"]
     ["(do (sh \"cat a\") (sh \"cat b\") (sh \"rg -n x\"))" :read true "Read 2 files, Searched 'x'"]
     ["(each f (os/dir \"src\") (print f))" :list true "Listed src"]
     ["(slurp \"notes.txt\")" :read true "Read notes.txt"]
     ["(eval-status 3)" :poll true "Checked the background job's result"]
     ["(sh \"ls\")" :list true "Listed the folder"]
     ["(sh \"ls -la ./\")" :list true "Listed the folder"]
     ["(edit \"src/a.janet\" ($ \"old\") ($ \"new\"))" :edit false "Edited src/a.janet"]
     ["(write-file \"out.md\" ($ \"text\"))" :write false "Wrote out.md"]
     ["(defn tiles [x] (+ x 6))" :define false "Defined tiles"]
     ["(do (sh \"cat a\") (my-helper))" :eval false "Read a"]
     ["(+ 1 2)" :eval false "(+ 1 2)"]
     ["(set system-prompt \"x\")" :eval false "(set system-prompt \"x\")"]
     ["(var x 1) (++ x) x" :define false "Defined x"]
     ["(let [t @{}] (put t :a 1) t)" :eval false "(let [t @{}] (put t :a 1) t)"]
     ["(sh \"cat a\") (sh \"just build\")" :command false "Read a, Ran just build"]]
    (def act (snippet form))
    (check (and (= family (act :family)) (= groupable (truthy? (act :groupable))) (= ttl (a/activity-title act)))
           (string form " -> " (act :family) " " (act :groupable) " " (a/activity-title act)))))

(deftest "activity: a read of a computed path is still a read; a note decides nothing"
  (def act (snippet "(let [base \"/home/me/nodecode/\"]\n  (print (read-file (string base \"src/engine/activity.janet\")))\n  (print (read-file (string base \"src/tui/keys.janet\")))\n  (print (sh \"grep -rn 'defn group-rows' src/tui\")))"))
  (check (act :groupable) "two reads and a search group")
  (check (= "Read 2 files, Searched 'defn group-rows'" (a/activity-title act)) (a/activity-title act))
  (check (= "look at the lanes" (title "# look at the lanes\n(nck/lanes)")) "the note titles an unknown snippet")
  (check (= "Read config.json" (title "# look at the config\n(read-file \"config.json\")")) "a known snippet keeps its words"))

(deftest "activity: receipts name what a computed snippet did"
  (def md @{"calls" @[@{"verb" "sh" "source" "cat a"} @{"verb" "sh" "source" "cat b"}]})
  (check (= "Read 2 files" (title "(each f files (sh (string \"cat \" f)))" md)) "two files")
  (check (= "Searched 'rust async'" (title "(web-search \"rust async\")" @{"calls" @[@{"verb" "web:search" "family" "search" "source" "rust async"}]}))
         "a cell's verb names its family and its source")
  (each [form md expected]
    [["(write-file \"notes.md\" \"# Notes\")" (changed "notes.md") "Wrote notes.md"]
     ["(write-file \"./notes.md\" \"x\")" (changed "notes.md") "Wrote ./notes.md"]
     ["(write-file \"/work/app/notes.md\" \"x\")" (changed "notes.md") "Wrote /work/app/notes.md"]
     ["(edit \"notes.md\" \"a\" \"b\")" (changed "notes.md") "Edited notes.md"]
     ["(sh \"echo x > out.txt\")" (changed "out.txt") "Wrote out.txt"]
     ["(write-file \"notes.md\" \"x\")" (changed "notes.md" "other.md") "Wrote notes.md, Edited other.md"]]
    (check (= expected (title form md)) (string "a file the call wrote is not also edited: " form))))

(deftest "activity: shell tools, streaming snippets and the bar's verb with its mark"
  (def shell (a/tool-call-activity "bash" "rg -n needle"))
  (check (and (= "Searched 'needle'" (a/activity-title shell)) (shell :groupable)))
  (check (nil? (a/tool-call-activity "browser_click" nil)))
  (each [form verb]
    [["(sh \"sed -n '1,40p' src/tui/ui" "reading src/tui/ui (1-40)"]
     ["(let [x" "evaluating"]
     ["# check the lanes\n(nck/" "check the lanes"]
     ["# Patch the guard\n(do (ev/sleep 4) :done)" "Patch the guard"]]
    (check (= verb (a/activity-bar-verb (snippet form))) form))
  (each [name args verb kind]
    [["eval" (eval-args "(sh \"cat notes.txt\")") "reading notes.txt" :read]
     ["eval" "{\"form\":\"# first line\\n(let" "first line" :eval]
     ["browser_click" "{}" "running browser_click" :default]
     [nil nil "running tool" :default]
     ["bash" "{\"command\":\"echo rotation ok\"}" "running echo rotation ok" :command]
     ["bash" "{\"command\":\"cd /tmp && export X=1\"}" "running cd /tmp && export X=1" :command]
     ["bash" "{\"command\":\"ls -la\"}" "listing the folder" :list]
     ["bash" "{\"command\":\"" "running bash" :default]
     ["bash" "{\"command\":\"  " "running bash" :default]]
    (check (deep= [verb kind] (tuple/slice (a/tool-activity-verb name args))) (string name " " args)))
  (check (= "Running echo rotation ok" (a/activity-title (a/tool-arguments-activity "bash" "{\"command\":\"echo rotation ok\"}") :running true))))

(deftest "activity: a cell tool reads as its name and what its arguments say"
  (each [name args expected]
    [["spotify_search" "{\"query\":\"Discovery Daft Punk\",\"type\":\"album\",\"limit\":3}" "Spotify search: album 'Discovery Daft Punk'"]
     ["spotify_search" "{\"query\":\"Discovery Daft Punk\",\"limit\":3}" "Spotify search 'Discovery Daft Punk'"]
     ["mermail_send" "{\"mailbox_id\":\"mb_7f3a\",\"to\":\"ann@example.com\",\"subject\":\"Hi\"}" "Mermail send ann@example.com"]
     ["tg_business" "{\"draftId\":\"d_91\",\"text\":\"See you at 5\"}" "Tg business See you at 5"]
     ["spotify_playlists" "{\"action\":\"get\",\"playlist_id\":\"37i9dQZF1DX\"}" "Spotify playlists: get 37i9dQZF1DX"]
     ["twenty_rest" "{\"method\":\"GET\",\"path\":\"/people\"}" "Twenty rest: get /people"]
     ["cashdesk_reply" "{\"customer_id\":\"c_12\",\"kind\":\"dispute\",\"text\":\"Refund sent\"}" "Cashdesk reply: dispute Refund sent"]
     ["spotify_library" "{\"action\":\"list\",\"kind\":\"tracks\"}" "Spotify library: list tracks"]
     ["notes_save" "{\"title\":\"Plan\",\"type\":\"text/markdown\"}" "Notes save Plan"]
     ["spotify_playback" "{\"action\":\"get_currently_playing\"}" "Spotify playback: get currently playing"]
     ["spotify_playback" "{\"action\":\"set_volume\",\"volume_percent\":40}" "Spotify playback: set volume 40"]
     ["spotify_queue" "{\"action\":\"add\",\"uris\":[\"spotify:track:a\",\"spotify:track:b\"]}" "Spotify queue: add spotify:track:a +1"]
     ["vault_put" "{\"api_key\":\"sk-live-123\",\"name\":\"github\"}" "Vault put github"]
     ["vault_put" "{\"api_key\":\"sk-live-123\"}" "Vault put"]
     ["rss_add" "{\"url\":\"https://ann:hunter2@feeds.example.com/x\"}" "Rss add https://[set]@feeds.example.com/x"]
     ["browser_click" "{}" "Browser click"]
     ["spotify_search" "{\"query\":\"Disc" "Spotify search"]
     ["eval" "{\"form\":\"(+ 1 2)\"}" nil]
     ["bash" "{\"command\":\"ls\"}" nil]
     [nil "{}" nil]]
    (check (= expected (a/tool-arguments-words name args)) (string name " " args " -> " (a/tool-arguments-words name args)))))

(deftest "activity: compound commands, cut commands, waits and whole pipelines"
  (each [command expected]
    [["for f in *; do echo $f; done" [[:command "for f in *; do echo $f; done" nil]]]
     ["while read l; do cat $l; done < list" [[:command "while read l; do cat $l; done < list" nil] [:read "list" nil]]]
     ["if [ -f a ]; then cat a; fi; ls" [[:command "if [ -f a ]; then cat a; fi" nil] [:list "." nil]]]
     ["case $x in a) echo a;; *) rm b;; esac" [[:command "case $x in a) echo a;; *) rm b;; esac" nil]]]
     ["{ echo a; echo b; } > out.txt" [[:command "{ echo a; echo b; } > out.txt" nil] [:write "out.txt" nil]]]
     ["(cd src && rg -n foo)" [[:command "(cd src && rg -n foo)" nil]]]
     ["echo done; cat a" [[:read "a" nil]]]
     ["echo $(date; uptime) && ls" [[:command "echo $(date; uptime)" nil] [:list "." nil]]]
     ["seq 1 300 | awk '{print $1}'" [[:command "seq 1 300 | awk '{print $1}'" nil]]]
     ["cd x && make 2>&1 | tail -5" [[:command "make 2>&1 | tail -5" nil]]]
     ["cat a | python3 x.py" [[:read "a" nil] [:command "cat a | python3 x.py" nil]]]
     ["sleep 1; sleep 1" [[:wait "1" nil] [:wait "1" nil]]]]
    (check (deep= (map tuple/slice (a/shell-command-entries command)) (map tuple/slice expected)) command))
  (def cut (string (string/repeat "a" 999) "\\"))
  (def escaped (string (string/repeat "a" 999) "\\| tail -25"))
  (def piped (string (string/repeat "a" 500) " | python3 gen.py"))
  (each c [cut escaped piped]
    (check (= (length c) (max ;(mapcat |(map (fn [st] (st :end)) $) (a/shell-pipelines c)))) "every stage ends inside its command"))
  (check (= 1 (length (a/shell-command-entries cut))))
  (check (= 1 (length (a/shell-command-entries escaped))))
  (check (= 2 (length (a/shell-command-entries piped))))
  (each [form expected]
    [["(sleep 0.5)" "Waited 0.5s"] ["(ev/sleep 2)" "Waited 2s"] ["(sh \"sleep 0.5\")" "Waited 0.5s"]
     ["(sh \"sleep .5\")" "Waited .5s"] ["(sh \"sleep 1m\")" "Waited 1m"]
     ["(sh \"seq 1 300 | awk '{print $1}'\")" "Ran seq 1 300 | awk '{print $1}'"]
     ["(sh \"sleep 1; sleep 0.5\")" "Waited 1.5s"] ["(sh \"sleep 1; sleep 1\")" "Waited 2s"]
     ["(sh \"sleep 30; sleep 45\")" "Waited 1m"] ["(sh \"sleep $N; sleep 2\")" "Waited twice"]]
    (check (= expected (title form)) (string form " -> " (title form))))
  (check (= "Read a" (a/activity-entries-title (a/distinct-entries [[:read "a" nil] [:read "a" nil]])))))

(deftest "activity: a real eval stamps its verbs; a receipt outside one records nothing"
  (def dir (os/getenv "NODECODE_HOME"))
  (spit (string dir "/n.txt") "hello")
  (def ev (exec/start "(read-file \"n.txt\") (sh \"rg -n hello .\")" :cwd dir))
  (exec/wait ev 10)
  (def calls (get-in ev [:ctx :calls]))
  (check (= 2 (length calls)) "two verbs ran")
  (check (and (= "read-file" ((calls 0) "verb")) (= "n.txt" ((calls 0) "source"))) "the read and its path")
  (check (= "rg -n hello ." ((calls 1) "source")) "the command as it was asked")
  (check (= "Read n.txt, Searched 'hello'" (title "(foo)" @{"calls" calls})) "the receipts word an opaque snippet")
  (check (nil? (exec/receipt "sh" "x")) "outside an eval a receipt does nothing"))

(deftest "a command sent to the background is not a wait"
  (each [command expected]
        [["nohup sh -c 'sleep 6; echo done' > /tmp/bg.out 2>&1 &"
          [[:command "nohup sh -c 'sleep 6; echo done' > /tmp/bg.out 2>&1" nil] [:write "/tmp/bg.out" nil]]]
         ["sleep 3 & ls" [[:command "sleep 3" nil] [:list "." nil]]]
         ["sleep 2 && ls" [[:wait "2" nil] [:list "." nil]]]
         ["cat a &> b" [[:read "a" nil] [:write "b" nil]]]]
    (check (deep= (map tuple/slice (a/shell-command-entries command)) (map tuple/slice expected)) command)))

(deftest "activity: one sh call over a literal argv is one command, whatever newlines its words carry"
  (def form "(sh [\"printf\" \"one\\ntwo\\nthree\\n\"])")
  (def dir (os/getenv "NODECODE_HOME"))
  (def ev (exec/start form :cwd dir))
  (exec/wait ev 10)
  (def calls (get-in ev [:ctx :calls]))
  (check (= "printf 'one\ntwo\nthree\n'" ((calls 0) "source")) "the receipt spells the argv as a shell would")
  # Receipts stamped before they quoted joined the words with spaces.
  (each md [@{"calls" calls} @{"calls" @[@{"verb" "sh" "source" "printf one\ntwo\nthree\n"}]} nil]
    (def act (snippet form :metadata md))
    (check (not (some |(index-of ($ 1) ["two" "three"]) (act :entries))) (string/format "no command per line: %q" (act :entries)))
    (check (not= "Ran 2 commands" (a/activity-title act))))
  (check (= "Ran git status" (title "(sh [\"git\" \"status\"])" @{"calls" @[@{"verb" "sh" "source" "git status"}]})))
  (check (= "Ran git status" (title "(sh [\"git\" \"status\"])"))))

(deftest "activity: a call whose form takes its text from the strings table reads as the command it ran"
  (defn title [form strings] (a/activity-title (a/tool-arguments-activity "eval" (json/encode {"form" form "strings" strings}))))
  (check (= "Ran git status" (title `(sh ($ "c"))` {"c" "git status"})) "a shell line through strings is a command")
  (def printf-title (title `(sh ($ "c"))` {"c" `printf "name\tsize\tdate\n"`}))
  (check (and (string/find "printf" printf-title) (not (string/find "($" printf-title)))
         (string "the strings reference resolved: " printf-title))
  (check (= "(sh ($ \"x\"))" (a/tool-argument-text (json/encode {"form" `(sh ($ "x"))`}) a/tool-command-keys))
         "a reference with no strings table stays as written"))

(deftest "activity: a command names itself however far it is typed, a wrapper or an assignment alone and one line of sed too"
  (each [command expected]
    [["env" []] ["FOO=bar" []] ["timeout 20" []] ["> out.txt" [[:write "out.txt" nil]]]
     ["DIR=/etc; ls $DIR | head -3" [[:list "$DIR" nil]]]
     ["timeout 20 jq .a f.json" [[:read "f.json" nil]]]
     ["sed" []] ["jq" []]
     ["sed -n 3p f" [[:read "f" "3"]]]]
    (check (deep= (map tuple/slice (a/shell-command-entries command)) (map tuple/slice expected)) command))
  # Each is streamed, so every start of it is read too.
  (each command ["DIR=/etc; ls $DIR | head -3" "env A=1 ls" "timeout -s KILL 20 jq --arg a b .a f.json" "sed -n 3p README.md" "sed -i -e s/a/b/ f"
                 "sed -e p -f x" "head -n 5 f" "tail -n +3 f" "find . -name x -exec rm {} \\;" "fd -x wc" "rg -e a" "git grep foo" "nohup sleep 5 &"
                 "bash -lc 'ls | wc'" "cat <a >b 2>&1" "$(ls) x" "for i in 1 2; do ls $i; done" "(cd x && ls)" "&& ls" "python3 - <<'X'\nprint(1)\nX"
                 "nice -n 5 ls" "exec" "\"\"" "2>/dev/null"]
    (def unread (seq [i :range-to [0 (length command)] :let [start (string/slice command 0 i)]
                      :when (try (do (a/activity-title (or (a/tool-call-activity "eval" (string/format "(sh %j)" start)) {:entries []})) (a/shell-command-entries start) false)
                              ([e] (string start ": " e)))]
                  start))
    (check (empty? unread) (string/join unread " / "))))

(finish)
