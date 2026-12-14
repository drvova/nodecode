(use /test/harness)
(import /nodecode/util)
(import /nodecode/exec)

(def home (scratch-home "exec"))

# An argv that prints the folder it runs in: pwd, on Windows (where pwd is
# a shell's built-in, not a program) janet printing os/cwd, which names the
# folder natively (a drive, backslashes): there its last part is looked for.
(def pwd-argv
  (if util/windows?
    (string/format "[%j \"-e\" \"(print (os/cwd))\"]" (dyn :executable))
    "[\"pwd\"]"))
(def home-said (if util/windows? (util/basename home) home))

(defn ev [form &opt ms strings]
  (exec/run @{"form" form "yield_time_ms" (or ms 5000) "strings" strings} :session-id "s-X" :cwd home))

(deftest "values, output, errors"
  (def [t e] (ev "(print \"side\")\n(+ 1 2)\n(string \"a\" \"b\")"))
  (check (not e))
  (check (= "side\n=> nil\n=> 3\n=> \"ab\"" t))
  (def [t2 e2] (ev "(+ 1 1)\n(error \"boom\")\n(+ 2 2)"))
  (check e2)
  (check (string/find "ERROR in form 2 of 3 (form 1 evaluated and stands: 2; form 3 not evaluated): boom" t2) "the failing form is named; earlier forms stand")
  (check (string/find "=> 2" t2))
  (def [t3 e3] (ev "(+ 1 2)"))
  (check (and (not e3) (= "3" t3)) "one form answers with its bare value")
  (def [t4 e4] (ev "(error \"x\")"))
  (check (and e4 (string/has-prefix? "ERROR in form 1 of 1: x" t4)) t4))

(deftest "sh merges output and reports the exit"
  (def [t] (ev "(sh \"echo out; echo err >&2; exit 3\")"))
  (check (string/find "[text: 3 lines, 16 characters]\nout\nerr\n[exit 3]" t) "multi-line text prints raw, as a file reads")
  (def [_ e] (ev "(sh \"echo out; echo err >&2; exit 3\")"))
  (check e "a form whose value is a failed command is a failed call")
  (def [t1 e1] (ev "(sh \"echo yes\")"))
  (check (not e1) (string "exit 0 stands: " t1))
  (def [t3 e3] (ev "(do (sh \"exit 1\") :done)"))
  (check (not e3) (string "a failed command the form went past is not the call's failure: " t3))
  (def [t2] (ev (string "(sh " pwd-argv ")")))
  (check (string/find home-said t2) "runs in the session's folder"))

(deftest "sh in a folder that is gone names the move that brings it back"
  (def gone (util/path-join home "gone"))
  (def [t e] (exec/run @{"form" "(sh \"true\")" "yield_time_ms" 5000} :session-id "s-X" :cwd gone))
  (check e)
  (check (string/find (string "this session's folder cannot be worked in: there is no folder at " gone
                              ". If it moved, (move-sessions " (string/format "%j" gone) " \"NEW-FOLDER\") moves every session recorded there;"
                              " :directory runs one command elsewhere.") t) t)
  (def [t2 e2] (exec/run @{"form" (string "(sh " pwd-argv " :directory \"/\")") "yield_time_ms" 5000} :session-id "s-X" :cwd gone))
  (check (and (not e2) (or (string/find "/" t2) (string/find "\\" t2))) ":directory still runs one elsewhere"))

(deftest "edit and write-file"
  (ev "(write-file \"f.txt\" \"one two\")")
  (def [t e] (ev "(edit \"f.txt\" \"two\" \"three\")"))
  (check (not e))
  (check (= "one three" (string (slurp (util/path-join home "f.txt")))))
  (def [t2 e2] (ev "(edit \"f.txt\" \"zzz\" \"q\")"))
  (check (and e2 (string/find "does not occur" t2))))

(deftest "strings carry literal text"
  (def [t] (ev "($ \"s\")" 5000 {"s" "back\\slash \"q\"\n"}))
  (check (string/find "[text: 1 line, 15 characters]\nback\\slash \"q\"" t) "raw: no quotes, no escapes"))

(deftest "a form past yield_time_ms continues in the background"
  (def [t _ e] (ev "(ev/sleep 0.4)\n(print \"late\")\n99" 50))
  (check (string/find "\"status\":\"running\"" t))
  (check (= :running ((exec/eval-status (e :id)) :status)))
  (def r (exec/eval-await (e :id) :until-exit true))
  (check (= :exited (r :status)))
  (check (string/find "=> 99" (r :result))))

(deftest "interrupt stops a background eval and its process"
  # 29.917 seconds: a duration no other process on a shared machine sleeps, so
  # the process check below sees only this eval's child.
  (def [_ _ e] (ev "(sh \"sleep 29.917\")" 50))
  (exec/interrupt (e :id))
  (ev/sleep 0.1)
  (check (= :interrupted ((exec/eval-status (e :id)) :status)))
  (check (wait-until |(not (string/find "sleep 29.917" ((util/run ["sh" "-c" "ps aux | grep 'sleep 29[.]917'"]) :out))) 5)
         "the child process is gone"))

(deftest "eval-await on a list waits for every exit"
  (def [_ _ a] (ev "(ev/sleep 0.2) 1" 10))
  (def [_ _ b] (ev "(ev/sleep 0.3) 2" 10))
  (def t0 (os/clock :monotonic))
  (def rs (exec/eval-await [(a :id) (b :id) 9999]))
  (check (< (- (os/clock :monotonic) t0) 1) "concurrent, not sequential")
  (check (= :unknown ((rs 2) :status)) "an unknown id does not hold up the wait"))

(deftest "eval-wait-until"
  (def r (exec/eval-wait-until "test -f flag" :interval-ms 100 :directory home :timeout-ms 3000))
  (check (= :timeout (r :status)))
  (spit (util/path-join home "flag") "")
  (check (= :matched ((exec/eval-wait-until "test -f flag" :interval-ms 100 :directory home) :status))))

(deftest "the result is capped"
  (def [t] (ev "(string/repeat \"x\" 100000)"))
  (check (<= (length t) 32100)))

(finish)
