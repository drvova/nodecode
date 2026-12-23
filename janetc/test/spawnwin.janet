# Windows-only (run.sh skips it elsewhere): it drives cmd.exe, which janet on Linux cannot spawn either.
# os/spawn on Windows (cmd.exe); run only there
(def p (os/spawn ["cmd" "/c" "exit 3"] :p))
(pp (os/proc-wait p))
(def q (os/spawn ["cmd" "/c" "echo hi"] :p {:out :pipe}))
(pp (string/trim (string (:read (q :out) :all))))
(pp (os/proc-wait q))
(def r (os/spawn ["cmd" "/c" "exit 2"] :px))
(pp (try (os/proc-wait r) ([e] e)))
# :e passes the table as the child's whole environment (os.c's lpEnvironment block).
(def e (os/spawn ["cmd" "/c" "echo %JANETC_ENV_TEST%"] :pe (merge (os/environ) {"JANETC_ENV_TEST" "from-table" :out :pipe})))
(pp (string/trim (string (:read (e :out) :all))))
(pp (os/proc-wait e))
(pp (os/execute ["cmd" "/c" "if \"%JANETC_ENV_TEST%\"==\"x\" (exit 5) else (exit 6)"] :pe (merge (os/environ) {"JANETC_ENV_TEST" "x"})))
# :cd is the child's directory.
(def dir "g33-cd.tmp")
(os/mkdir dir)
(spit (string dir "/mark") "")
(pp (os/execute ["cmd" "/c" "if exist mark (exit 4) else (exit 5)"] :p {:cd dir}))
(os/rm (string dir "/mark"))
(os/rmdir dir)
