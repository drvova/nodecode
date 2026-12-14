# os/spawn on Windows (cmd.exe); run only there
(def p (os/spawn ["cmd" "/c" "exit 3"] :p))
(pp (os/proc-wait p))
(def q (os/spawn ["cmd" "/c" "echo hi"] :p {:out :pipe}))
(pp (string/trim (string (:read (q :out) :all))))
(pp (os/proc-wait q))
(def r (os/spawn ["cmd" "/c" "exit 2"] :px))
(pp (try (os/proc-wait r) ([e] e)))
