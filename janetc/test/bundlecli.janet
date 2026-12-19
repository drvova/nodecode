# janetc-specific in part: uncaught CLI errors print no boot.janet stack trace (janet prints its frames).
# The janet CLI's bundle flags (-b -B -u -U -P -L -z), as cli-main in boot.janet: a tiny bundle
# is installed into a temporary syspath given with -m, listed, reinstalled and uninstalled.
(def janet (dyn :executable))
(def tmp (string (os/getenv "JANETC_TEST_TMP" "/tmp") "/bundlecli-test"))
(defn rmrf [x]
  (case (os/lstat x :mode)
    nil nil
    :directory (do (each y (os/dir x) (rmrf (string x "/" y))) (os/rmdir x))
    (os/rm x)))
(defn run [& args]
  (def p (os/spawn [janet ;args] :p {:out :pipe :err :out}))
  (def out (ev/read (p :out) :all))
  (def code (os/proc-wait p))
  (os/proc-close p)
  # Janet joins bundle paths with its platform separator (boot.janet's sep): \ on Windows.
  (def show |(string/replace-all "\\" "/" (string/replace-all tmp "TMP" (string/replace-all (string "/private" tmp) "TMP" $))))
  # macOS: the child resolves /var/... to /private/var/...
  (printf "%j -> %d" (map show args) code)
  (prin (show (string (or out "")))))
(rmrf tmp)
(os/mkdir tmp)
(def src (string tmp "/src"))
(def sys (string tmp "/sys"))
(os/mkdir src)
(os/mkdir sys)
(spit (string src "/info.jdn") "@{:name \"clibundle\"}")
(spit (string src "/bundle.janet")
      (string "(defn install [m &] (bundle/add-file m \"climod.janet\"))\n"
              "(defn check [&] (print \"check hook\"))\n"
              "(defn hello [&] (print \"hello hook\"))\n"))
(spit (string src "/climod.janet") "(def answer 42)")
(run "-m" sys "-L")
(run "-m" sys "-b" src)
(run "-m" sys "--list")
(run "-m" sys "-e" "(import climod) (print climod/answer)")
(run "-m" sys "-B" "clibundle")
(run "-m" sys "-U" "-L")
(run "-m" sys "-P" "-L")
(run "-m" sys "-u" "clibundle")
(run "-m" sys "-L")
(print "file left: " (os/stat (string sys "/climod.janet") :mode))
(run "-m" sys "-u" "nosuch")
(def here (os/cwd))
(os/cd src)
(run "-z" "hello" "check")
(run "--bundle-hook" "nohook")
(os/cd here)
(rmrf tmp)
