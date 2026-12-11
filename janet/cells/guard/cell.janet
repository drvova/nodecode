# guard -- refuses listed risky shell commands before `sh` runs them.
#
# Config: "guard": {"deny": ["regex-free substrings", ...], "allow_force": false}
# The guard is advice around `sh`; it is not a security boundary.  Code that
# must not touch the host runs under eval isolation ("eval": {"isolation":
# "worker"}), which drops capabilities in a separate process.

(def default-deny
  ["rm -rf /" "rm -rf ~" "rm -rf $HOME" ":(){ :|:& };:" "mkfs" "dd if=/dev/zero of=/dev/"
   "git push --force" "git push -f" "chmod -R 777 /" "> /dev/sda" "shutdown" "reboot"])

(var deny default-deny)

(defn risky? [cmd]
  (def text (string/ascii-lower (if (indexed? cmd) (string/join (map string cmd) " ") (string cmd))))
  (find |(string/find (string/ascii-lower $) text) deny))

(defn guard-sh [next cmd & rest]
  (if-let [hit (risky? cmd)]
    (error (string "guard: refused, the command contains \"" hit "\"; ask the operator to run it themselves"))
    (next cmd ;rest)))

(define-cell guard
  :section ["guard"]
  :hook ['sh "guard" guard-sh]
  :command ["guard" (fn [args sid] (string "guard denies: " (string/join deny ", "))) "What the guard refuses"]
  :start (fn [cfg]
           (set deny (array/concat @[] default-deny (or (get cfg "deny") [])))
           (fn [] (set deny default-deny))))
