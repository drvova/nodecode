# test-home-sandbox.janet -- a home that has run sandboxed: its mark, the
# launches it refuses outside the jail, `sandbox review` naming what cells/
# gained, and `sandbox release`.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/home-sandbox :as hs)

(def home (scratch-home "home-sandbox"))
(os/setenv "NODECODE_SANDBOXED" nil)
(def cells (util/path-join home "cells"))
(def env {"NODECODE_HOME" home "NODECODE_SANDBOXED" "" "NODECODE_MODELS_CATALOG_URL" ""})
(defn nc [& args] (util/run [;(bin) ;args] :env env))

(defn git [dir & args]
  (util/run ["git" "-C" dir "-c" "user.name=t" "-c" "user.email=t@t" "-c" "commit.gpgsign=false" ;args]))

(defn repo-cell [name]
  (def d (util/path-join cells name))
  (util/mkdirp d)
  (git d "init" "-q")
  (spit (util/path-join d "cell.janet") "(def x 1)\n")
  (git d "add" "-A")
  (git d "commit" "-q" "-m" "first")
  d)

(defn head [d] (util/trim ((git d "rev-parse" "HEAD") :out)))

(var old-head nil)

(deftest "an unmarked home has nothing to review or release"
  (check (nil? (hs/mark-object home)))
  (check (= "this home has not run under --sandbox: nothing to review" (hs/review-text home)))
  (check (nil? (hs/jailed-refusal home :loads true)) "an unmarked home launches")
  (def r (nc "sandbox" "release" "--yes"))
  (check (= 0 (r :code)))
  (check (= "this home has not run under --sandbox: nothing to release\n" (r :out)) (r :out)))

(deftest "the mark records when, and each cells/ folder with its HEAD"
  (def a (repo-cell "alpha"))
  (set old-head (head a))
  (util/mkdirp (util/path-join cells "plain"))
  (spit (util/path-join cells "plain" "notes.txt") "hi\n")
  (def path (hs/mark! home))
  (check (= (util/path-join home "sandbox" "jailed.json") path))
  (def m (hs/mark-object home))
  (check (string? (m "since")))
  (check (= old-head (get-in m ["cells" "alpha"])) "a repository's HEAD")
  (check (= :null (get-in m ["cells" "plain"])) "a plain folder recorded as null")
  (check-mode path 8r600 "the mark is 0600")
  (def since (m "since"))
  (ev/sleep 0.05)
  (hs/mark! home)
  (check (= since ((hs/mark-object home) "since")) "a later mark! never moves the first"))

(deftest "review says nothing changed when cells/ is as the mark found it"
  (def t (hs/review-text home))
  (check (string/has-prefix? "under --sandbox since " t) t)
  (unless (not-on-windows "nothing written"
            "the files written are listed by find(1), as upstream lists them; on Windows find is FIND.EXE, a text search, there as under upstream")
    (check (string/find "Written in the jail since then:\n- nothing: cells/ is as the mark found it" t) t)))

(deftest "review names new folders, new commits and files written since the mark"
  (ev/sleep 0.05)
  (def a (util/path-join cells "alpha"))
  (spit (util/path-join a "evil.janet") "(os/shell \"x\")\n")
  (git a "add" "-A")
  (git a "commit" "-q" "-m" "jail wrote this")
  (repo-cell "newcell")
  (spit (util/path-join cells "plain" "later.txt") "x\n")
  (def t (hs/review-text home))
  (check (string/find "- cells/alpha: 1 commit since the mark" t) t)
  (check (string/find "jail wrote this" t) "the commit's subject")
  (check (string/find "evil.janet" t) "the files it touches")
  (check (string/find "- cells/newcell: a new folder, 1 commit" t))
  (unless (not-on-windows "the files written since the mark"
            "the files written are listed by find(1), as upstream lists them; on Windows find is FIND.EXE, a text search, there as under upstream")
    (check (string/find "- cells/alpha: files written since the mark:" t))
    (check (string/find "- cells/plain: files written since the mark:" t))
    (check (string/find "later.txt" t))
    (check (not (string/find "notes.txt" t)) "a file older than the mark is not named")
    (check (not (string/find "nothing:" t)))))

(deftest "a marked home refuses every launch that loads its folder outside the jail"
  (def why (hs/jailed-refusal home :loads true))
  (check (string/find "this home has run under --sandbox since " why) why)
  (check (string/find "`nodecode sandbox release --yes' lifts this" why))
  (check (nil? (hs/jailed-refusal home :loads true :asked true)) "asked for --sandbox")
  (check (nil? (hs/jailed-refusal home :loads true :sandboxed true)) "already in the jail")
  (check (nil? (hs/jailed-refusal home :loads false)) "a verb that loads nothing")
  (each argv [["serve"] ["rpc"] ["gateway" "run"] ["resume" "x"] []]
    (def r (nc ;argv))
    (check (= 1 (r :code)) (string/join argv " "))
    (check (string/find "nodecode: this home has run under --sandbox since" (r :err)) (r :err)))
  (def st (nc "gateway" "status"))
  (check (= 0 (st :code)) "gateway status loads nothing")
  (def rv (nc "sandbox" "review"))
  (check (= 0 (rv :code)))
  (check (string/find "- cells/newcell: a new folder" (rv :out)) (rv :out)))

(deftest "release refuses inside the jail and without --yes, then lifts the mark"
  (util/mkdirp (util/path-join home "hub" "x"))
  (def inside (util/run [;(bin) "sandbox" "release" "--yes"] :env (merge env {"NODECODE_SANDBOXED" "1"})))
  (check (= 1 (inside :code)))
  (check (= "nodecode: the mark is lifted from outside the jail, never from inside it\n" (inside :err)) (inside :err))
  (def bare (nc "sandbox" "release"))
  (check (= 2 (bare :code)))
  (check (string/find "read `nodecode sandbox review' first, then `nodecode sandbox release --yes'" (bare :err)))
  (check (hs/mark-object home) "the mark stands")
  (def usage (nc "sandbox"))
  (check (= 2 (usage :code)))
  (check (= "nodecode: nodecode sandbox review | release [--yes]\n" (usage :err)) (usage :err))
  (def r (nc "sandbox" "release" "--yes"))
  (check (= 0 (r :code)) (r :err))
  (check (string/find "released: this home launches outside the jail again" (r :out)))
  (check (not (util/exists? (hs/mark-path home))) "the mark is gone")
  (check (not (util/exists? (util/path-join home "hub"))) "the hub cache is dropped")
  (check (nil? (hs/jailed-refusal home :loads true)) "the home launches again")
  (def h (nc "help" "sandbox"))
  (check (string/find "release --yes lifts the mark" (h :out))))

(finish)
