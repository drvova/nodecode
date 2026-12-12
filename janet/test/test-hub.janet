# test-hub.janet -- the cells hub client: an index read and checked, the
# community's less Nodecode's names, the kept copy standing in when the
# index cannot be read, an entry installed by name at its pinned commit, a
# Common Lisp folder refused by name, and the route the /cells Hub tab reads.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/cells)
(import /nodecode/gateway)
(import /nodecode/api)
(import /nodecode/hub)
(import /test/http-mock)

(def home (scratch-home "hub"))
(paths/set-home! home)

# A repository the hub points at, reached at https://hub.test/ through git's
# own URL rewriting: nothing leaves the machine.
(def repo (util/path-join home "repo"))
(util/mkdirp (util/path-join repo "janet-notes"))
(util/mkdirp (util/path-join repo "lisp-tool"))
(spit (util/path-join repo "janet-notes" "cell.jdn") "{:name \"janet-notes\" :description \"notes\" :kind :library :entry []}")
(spit (util/path-join repo "lisp-tool" "lisp-tool.asd") "(defsystem \"lisp-tool\")")
(defn git [& args] (util/run ["git" "-C" repo ;args]))
(git "init" "-q")
(git "-c" "user.name=t" "-c" "user.email=t@t" "add" "-A")
(git "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "-m" "one")
(def commit (util/trim ((git "rev-parse" "HEAD") :out)))
(os/setenv "GIT_CONFIG_COUNT" "1")
(os/setenv "GIT_CONFIG_KEY_0" (string "url.file://" repo ".insteadOf"))
(os/setenv "GIT_CONFIG_VALUE_0" "https://hub.test/cells")

(defn entry [name path &opt extra]
  (merge {"name" name "git" "https://hub.test/cells" "commit" commit "path" path "description" (string name " for you")}
         (or extra {})))

(var own {"format" 1 "cells" [(entry "janet-notes" "janet-notes")
                               (entry "lisp-tool" "lisp-tool")
                               (entry "elsewhere-only" "x" {"platforms" [(if (= "windows" hub/platform) "linux" "windows")]})
                               (entry "web" "web")]})
(var theirs {"format" 1 "cells" [(entry "janet-notes" "janet-notes" {"description" "a community copy"})
                                  (entry "theirs" "janet-notes")]})
(var down false)
(def server (http-mock/start (fn [req]
                               (cond down [503 "down"]
                                     (= (req :path) "/own.json") [200 own]
                                     [200 theirs]))))
(os/setenv "NODECODE_HUB_INDEX" (string (server :url) "/own.json"))
(os/setenv "NODECODE_COMMUNITY_INDEX" (string (server :url) "/community.json"))

(deftest "an index is read, checked and merged"
  (def [offers stale failed] (hub/hub-cells))
  (check (deep= @["janet-notes" "lisp-tool" "theirs"] (map |($ :name) offers))
         "another platform's entry and a shipped name are left out")
  (check (= "hub" ((hub/find-offer "janet-notes" offers) :index)) "Nodecode's name is never the community's")
  (check (= "janet-notes for you" ((hub/find-offer "janet-notes" offers) :description)))
  (check (= "community" ((hub/find-offer "theirs" offers) :index)))
  (check (and (nil? stale) (nil? failed))))

(deftest "an index that breaks the format is refused whole, by name"
  (defn refusal [cells] (try (hub/read-index (json/encode {"format" 1 "cells" cells}) "hub") ([e] e)))
  (check (string/find "commit is a full 40-hex id" (refusal [(entry "a" "a" {"commit" "main"})])))
  (check (string/find "git is an https:// URL" (refusal [(entry "a" "a" {"git" "http://x"})])))
  (check (string/find "path is a folder inside the repository" (refusal [(entry "a" "../up")])))
  (check (string/find "a name is a-z" (refusal [(entry "A b" "a")])))
  (check (string/find "not format 1" (try (hub/read-index "{\"format\":2}" "hub") ([e] e)))))

(deftest "the kept copy stands in when an index cannot be read"
  (set down true)
  (def [offers stale] (hub/hub-cells))
  (check (= 3 (length offers)))
  (check (string/find "answered 503" stale) stale)
  (def answer (gateway/api "GET" "/api/gateway/cells/hub"))
  (check (answer "stale"))
  (set down false))

(deftest "an entry installs by name at its pin; a Common Lisp folder is refused"
  (def rec (cells/install "janet-notes"))
  (check (= "janet-notes" (rec :name)))
  (def dir (util/path-join (paths/cells-dir) "janet-notes"))
  (check (util/file? (util/path-join dir "cell.jdn")))
  (check (deep= [ "https://hub.test/cells" commit "janet-notes"] (hub/marker "janet-notes")))
  (check (empty? (filter |(string/has-prefix? ".hub-" $) (util/list-dir (paths/cells-dir)))) "no staging is left")
  (def lisp (try (cells/install "lisp-tool") ([e] e)))
  (check (string/find "Common Lisp organism (no cell.jdn)" lisp) lisp)
  (check (not (util/exists? (util/path-join (paths/cells-dir) "lisp-tool"))))
  (check (string/find "is shipped or on the hub" (try (cells/install "nothing-here") ([e] e))))
  (check (string/find "is pinned at" (try (hub/install "theirs" :commit (string/repeat "0" 40)) ([e] e))))
  (def row (find |(= "janet-notes" ($ "name")) ((gateway/api "GET" "/api/gateway/cells") "cells")))
  (check (= "hub" (row "source")))
  (check (= commit (row "commit"))))

(deftest "the route the Hub tab reads"
  (def answer (gateway/api "GET" "/api/gateway/cells/hub"))
  (check (= (string (server :url) "/own.json") (answer "url")))
  (def rows (answer "cells"))
  (check (= 3 (length rows)))
  (check ((find |(= "janet-notes" ($ "name")) rows) "on") "an installed entry is on")
  (check (= "hub" ((first rows) "source")))
  (os/setenv "NODECODE_HUB_INDEX" "http://127.0.0.1:1/none.json")
  # An empty variable reads as no index; Windows holds no empty variable
  # (setting one to "" removes it, and the default index is read), so there
  # the community index is a port nothing answers on, unread alike.
  (os/setenv "NODECODE_COMMUNITY_INDEX" (if util/windows? "http://127.0.0.1:1/none.json" ""))
  (def failed (gateway/api "GET" "/api/gateway/cells/hub"))
  (check (string/find "could not be read" (failed "error")))
  (check (empty? (failed "cells"))))

((server :close))
(finish)
