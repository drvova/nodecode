# test-update.janet -- releases from a local stand-in host: labels and the
# platform, the channel's pointer, staging (sha256 checked, a missing
# sidecar refused, an executable that does not answer taken away), linking
# `current' with its rollback, the hold, the change list, the verb's words
# from a build outside an install, and `nodecode update' end to end from an
# installed layout.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/config)
(import /nodecode/client)
(import /nodecode/update)
(import /test/http-mock)
(import /nodecode/archive)
(use /test/stored-zip)

(def home (scratch-home "update"))
(def root (util/path-join home "account"))
(util/mkdirp root)
(os/setenv "HOME" root)
(def built (first (bin)))
(def platform (update/release-platform))

# The host: a pointer per channel, an archive and its sidecar per release.
(def host-dir (util/path-join home "host"))
(util/mkdirp host-dir)
(def server
  (http-mock/start
    (fn [req]
      (def f (util/path-join host-dir (string/slice (req :path) 1)))
      (if (util/file? f) [200 (slurp f)] [404 "no such file"]))))
(os/setenv "NODECODE_BASE_URL" (server :url))
(write-config home {})
(config/invalidate)

(defn publish
  "Lay release LBL out on the host: an archive carrying EXE (a file to copy,
  else the text of a script), its sidecar unless SIDECAR is false, or the
  digest SIDECAR names."
  [lbl exe &opt sidecar]
  (def name (string "nodecode-" lbl "-" platform))
  (def work (util/path-join home "work" name))
  (util/mkdirp work)
  (def dest (util/path-join work "nodecode"))
  (if (util/file? exe)
    (spit dest (slurp exe))
    (spit dest exe))
  (os/chmod dest 8r755)
  (def archive (util/path-join host-dir (string name ".tar.gz")))
  (util/run ["tar" "-czf" archive "-C" (util/path-join home "work") name])
  (cond
    (= sidecar false) (when (util/exists? (string archive ".sha256")) (os/rm (string archive ".sha256")))
    (spit (string archive ".sha256") (string (or sidecar (util/sha256-hex (slurp archive))) "  " name ".tar.gz\n"))))

(defn point [channel lbl] (spit (util/path-join host-dir (string channel "-" platform)) (string lbl "\n")))

(defn failure [f] (try (do (f) nil) ([e] (update/refusal-text e))))

(deftest "labels and the platform"
  (check (string/has-suffix? "-janet" platform))
  (check (= "e4cfdd109" (update/version-label "0.0.1+e4cfdd109")))
  (check (update/release-label? "aaaa111"))
  (check (not (update/release-label? ".hidden")))
  (check (not (update/release-label? "a/b")))
  (check (not (update/release-label? ""))))

(deftest "a build outside an install says how it is updated"
  (def [text code] (update/update-text []))
  (check (= 0 code))
  (check (string/find "a build from source" text))
  (check (string/find "jpm build" text))
  (def [t2 c2] (update/update-text ["--bogus"]))
  (check (and (= 2 c2) (= "update takes VERSION and --check, not --bogus" t2)))
  (check (= 2 ((update/update-text ["a" "b"]) 1)) "one VERSION at most")
  (check (string/find "Move this home" ((update/update-text ["--help"]) 0))))

(deftest "a release stages from its archive, unpacked in process"
  # Windows' .zip and POSIX's .tar.gz alike, made here: no tar or zip runs.
  (def lbl "fafa999")
  (def name (string "nodecode-" lbl "-" platform))
  (def exe (string name "/" update/exe-name))
  (def archive-file (util/path-join host-dir (string name (if util/windows? ".zip" ".tar.gz"))))
  (spit archive-file
        (if util/windows?
          (stored-zip [[(string name "/") ""] [exe (slurp built)]])
          (archive/gzip (archive/write-tar [@{:name name :type :dir :mode 8r755}
                                            @{:name exe :type :file :mode 8r755 :data (slurp built)}]))))
  (spit (string archive-file ".sha256") (string (util/sha256-hex (slurp archive-file)) "  x\n"))
  # From the folder (file://): under wine the stand-in HTTP host does not
  # carry an executable's 13 MB whole.
  (os/setenv "NODECODE_BASE_URL" (string "file://" host-dir))
  (defer (os/setenv "NODECODE_BASE_URL" (server :url))
    (def target (try (update/stage-release lbl) ([e] (update/refusal-text e))))
    (check (util/dir? target) (string "the release stages: " target))
    (check (util/file? (util/path-join target update/exe-name)) "the executable is laid out")
    (check (string/has-prefix? "nodecode " (util/slurp-or (util/path-join target "version"))) "and answers")
    (check-mode (util/path-join target update/exe-name) 8r755 "its mode is kept")
    (spit archive-file (string/slice (slurp archive-file) 0 -100))
    (spit (string archive-file ".sha256") (string (util/sha256-hex (slurp archive-file)) "  x\n"))
    (util/rm-rf target)
    (check (string/find "did not unpack" (failure |(update/stage-release lbl))) "an archive cut short is refused")
    (check (not (util/exists? target)) "and nothing is laid out")))

# An installed layout: <home>/rel/<label>/nodecode, `current' naming it, and
# this process standing in for the executable inside it.  The layout below is
# POSIX's (a symbolic link, tarballs, sh scripts for builds); Windows' (a
# junction, .zip releases) is test-windows'.
(when (not-on-windows "the installed layout's tests"
                      "they lay out POSIX's release layout (os/symlink, sh scripts); test-windows covers Windows' junction layout")
  (finish))
(def rel (util/path-join home "rel"))
(defn lay-out [lbl exe]
  (def d (util/path-join rel lbl))
  (util/mkdirp d)
  (spit (util/path-join d "nodecode") (if (util/file? exe) (slurp exe) exe))
  (os/chmod (util/path-join d "nodecode") 8r755))
(lay-out "aaaa111" built)
(os/symlink "aaaa111" (util/path-join rel "current"))
(set client/self-argv [(util/path-join rel "aaaa111" "nodecode")])

(deftest "an installed layout is found"
  (check (update/installed-build?))
  (check (= rel (update/release-directory)))
  (check (= "aaaa111" (update/effective-label)))
  (check (= "aaaa111" (update/current-label)))
  (check (= "auto" ((update/update-settings) :mode)) "an installed build updates by itself")
  (check (= (server :url) (update/release-url))))

(publish "bbbb222" built)
(point "stable" "bbbb222")

(deftest "the channel's pointer names the latest release"
  (check (deep= ["bbbb222" nil] (update/latest-release "stable")))
  (def [lbl why] (update/latest-release "beta"))
  (check (and (nil? lbl) (string/find "HTTP 404" why))))

(deftest "--check stages without linking"
  (def [text code] (update/update-text ["--check"]))
  (check (= 0 code) text)
  (check (= "bbbb222 is staged, nothing runs it yet: a new executable, which runs whole from the next launch" text))
  (check (util/file? (util/path-join rel "bbbb222" "nodecode")))
  (check (string/has-prefix? "nodecode " (slurp (util/path-join rel "bbbb222" "version"))) "the probe's answer is kept")
  (check (= "aaaa111" (update/current-label)) "current is untouched"))

(deftest "update links the latest for the next launch"
  (def [text code] (update/update-text []))
  (check (= 0 code) text)
  (check (string/has-prefix? (string "updated to " (built-version) " (bbbb222)") text) text)
  (check (= "bbbb222" (update/current-label)))
  (check (nil? (update/held-release))))

(deftest "a VERSION holds the home there; a bare update lifts it"
  (def [text code] (update/update-text ["bbbb222"]))
  (check (= 0 code) text)
  (check (= (string (built-version) " (bbbb222) is installed already: the next launch runs it") text) text)
  (check (= "bbbb222" (update/held-release)))
  (check (= "already at aaaa111" ((update/update-text ["aaaa111"]) 0)) "the release this runs is no move")
  (update/update-text [])
  (check (= "bbbb222" (update/current-label)))
  (check (nil? (update/held-release))))

(deftest "a digest that does not match, or none, is refused"
  (publish "cccc333" "#!/bin/sh\necho nodecode 1\n" (string/repeat "0" 64))
  (def e (failure |(update/stage-release "cccc333")))
  (check (string/find "sha256 mismatch: expected 0000" e) e)
  (check (not (util/exists? (util/path-join rel "cccc333"))))
  (publish "cccc333" "#!/bin/sh\necho nodecode 1\n" false)
  (def e2 (failure |(update/stage-release "cccc333")))
  (check (string/find "no sha256 is published for" e2) e2)
  (check (string/find "a release nothing vouches for is not installed" e2))
  (def e3 (failure |(update/stage-release "dddd444")))
  (check (string/find "download failed" e3) e3))

(deftest "an executable that does not answer is taken away"
  (publish "eeee555" "#!/bin/sh\necho broken >&2\nexit 3\n")
  (def e (failure |(update/stage-release "eeee555")))
  (check (string/find "the staged executable did not answer: broken" e) e)
  (check (not (util/exists? (util/path-join rel "eeee555")))))

(deftest "a link to an executable that does not answer is moved back"
  (lay-out "ffff666" "#!/bin/sh\nexit 1\n")
  (def e (failure |(update/link-release "ffff666")))
  (check (string/find "linking ffff666 failed: the executable did not answer" e) e)
  (check (string/find "current is bbbb222 again" e))
  (check (= "bbbb222" (update/current-label))))

(deftest "the change list says what moved"
  (spit (util/path-join host-dir "changes-bbbb222") "bbbb222 fix the thing\n9999aaa\naaaa111 older\n")
  (check (= :forward (update/release-direction "aaaa111" "bbbb222")))
  (check (deep= [["fix the thing"] 0] (update/release-changes "aaaa111" "bbbb222")))
  (check (string/find "- fix the thing" (update/release-note "aaaa111" "bbbb222"))))

(deftest "a release host off https is not asked"
  (check (deep= [nil "a release host is https:// or a folder (file://)"] (update/release-fetch "http://example.com/x")))
  (spit (util/path-join home "pointer") "abc1234\n")
  (check (= "abc1234\n" ((update/release-fetch (string "file://" (util/path-join home "pointer"))) 0))))

(deftest "a release fetch follows a redirect, as GitHub's downloads answer"
  (var hop-url nil)
  (def hops
    (http-mock/start
      (fn [req]
        (case (req :path)
          "/latest/download/stable-x" [302 "" {"location" "/storage/one"}]
          "/storage/one" [307 "" {"location" (string hop-url "/storage/two")}]
          "/storage/two" [200 "abc1234\n"]
          "/loop" [302 "" {"location" "/loop"}]
          "/away" [302 "" {"location" "http://example.com/x"}]
          [404 "no such file"]))))
  (set hop-url (hops :url))
  (defer ((hops :close))
    (check (deep= ["abc1234\n" nil] (update/release-fetch (string (hops :url) "/latest/download/stable-x")))
           "a path, then a whole URL, each followed")
    (def [_ why] (update/release-fetch (string (hops :url) "/loop")))
    (check (string/find "too often" why) "a redirect loop ends")
    (def [_ why2] (update/release-fetch (string (hops :url) "/away")))
    (check (string/find "redirected to a host no release is fetched from" why2) "never to plain http off this machine")))

(deftest "a home installed from GitHub's releases polls: no feed"
  (os/setenv "NODECODE_BASE_URL" "https://github.com/someone/nodecode/releases/latest/download")
  (defer (os/setenv "NODECODE_BASE_URL" (server :url))
    (def s (update/update-settings))
    (check (= "off" (s :feed)) "GitHub serves no release feed")
    (check (= 30 (s :minutes)) "so the poller looks every half hour")
    (check (= "https://github.com/someone/nodecode/releases/latest/download" (s :url)))))

(deftest "nodecode update from the installed executable"
  (publish "cccc333" built)
  (point "stable" "cccc333")
  (def exe (util/path-join rel "bbbb222" "nodecode"))
  (def r (util/run [exe "update"] :env (merge (os/environ) {"NODECODE_HOME" home "HOME" root
                                                          "NODECODE_BASE_URL" (server :url)
                                                          "NODECODE_MODELS_CATALOG_URL" ""})))
  (check (= 0 (r :code)) (r :err))
  (check (string/has-prefix? (string "updated to " (built-version) " (cccc333)") (r :out)) (r :out))
  (check (= "cccc333" (update/current-label))))

(deftest "install.sh lays a release out the way the update reads it"
  (unless (= :windows (os/which))
    (publish "dddd444" built)
    (point "stable" "dddd444")
    (def account (util/path-join home "installer-account"))
    (def env (merge (os/environ) {"HOME" account "NODECODE_BASE_URL" (string "file://" host-dir)}))
    (def script (util/path-join (os/cwd) "tools" "install.sh"))
    (def r (util/run ["sh" script] :env env))
    (check (= 0 (r :code)) (r :err))
    (def at (util/path-join account ".local" "share" "nodecode"))
    (check (= "dddd444" (os/readlink (util/path-join at "current"))) "current names the label")
    (check (string/has-prefix? (string "nodecode " (built-version)) (util/slurp-or (util/path-join at "dddd444" "version"))))
    (check (= (string "file://" host-dir "\n") (util/slurp-or (util/path-join at "base-url"))) "the host it came from")
    (def launcher (util/path-join account ".local" "bin" "nodecode"))
    (check (= (util/path-join at "current" "nodecode") (os/readlink launcher)) "the launcher link")
    (def again (util/run ["sh" script] :env env))
    (check (string/find "already laid out" (again :out)) "a second run downloads nothing")
    (spit (util/path-join host-dir (string "nodecode-eeee777-" platform ".tar.gz.sha256")) "00  x\n")
    (spit (util/path-join host-dir (string "nodecode-eeee777-" platform ".tar.gz")) "not it")
    (point "stable" "eeee777")
    (def bad (util/run ["sh" script] :env env))
    (check (not= 0 (bad :code)) "a mismatched archive is refused")
    (check (string/find "sha256 mismatch" (bad :err)) (bad :err))
    (check (= "dddd444" (os/readlink (util/path-join at "current"))) "and current stays")))

((server :close))
(finish)
