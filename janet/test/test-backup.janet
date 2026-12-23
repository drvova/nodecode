# test-backup.janet -- the profiles and the backups: a clone carries the
# settings and links what is shared, a soul is saved and taken out, a home
# goes out as an archive and comes back as a profile beside it, a backup is
# made as a job, listed, sent from its file, restored and deleted, and the
# command line's verbs agree.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/git)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/gateway)
(import /nodecode/api)
(import /nodecode/profiles)
(import /nodecode/backup)

(def root (scratch-home "backup"))
(def account (util/path-join root "account"))
(os/setenv "HOME" account)
(def home (util/path-join account ".nodecode"))
(util/mkdirp home)
(paths/set-home! home)
(write-config home {"general" {"default_model" {"provider" "mock" "model" "m1"}}
                    "channels" {"telegram" {"enabled" true}}})
(spit (util/path-join home "AGENTS.md") "rules\n")
(util/mkdirp (util/path-join home "secrets"))
(spit (util/path-join home "secrets" "k") "secret")
(spit (util/path-join home "auth.json") "{}")
(spit (util/path-join home "keybinds.json") "{}")
(util/mkdirp (util/path-join home "cells" "notes"))
(spit (util/path-join home "cells" "notes" "cell.jdn") "{:name \"notes\" :kind :knowledge}")
(util/mkdirp (util/path-join home "cells" "tool"))
(spit (util/path-join home "cells" "tool" "cell.jdn") "{:name \"tool\"}")
(util/mkdirp (util/path-join home "cells" (paths/identity-name)))
(spit (util/path-join home "cells" (paths/identity-name) "cell.jdn") "{:name \"layer\" :kind :layer}")

(def store-path (util/path-join home "history.jsonl"))
(def st (store/open store-path))
(put organism/state :store st)
(store/append st "s1" "session.created" {"title" "one"})

(defn raw [method target &opt body]
  (def q (string/find "?" target))
  (gateway/dispatch @{:method method :path (if q (string/slice target 0 q) target)
                      :query (if q (tabseq [kv :in (string/split "&" (string/slice target (inc q))) :let [[k v] (string/split "=" kv)]] k v) @{})
                      :headers @{} :body (if body (json/encode body) "")} true))

(defn link? [p] (= :link (os/lstat p :mode)))

(deftest "a settings clone carries the settings, links what is shared, leaves the layer and the channels"
  (def r (raw "POST" "/api/gateway/profiles" {"name" "work" "description" "the day job" "soul" "be brief"}))
  (check (= 200 (r :status)) (string/format "%j" (r :body)))
  (def text ((r :body) "text"))
  (check (string/find "created work at" text) text)
  (check (string/find "sharing" text) text)
  (check (string/find "no channels (a bot token belongs to one home)" text) text)
  (check (string/find "SOUL.md is saved" text) text)
  (def w (paths/profile-home "work"))
  (check (= "rules\n" (string (slurp (util/path-join w "AGENTS.md")))))
  (check (link? (util/path-join w "secrets")) "secrets are linked")
  (check (link? (util/path-join w "auth.json")) "credentials are linked")
  (check (link? (util/path-join w "cells" "notes")) "a knowledge cell is linked")
  (check (util/dir? (util/path-join w "cells" "tool")) "a cell folder is carried")
  (check (not (util/exists? (util/path-join w "cells" (paths/identity-name)))) "the layer stays")
  (check (not (util/exists? (util/path-join w "keybinds.json"))) "state stays")
  (check (nil? ((json/decode-jsonc (slurp (util/path-join w "config.jsonc"))) "channels")))
  (def rows ((r :body) "profiles"))
  (check (deep= @["default" "work"] (map |($ "name") rows)))
  (def row (rows 1))
  (check (= "settings" (row "clone")))
  (check (row "soul"))
  (check (= "the day job" (row "description")))
  (check ((rows 0) "current") "this home is the default one")
  (check (string/find "itself: it is never deleted" ((rows 0) "kept"))))

(deftest "a soul is read, saved and taken out"
  (def r (raw "GET" "/api/gateway/profiles/soul?name=work"))
  (check (= "be brief" ((r :body) "content")))
  (def saved (gateway/api "POST" "/api/gateway/profiles/soul" {"name" "work" "content" "  "}))
  (check (= "work's SOUL.md is taken out; its channels speak without one" (saved "text")))
  (check (not (saved "present")))
  (def again (gateway/api "POST" "/api/gateway/profiles/soul" {"name" "work" "content" ""}))
  (check (= "work has no SOUL.md" (again "text")))
  (def none (raw "GET" "/api/gateway/profiles/soul?name=wrok"))
  (check (= 400 (none :status)))
  (check (string/find "did you mean work" (get-in none [:body "error" "message"]))))

(deftest "use names the profile a bare launch boots"
  (def r (gateway/api "POST" "/api/gateway/profiles/use" {"name" "work"}))
  (check (string/find "work boots by default" (r "text")))
  (check (= "work" (paths/sticky-profile)))
  (gateway/api "POST" "/api/gateway/profiles/use" {"name" "default"})
  (check (nil? (paths/sticky-profile))))

(deftest "a home goes out as an archive and comes back as a profile"
  (def r (raw "GET" "/api/gateway/profiles/export?name=default"))
  (check (= 200 (r :status)))
  (def archive (util/path-join root "out.tar.gz"))
  (spit archive (r :body))
  # POSIX lists it with tar, which reads what the port writes; Windows (and
  # wine, which has no tar) with the reader the import uses.
  (def listing (if util/windows?
                 (string/join (map |($ :name) ((util/archive 'read-archive) (slurp archive))) "\n")
                 ((util/run ["tar" "-tzf" archive]) :out)))
  (check (string/find ".nodecode/AGENTS.md" listing))
  (check (string/find ".nodecode/cells/notes/cell.jdn" listing) "a linked knowledge cell rides by content")
  (check (not (string/find "auth.json" listing)) "an export carries no credentials")
  (check (not (string/find "history.jsonl" listing)) "nor the store")
  (check (= "copy" (profiles/import-archive archive :name "copy")))
  (check (util/file? (util/path-join (paths/profile-home "copy") "AGENTS.md")))
  (check (= archive (get (profiles/read-manifest (paths/profile-home "copy")) "imported_from")))
  (check (string/find "already exists" (try (profiles/import-archive archive :name "copy") ([e] e)))))

(deftest "a backup is a job: made, listed, sent from its file, restored, deleted"
  (def started (gateway/api "POST" "/api/gateway/backups" {}))
  (check (= "running" (get-in started ["job" "state"])))
  (check (wait-until |(not= "running" (get-in (gateway/api "GET" "/api/gateway/backups") ["job" "state"])) 20))
  (def listed (gateway/api "GET" "/api/gateway/backups"))
  (check (= "done" (get-in listed ["job" "state"])) (string/format "%j" (listed "job")))
  (def listed (gateway/api "GET" "/api/gateway/backups"))
  (def b (first (listed "backups")))
  (def name (b "name"))
  (check (peg/match ~(* "nodecode-default-" :d+ "-" :d+ "-" :d+ "-" :d+ ".tar.gz" -1) name) name)
  (check (= 1 (b "sessions")))
  (check (index-of "auth.json" (b "holds")) "a backup holds the keys")
  (check (index-of "history.jsonl" (b "holds")) "and the store")
  (check-mode (backup/backups-dir) 8r700)
  (check (string/find name (get-in listed ["job" "text"])))
  (def f (raw "GET" (string "/api/gateway/backups/file?name=" name)))
  (check (= (f :file) (util/path-join (backup/backups-dir) name)) "sent from its file")
  (check (= 400 ((raw "GET" "/api/gateway/backups/file?name=../x.tar.gz") :status)))
  (check (= 404 ((raw "GET" "/api/gateway/backups/file?name=nope.tar.gz") :status)))
  (check (= 409 ((raw "POST" "/api/gateway/backups/restore" {"name" name "profile" "work"}) :status)))
  (gateway/api "POST" "/api/gateway/backups/restore" {"name" name "profile" "back"})
  (check (wait-until |(= "done" (get-in (gateway/api "GET" "/api/gateway/backups") ["job" "state"])) 20))
  (def back (paths/profile-home "back"))
  (check (util/file? (util/path-join back "auth.json")) "a restore brings the keys back")
  (check (string/find "session.created" (slurp (util/path-join back "history.jsonl"))) "and the store")
  (def gone (raw "DELETE" (string "/api/gateway/backups?name=" name)))
  (check (empty? ((gone :body) "backups"))))

(deftest "a profile is deleted, never the one running"
  (check (= 400 ((raw "DELETE" "/api/gateway/profiles?name=default") :status)))
  (def r (raw "DELETE" "/api/gateway/profiles?name=copy"))
  (check (= "deleted copy: its whole home is gone" ((r :body) "text")))
  (check (not (util/exists? (paths/profile-home "copy")))))

(deftest "the command line's verbs"
  (def env (merge (os/environ) {"HOME" account "NODECODE_HOME" home}))
  (defn run [& words] (util/run [;(bin) "profile" ;words] :env env))
  (def l (run "list"))
  (check (string/find "* default" (l :out)) (l :err))
  (check (string/find "work" (l :out)))
  (def c (run "create" "lab" "--blank" "--description" "scratch"))
  (check (zero? (c :code)) (c :err))
  (check (= "none" (get (profiles/read-manifest (paths/profile-home "lab")) "clone")))
  (def e (run "export" "work" (util/path-join root "w.tar.gz")))
  (check (zero? (e :code)) (e :err))
  (def i (run "import" (util/path-join root "w.tar.gz") "--name" "work2"))
  (check (string/find "imported work2 from " (i :out)) (i :err))
  (check (= 1 ((run "delete" "lab") :code)) "delete asks for --yes")
  (check (zero? ((run "delete" "lab" "--yes") :code))))


(deftest "a distribution installs from a git repository and its update pulls"
  (def src (util/path-join root "dist-src"))
  (def bare (util/path-join root "dist.git"))
  (each d [src bare] (util/rm-rf d))
  (util/mkdirp src)
  (defn git [dir & args]
    (def r (util/run ["git" "-C" dir "-c" "user.name=t" "-c" "user.email=t@t" "-c" "init.defaultBranch=main" ;args]))
    (unless (zero? (r :code)) (error (r :err)))
    r)
  (git src "init" "-q")
  (spit (util/path-join src "profile.jsonc") "{\"name\": \"dist\", \"description\": \"a distribution\"}\n")
  (spit (util/path-join src "AGENTS.md") "one\n")
  (spit (util/path-join src "SOUL.md") "soul\n")
  (git src "add" "-A")
  (git src "commit" "-q" "-m" "one")
  (git root "clone" "-q" "--bare" src bare)
  (def url (string "file://" bare))
  (def said (profiles/profile-command ["install" url]))
  (check (= (string "installed dist from " url "; `nodecode -p dist' runs it, `profile update dist' pulls it") said) said)
  (def dhome (paths/profile-home "dist"))
  (check (= "one\n" (util/slurp-or (util/path-join dhome "AGENTS.md"))) "the distribution's files")
  (check (= url (get (json/decode (slurp (util/path-join dhome "distribution.json"))) "source")) "the remote stamped beside")
  (def exclude (slurp (util/path-join dhome ".git" "info" "exclude")))
  (check (and (string/find "/history.jsonl*\n" exclude) (string/find "/cells\n" exclude)
              (string/find "/auth.json\n" exclude) (not (string/find "/profiles\n" exclude))) exclude)
  (check (string/find "already exists" (try (profiles/profile-command ["install" url]) ([e] (string e)))) "a name taken")
  (check (= "dist: up to date" (profiles/profile-command ["update" "dist"])) "nothing new")
  # A new commit upstream; the operator's edit rides over the top.
  (spit (util/path-join src "AGENTS.md") "two\n")
  (git src "commit" "-q" "-am" "two")
  (git src "push" "-q" bare "HEAD:main")
  (spit (util/path-join dhome "SOUL.md") "mine\n")
  (spit (util/path-join dhome "history.jsonl") "{}\n")
  (def pulled (profiles/profile-command ["update" "dist"]))
  (check (string/has-prefix? "dist: " pulled) pulled)
  (check (= "two\n" (util/slurp-or (util/path-join dhome "AGENTS.md"))) "pulled")
  (check (= "mine\n" (util/slurp-or (util/path-join dhome "SOUL.md"))) "the edit kept")
  (check (= "{}\n" (util/slurp-or (util/path-join dhome "history.jsonl"))) "the store untouched")
  (check (string/find "was not installed from a distribution"
                      (try (profiles/profile-command ["update" "work"]) ([e] (string e)))))
  # A repository carrying a symbolic link is refused, and nothing is left.
  (os/symlink "AGENTS.md" (util/path-join src "link"))
  (git src "add" "-A")
  (git src "commit" "-q" "-m" "link")
  (git src "push" "-q" bare "HEAD:main")
  (def refused (try (profiles/profile-command ["install" url "--name" "linked"]) ([e] (string e))))
  (check (string/find "carries symbolic link (" refused) refused)
  (check (string/find "); a distribution may not" refused) refused)
  (check (not (util/exists? (paths/profile-home "linked"))))
  (check (string/find "install URL" (profiles/profile-command ["help"])) "help names it")
  (check (string/find "Run \"nodecode profile help install\""
                      (get (try (profiles/profile-command ["install"]) ([e] e)) :usage "")) "install needs a URL"))

(deftest "a repository asked for in a shell never has git ask on its terminal, and one not readable is refused in words"
  # A `git' that writes down what it was told about asking, and fails as
  # git does on a private repository when it may not ask.
  (def bin (util/path-join root "fake-bin"))
  (def seen (util/path-join root "git-asked"))
  (util/mkdirp bin)
  (spit (util/path-join bin "git")
        (string "#!/bin/sh\ncase \"$*\" in *config*) exit 1;; esac\n"
                "echo \"$GIT_TERMINAL_PROMPT|$GIT_SSH_COMMAND\" > " seen "\n"
                "echo \"fatal: could not read Username for 'http://h.test:81': terminal prompts disabled\" >&2\nexit 128\n"))
  (os/chmod (util/path-join bin "git") 8r755)
  (def was (tabseq [k :in ["PATH" "GIT_TERMINAL_PROMPT" "GIT_SSH_COMMAND" "GIT_SSH"]] k (os/getenv k)))
  (defn asked [url & named] (util/rm-rf seen)
    (def e (try (do (profiles/profile-command ["install" url] ;named) "installed") ([e] (string e))))
    [e (string/trim (or (util/slurp-or seen) "never run"))])
  (defer (eachp [k v] was (os/setenv k v))
    (os/setenv "PATH" (string bin ":" (was "PATH")))
    (each k ["GIT_TERMINAL_PROMPT" "GIT_SSH_COMMAND" "GIT_SSH"] (os/setenv k nil))
    (def [e told] (asked "http://h.test:81/x/y.git" :command "/profile"))
    (check (= "0|ssh -oBatchMode=yes" told) told)
    (check (= "could not read http://h.test:81/x/y.git: no such repository, or it is private" e) e)
    # The operator's own ssh command is kept, its asking alone taken away.
    (os/setenv "GIT_SSH_COMMAND" "ssh -i /k/id")
    (check (= "0|ssh -i /k/id -oBatchMode=yes" (get (asked "git@h.test:x/y.git" :command "/profile") 1)))
    # The command line has the terminal to itself: git may ask there.
    (os/setenv "GIT_SSH_COMMAND" nil)
    (check (= "|" (get (asked "http://h.test:81/x/y.git") 1)) "the command line's git asks as git does")))

(deftest "why a remote could not be read is said for its reader"
  (each [url err want]
    [["http://127.0.0.1:81/x" "fatal: unable to access 'http://127.0.0.1:81/x/': Failed to connect" "127.0.0.1:81 could not be reached"]
     ["git@h.test:x/y.git" "ssh: Could not resolve hostname h.test: Name or service not known" "h.test could not be reached"]
     ["ssh://git@h.test/x" "git@h.test: Permission denied (publickey)." "no such repository, or it is private"]
     ["git@h.test:x/y.git" "Host key verification failed.\nfatal: Could not read from remote repository."
      "ssh does not know h.test yet: connect to it once with ssh in a terminal and accept its key"]
     ["/no/such" "fatal: repository '/no/such' does not exist" nil]]
    (check (= want (git/unread-reason url err)) (string/format "%s: %j" url (git/unread-reason url err)))))

(deftest "a distribution's address is read as /import reads a repository's, and text that names none is refused in words"
  # A `git' that writes down what it was asked to clone, and fails.
  (def bin (util/path-join root "address-bin"))
  (def seen (util/path-join root "git-cloned"))
  (util/mkdirp bin)
  (spit (util/path-join bin "git")
        (string "#!/bin/sh\ncase \"$*\" in *config*) exit 1;; esac\n"
                "echo \"$5\" > " seen "\necho 'fatal: stopped here' >&2\nexit 128\n"))
  (os/chmod (util/path-join bin "git") 8r755)
  (def path (os/getenv "PATH"))
  (defn install [address]
    (when (util/exists? seen) (os/rm seen))
    (def e (try (do (profiles/profile-command ["install" address] :command "/profile") "installed") ([e] (string e))))
    [(util/trim (or (util/slurp-or seen) "")) e])
  (defer (os/setenv "PATH" path)
    (os/setenv "PATH" (string bin ":" path))
    (each [typed url] [["github.com/foo/bar" "https://github.com/foo/bar"]
                       ["www.github.com/foo/bar" "https://github.com/foo/bar"]
                       ["foo/bar" "https://github.com/foo/bar"]
                       ["github:foo/bar" "https://github.com/foo/bar"]
                       ["https://github.com/foo/bar?tab=readme" "https://github.com/foo/bar"]
                       # Read as they are: a group's repository, another server's, an SSH key's, a folder's.
                       ["https://gitlab.com/group/sub/repo" "https://gitlab.com/group/sub/repo"]
                       ["https://h.test/x/y.git" "https://h.test/x/y.git"]
                       ["git@github.com:foo/bar.git" "git@github.com:foo/bar.git"]
                       ["work:foo/bar.git" "work:foo/bar.git"]
                       [root root]]
      (def [cloned e] (install typed))
      (check (= url cloned) (string/format "%s: %j %s" typed cloned e)))
    (each typed ["nope" "./nope" "a/b/c"]
      (check (deep= ["" (string "no repository at “" typed "”: install takes https://HOST/OWNER/REPO, OWNER/REPO or a folder")] (install typed))
             (string/format "%j" (install typed))))
    (def typed "https://github.com/foo/bar/tree/main")
    (check (deep= ["" (string "“" typed "” names one branch or folder of a repository: install takes a whole one, https://github.com/foo/bar")]
                  (install typed))
           (string/format "%j" (install typed)))))

(deftest "an ssh address where no ssh is installed is said so, not that the repository is missing"
  (each err ["ssh -oBatchMode=yes: 1: ssh: not found\nfatal: Could not read from remote repository."
             "bash: line 1: ssh: command not found\nfatal: Could not read from remote repository."
             "error: cannot run ssh: No such file or directory\nfatal: unable to fork"]
    (check (= "ssh is not installed here: use the repository's https:// address" (git/unread-reason "git@example.org:foo/bar.git" err))
           (string/format "%j" (git/unread-reason "git@example.org:foo/bar.git" err)))))

(defn- job-ended []
  (wait-until |(not= "running" (get-in (backup/backups-json) ["job" "state"])) 60)
  ((backup/backups-json) "job"))

(deftest "a backup holds all a person made in this home, names what it leaves out, and comes back as it was"
  (each [f text] [["cron/jobs.json" "[{\"id\":\"j1\"}]"] ["channels/telegram.heard" "42"] ["mcp/oauth.json" "{}"] ["memory/m.md" "note"]
                  ["drafts/d" "half"] ["a-file-of-mine" "x"] ["operator-token" "t"] ["nodecode.log" "l"] ["snapshots/s/image" "i"]
                  ["link/state.json" "{}"] ["release.json" "{}"] ["sandbox/jailed.json" "{}"] ["sandbox/tmp/t" "t"]]
    (util/mkdirp (util/dirname (util/path-join home f)))
    (spit (util/path-join home f) text))
  (util/owner-only! (util/path-join home "secrets" "k") 8r600)
  (util/owner-only! home 8r700)
  # The log's last line is still being written as the packing starts.
  (def f (file/open store-path :ab))
  (file/write f `{"seq":2,"type":"turn.sta`)
  (file/close f)
  (gateway/api "POST" "/api/gateway/backups" {})
  (check (organism/state :job-running) "an organism its shells left ends only after it")
  (check (= "done" ((job-ended) "state")) (string/format "%j" ((backup/backups-json) "job")))
  (check (nil? (organism/state :job-running)))
  (def b (first (backup/backups)))
  (def archive (util/path-join (backup/backups-dir) (b "name")))
  (check-mode archive 8r600)
  (def names (map |($ :name) ((util/archive 'read-archive) (slurp archive))))
  (each f ["cron/jobs.json" "channels/telegram.heard" "mcp/oauth.json" "memory/m.md" "drafts/d" "a-file-of-mine" "sandbox/jailed.json" "auth.json"]
    (check (index-of (string ".nodecode/" f) names) (string f " is in it")))
  (each f ["operator-token" "nodecode.log" "link" "release.json" "snapshots" "backups" "profiles" "sandbox/tmp"]
    (check (index-of f (b "left_out")) (string f " is named as left out: " (string/format "%j" (b "left_out"))))
    (check (not (some |(string/has-prefix? (string ".nodecode/" f) $) names)) (string f " is not in it")))
  (gateway/api "POST" "/api/gateway/backups/restore" {"name" (b "name") "profile" "whole"})
  (check (= "done" ((job-ended) "state")) (string/format "%j" ((backup/backups-json) "job")))
  (def back (paths/profile-home "whole"))
  (check (= "[{\"id\":\"j1\"}]" (string (slurp (util/path-join back "cron" "jobs.json")))) "the cron job comes back")
  (check (string/has-suffix? "}\n" (slurp (util/path-join back "history.jsonl"))) "the log ends on a whole line")
  (check-mode (util/path-join back "secrets" "k") 8r600)
  (check-mode back 8r700)
  (check (not (some |(string/has-suffix? ".making" $) [;(util/list-dir (paths/profiles-dir)) ;(util/list-dir (backup/backups-dir))]))
         "nothing half made is left"))

(deftest "a backup and a restore leave the event loop free"
  # Four files of bytes that do not compress: a second and more of packing.
  (util/mkdirp (util/path-join home "big"))
  (for i 0 4 (spit (util/path-join home "big" (string i)) (os/cryptorand 1500000)))
  (var worst 0)
  (var stop nil)
  (def watch (ev/go (fn [] (var t (os/clock :monotonic))
                      (while (not stop)
                        (ev/sleep 0.005)
                        (def now (os/clock :monotonic))
                        (set worst (max worst (- now t)))
                        (set t now)))))
  (defn longest [what]
    (check (= "done" ((job-ended) "state")) (string/format "%s: %j" what ((backup/backups-json) "job")))
    (check (< worst 0.2) (string/format "%s: the loop waited %.0f ms" what (* 1000 worst)))
    (set worst 0))
  (ev/sleep 1.1) # a backup is named by its second
  (set worst 0)
  (gateway/api "POST" "/api/gateway/backups" {})
  (longest "the backup")
  (gateway/api "POST" "/api/gateway/backups/restore" {"name" ((first (backup/backups)) "name") "profile" "big"})
  (longest "the restore")
  (set stop true))

(deftest "a start clears what a backup stopped halfway left"
  (def old (util/path-join (backup/backups-dir) ".nodecode-nodecode-default-2026-01-02-030405.tar.gz.making"))
  (util/mkdirp (util/path-join old ".nodecode"))
  (spit (util/path-join old ".nodecode" "history.jsonl") "all of it")
  (backup/install!)
  (check (not (util/exists? old)))
  (check (not (empty? (backup/backups))) "the backups stay"))

(finish)
