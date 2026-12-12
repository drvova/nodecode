# update.janet -- a published release reaches this home.
#
# SPDX-License-Identifier: MIT
#
# Upstream: organism/update.lisp (the policy) over tools/install/install.sh
# (the layout).  The layout is the installer's: <release-dir>/<label>/
# beside a `current' link, ~/.local/share/nodecode/ unless this executable
# runs from such a layout.  What runs here:
#
#   find    the channel pointer <url>/<channel>-<platform> names a label
#   stage   nodecode-<label>-<platform>.tar.gz is fetched, checked against
#           the sha256 its sidecar publishes (no sidecar, no install),
#           unpacked beside the others and probed where it lies; `current'
#           does not move
#   link    `current' moves to the label in one rename, the executable it
#           now names is probed, and a link to a release that does not
#           answer is moved back to the one it named before
#   prune   every older release goes but the one `current' names, the one
#           it named before, one laid out within the hour and any a process
#           runs from
#
# On Windows the layout is install.ps1's: releases are zips
# (nodecode-<label>-<platform>.zip, unpacked by the tar.exe Windows ships)
# under a `current' junction (sys/junction-create), which a link replaces
# as install.ps1's Set-Current does -- removed, made again, retried while
# another install holds it -- and a release something runs from (an
# executable of it that will not open for writing) is kept by the prune.
#
# Upstream's release is an SBCL image with its source tree, and an update
# classifies the tree's definitions and evaluates those it can into the
# running image.  A Janet release is one executable: the platform name
# carries a `-janet' flavour so its pointers and archives never name an SBCL
# build, the archive holds nodecode-<label>-<platform>/nodecode, and nothing
# goes live in a running process -- a release runs whole, from the next
# launch, which a headless organism makes for itself once idle (its restart,
# restart.janet).  PORTING.md lists the mapping.
#
# Who triggers: the poller (config `update': auto stages and links, ask
# stages and says so, off never looks), the release feed beside the release
# host, and `nodecode update`.  One lock: an update runs whole or not at all.

(import ./util)
(import ./json)
(import ./http)
(import ./paths)
(import ./config)
(import ./organism)
(import ./store)
(import ./tasks)
(import ./client)
(import ./registry)
(import ./sys)

(defn upgrade-fail
  "Refuse an update that cannot proceed as asked; nothing changed."
  [& parts]
  (error @{:upgrade-refusal (string ;parts)}))

(defn refusal-text
  "The words of an update's failure, as `upgrade: ...' for a refusal."
  [e]
  (if (and (dictionary? e) (e :upgrade-refusal)) (string "upgrade: " (e :upgrade-refusal)) (string e)))

# ---------------------------------------------------------- where releases live

(def exe-name (if util/windows? "nodecode.exe" "nodecode"))

(defn link-target
  "What the link at PATH names: a symbolic link's target, on Windows the
  folder a junction (install.ps1's `current') names; nil for no link."
  [path]
  (if util/windows?
    (try (sys/link-target path) ([_] nil))
    (try (os/readlink path) ([_] nil))))

(defn runtime-directory
  "The folder this executable runs from, or nil when this process is the
  janet interpreter running the source."
  []
  (def exe (first (client/self)))
  (when (and (string? exe) (string/has-prefix? "nodecode" (util/basename exe)))
    (util/dirname (util/resolve-path exe))))

(defn installed-release-root
  "The folder above this executable when a `current' link sits there -- the
  installer's layout this executable runs from -- else nil."
  []
  (when-let [rt (runtime-directory)]
    (def parent (util/dirname rt))
    (when (or (util/exists? (util/path-join parent "current"))
              (link-target (util/path-join parent "current")))
      parent)))

(defn installed-build?
  "Whether this executable runs from the installer's layout, which is what
  makes automatic updates its default."
  []
  (truthy? (installed-release-root)))

(defn release-directory
  "Where versions are laid out: the layout this executable runs from, else
  ~/.local/share/nodecode."
  []
  (or (installed-release-root) (util/path-join (paths/account-home) ".local" "share" "nodecode")))

(defn default-release-url
  "Where releases are fetched from: $NODECODE_BASE_URL, else the host the
  layout this executable runs from was installed with, else nodecode.ai."
  []
  (def env (or (let [v (os/getenv "NODECODE_BASE_URL")] (unless (util/blank? v) v))
               (when-let [root (installed-release-root)]
                 (let [t (util/slurp-or (util/path-join root "base-url"))] (unless (util/blank? t) (util/trim t))))))
  (if env (string/trimr env "/") "https://nodecode.ai/dl"))

(defn release-platform
  "ARCH-OS-janet: the platform a Janet release names itself by -- upstream's
  x86_64-linux, arm64-darwin, x86_64-windows, with the flavour that keeps an
  SBCL build's pointer and archive apart."
  []
  (string (case (os/arch) :x64 "x86_64" :aarch64 "arm64" (string (os/arch)))
          "-" (case (os/which) :macos "darwin" :windows "windows" "linux")
          "-janet"))

(defn version-label
  "The release label in VERSION: what follows `+' in 0.0.1+e4cfdd109, or
  VERSION itself."
  [version]
  (if-let [i (string/find "+" version)] (string/slice version (inc i)) version))

(defn release-label?
  "Whether LABEL can name a release: 1 to 63 of ASCII letters, digits and
  ._-+, never starting with a dot (a label becomes a folder a reinstall
  replaces whole)."
  [lbl]
  (and (bytes? lbl) (< 0 (length lbl) 64) (not (string/has-prefix? "." lbl))
       # Ranges, not :w: a gateway connection's fiber has no default grammar.
       (truthy? (peg/match ~(* (some (+ (range "az" "AZ" "09") (set "._-+"))) -1) lbl))))

(defn release-version-directory [lbl] (util/path-join (release-directory) lbl))

(defn current-label
  "The release `current' names under the release directory, or nil."
  []
  (when-let [t (link-target (util/path-join (release-directory) "current"))]
    (util/basename (string/trimr t "/\\"))))

(defn release-number
  "The version the release laid out here for LABEL reported when it was
  probed (its `version' file), or nil."
  [lbl]
  (when (release-label? lbl)
    (let [t (util/slurp-or (util/path-join (release-version-directory lbl) "version"))]
      (unless (util/blank? t) (version-label (string/trim (string/replace "nodecode " "" (util/trim t))))))))

(defn effective-label
  "The release label this process runs: the version folder it runs from in
  the installer's layout, else the build's own."
  []
  (if-let [_ (installed-release-root)]
    (util/basename (runtime-directory))
    (version-label organism/version)))

(defn effective-version
  "The version this process reports for itself: the build's own, or the
  label with the number its release carries."
  []
  (def lbl (effective-label))
  (if (= lbl (version-label organism/version))
    organism/version
    (string (or (release-number lbl) (first (string/split "+" organism/version))) "+" lbl)))

(defn release-name
  "LABEL as a person reads it: `0.9.0-janet (d99362e73)' when the release
  laid out here carries its number, else LABEL."
  [lbl]
  (if-let [n (release-number lbl)] (if (= n lbl) lbl (string n " (" lbl ")")) lbl))

(defn path-names-directory?
  "Whether the PATH this process started with names DIRECTORY."
  [dir &opt path]
  (def want (string/trimr dir "/\\"))
  (some |(= (string/trimr $ "/\\") want) (string/split (if util/windows? ";" ":") (or path (os/getenv "PATH") ""))))

(defn stale-window-text
  "What `nodecode update` adds when the window it was typed in keeps running
  a release other than the one `current' names (its PATH names the old
  version folder), else nil."
  []
  (def rt (runtime-directory))
  (def runs (when (and rt (installed-release-root) (path-names-directory? rt)) (util/basename rt)))
  (def current (current-label))
  (when (and runs current (not= runs current))
    (string "this window still runs " (release-name runs) ": its PATH is from before the update. Open a new terminal or tab to run "
            (release-name current))))

# --------------------------------------------------------------- settings

(defn update-settings
  "{:mode :channel :minutes :url :feed} from the config's `update' section:
  auto (off for a build outside the installer's layout), stable, 360 where
  a feed can say the moment a release lands -- else 30 -- the release host,
  and the feed's host unless it says otherwise (none for GitHub releases)."
  []
  (def s (or (try (config/get-in ["update"]) ([_] nil)) {}))
  (def s (if (dictionary? s) s {}))
  (def url (string/trimr (or (when (string? (s "url")) (s "url")) (default-release-url)) "/"))
  (def feed0 (string/trimr (or (when (string? (s "feed")) (s "feed")) "") "/"))
  # GitHub's release downloads serve no feed: a home installed from them
  # polls on its own clock.
  (def feed (cond (not (empty? feed0)) feed0
                  (string/has-prefix? "https://github.com/" url) "off"
                  (string/has-prefix? "https://" url) url
                  "off"))
  (def mode (if (index-of (s "mode") ["auto" "ask" "off"]) (s "mode") (if (installed-build?) "auto" "off")))
  {:mode mode
   :channel (or (when (string? (s "channel")) (s "channel")) "stable")
   :minutes (or (when (and (int? (s "check_minutes")) (>= (s "check_minutes") 1)) (s "check_minutes"))
                (if (not= feed "off") 360 30))
   :url url :feed feed})

(defn release-url [] ((update-settings) :url))

(defn update-note
  "The update's standing note at LEVEL: TEXT, or none."
  [level &opt text]
  (organism/notice text :level level :key "update")
  nil)

# ------------------------------------------------------------- the host

(defn release-host?
  "Whether URL may serve releases: https://, a folder as file://, or a
  loopback http:// address nothing off this machine stands in the path of.
  Over plain http elsewhere anyone on the path could hand over another
  pointer, another archive and the sha256 sidecar that matches it."
  [url]
  (or (string/has-prefix? "https://" url) (string/has-prefix? "file://" url)
      (and (string/has-prefix? "http://" url)
           (let [u (try (http/parse-url url) ([_] nil))]
             (and u (truthy? (index-of (u :host) ["127.0.0.1" "localhost" "::1"])))))))

(def max-redirects
  "How many redirects a release fetch follows: GitHub's release downloads
  answer 302 to the storage host that serves the bytes."
  5)

(defn- redirect-target
  "Where a redirect's LOCATION sends a fetch of URL: absolute as given, a
  path against URL's scheme and host; nil for none."
  [url location]
  (cond (not (string? location)) nil
        (or (string/has-prefix? "https://" location) (string/has-prefix? "http://" location)) location
        (string/has-prefix? "/" location)
        (let [i (string/find "/" url (+ 3 (or (string/find "://" url) 0)))]
          (string (if i (string/slice url 0 i) url) location))))

(defn release-fetch
  "GET URL => [BODY nil], or [nil REASON]. A file:// URL reads the file; a
  host release-host? refuses is not asked, nor is one a redirect names --
  a redirect is followed only to a host release-host? would ask itself."
  [url &opt timeout]
  (cond
    (string/has-prefix? "file://" url)
    (if-let [b (try (slurp (string/slice url 7)) ([_] nil))] [(string b) nil] [nil "no such file"])
    (release-host? url)
    (do
      (var at url)
      (var answer nil)
      (for hop 0 (inc max-redirects)
        (def [ok r] (try [true (http/request {:url at :timeout (or timeout 20)})] ([e] [false (string e)])))
        (def next-url (and ok (index-of (r :status) [301 302 303 307 308])
                           (redirect-target at (get-in r [:headers "location"]))))
        (cond
          (not ok) (do (set answer [nil r]) (break))
          (= 200 (r :status)) (do (set answer [(r :body) nil]) (break))
          (and next-url (release-host? next-url) (< hop max-redirects)) (set at next-url)
          next-url (do (set answer [nil (string "HTTP " (r :status) ": redirected to a host no release is fetched from, or too often")]) (break))
          (do (set answer [nil (string "HTTP " (r :status))]) (break))))
      answer)
    [nil "a release host is https:// or a folder (file://)"]))

(var fetch
  "The GET the release host is asked with, a function of a URL (and a
  timeout); a test can bind another."
  release-fetch)

(defn latest-release
  "The release label CHANNEL's pointer names for this platform: [LABEL nil],
  or [nil REASON]."
  [channel]
  (def url (string (release-url) "/" channel "-" (release-platform)))
  (def [text reason] (fetch url))
  (def lbl (when text (util/trim text)))
  (if (release-label? lbl) [lbl nil]
    [nil (string url ": " (or reason "names no version"))]))

# ------------------------------------------------- what changed, the host says

(def release-note-changes "How many changes a release note names; the rest are counted." 12)
(def- release-lists @{})

(defn release-list
  "The release host's changes-TO list: [LABEL HEAD] a commit, newest first,
  HEAD nil for one that changed nothing that ships; nil when the host has
  no list for TO. A list never changes once published, so each is fetched
  once a run."
  [to]
  (or (release-lists to)
      (let [[text _] (fetch (string (release-url) "/changes-" to))]
        (when text
          (def lines (seq [line :in (string/split "\n" (string/replace-all "\r" "\n" text))
                           :let [i (string/find " " line)
                                 lbl (util/trim (if i (string/slice line 0 i) line))
                                 head (when i (util/trim (string/slice line i)))]
                           :when (not (empty? lbl))]
                       [lbl (unless (empty? (or head "")) head)]))
          (put release-lists to lines)
          lines))))

(defn release-direction
  "Which way moving from FROM to TO goes, read off the host's changes lists:
  :forward when FROM is on TO's list, :backward when TO is on FROM's, :local
  when the host has no list for FROM (a build no channel published), :unknown
  when nothing says."
  [from to]
  (def onto (release-list to))
  (cond
    (nil? onto) :unknown
    (find |(= from ($ 0)) onto) :forward
    (let [back (release-list from)]
      (cond (nil? back) :local
            (find |(= to ($ 0)) back) :backward
            :unknown))))

(defn release-changes
  "What changed from FROM to TO: the heads TO's list carries above FROM,
  newest first => [HEADS MORE]; nil when the host has no list for TO."
  [from to]
  (def heads @[])
  (each [lbl head] (or (release-list to) [])
    (when (= lbl from) (break))
    (when head (array/push heads head)))
  (unless (empty? heads)
    [(slice heads 0 (min (length heads) release-note-changes))
     (max 0 (- (length heads) release-note-changes))]))

(defn release-note
  "What release TO says to a home that ran FROM before it: the version, then
  what changed, a line each."
  [from to]
  (def [heads more] (or (release-changes from to) [[] 0]))
  (string "nodecode updated to " (effective-version) " (from " from ")"
          ;(map |(string "\n- " $) heads)
          (if (pos? more) (string "\n- and " more " more") "")
          (if (util/dir? (release-version-directory from))
            (string "\n`nodecode update " from "' goes back to it and holds there") "")))

(defn- said-path [] (paths/home "release.json"))

(defn said-release
  "The release this home last said (or, with :from, the one it ran before)."
  [&opt key]
  (def j (try (json/decode (util/slurp-or (said-path) "")) ([_] nil)))
  (when (dictionary? j) (j (if (= key :from) "from" "label"))))

(defn take-release
  "The note on the release this organism runs, said once: the first time it
  runs one other than the release this home last said. A home's first
  release is kept, not said, and an update mode of off says nothing.
  => the note, or nil."
  []
  (def to (effective-label))
  (unless (= "off" ((update-settings) :mode))
    (def said (said-release))
    (unless (= said to)
      (def before (when (and said (not= said to)) said))
      (util/write-atomic (said-path) (string (json/encode (if before {"label" to "from" before} {"label" to})) "\n"))
      (when before
        (organism/notice (release-note before to) :key "release" :level :quiet)))))

(defn release-json
  "The release this organism runs and what it changed: LABEL, FROM once it
  said what changed since, LISTED whether the host has a list, CHANGES
  newest first."
  []
  (def to (effective-label))
  (def from (when (= to (said-release)) (said-release :from)))
  (def lines (release-list to))
  (def changes @[])
  (each [lbl head] (or lines [])
    (when (= lbl from) (break))
    (when head (array/push changes @{"label" lbl "head" head})))
  (def j @{"label" to "listed" (truthy? lines) "changes" changes})
  (when from (put j "from" from))
  j)

# ------------------------------------------------------------- the layout

(defn- answers
  "The version EXE reports, when it runs and says it is nodecode; else nil
  and the first line it said."
  [exe]
  (def r (try (util/run [exe "--version"]) ([e] {:code -1 :out "" :err (string e)})))
  (def out (util/trim (string (r :out) "\n" (r :err))))
  (if (and (zero? (r :code)) (string/has-prefix? "nodecode " out))
    [(util/first-line out) nil]
    [nil (or (find |(not (util/blank? $)) (util/lines out)) "no output")]))

(defn- laid-out? [target]
  (def exe (util/path-join target exe-name))
  (and (util/file? exe) (truthy? (first (answers exe)))))

(defn- alive? [pid]
  (cond
    util/windows? (sys/windows-pid-live? pid)
    (util/dir? "/proc/self")
    (util/dir? (string "/proc/" pid))
    (zero? ((util/run ["kill" "-0" (string pid)]) :code))))

(defn- take-lock
  "Take the install lock under DIR: a folder holding its owner's pid (mkdir
  is atomic everywhere), so a lock whose owner died is taken over, never
  waited on. => a thunk that lets it go."
  [dir]
  (util/mkdirp dir)
  (def lock (util/path-join dir ".install-lock"))
  (var waited 0)
  (var taken false)
  (while (not taken)
    (if (os/mkdir lock)
      (set taken true)
      (let [holder (scan-number (util/trim (or (util/slurp-or (util/path-join lock "pid")) "")))]
        (cond
          (and holder (not (alive? holder))) (util/rm-rf lock)
          (and (nil? holder) (>= waited 10)) (util/rm-rf lock)
          (do (++ waited)
            (when (> waited 600)
              (upgrade-fail "another install still holds " lock " (pid " (or holder "unknown") "); remove it if none runs"))
            (ev/sleep 1))))))
  (spit (util/path-join lock "pid") (string (os/getpid) "\n"))
  (fn [] (util/rm-rf lock)))

(defn stage-release
  "Lay VERSION out beside this build: fetched, checked against its sha256,
  unpacked and probed where it lies; `current' untouched. One already laid
  out and answering is kept. A fresh lay-out that does not answer is taken
  away again. => its directory."
  [version]
  (def dir (release-directory))
  (def target (release-version-directory version))
  (unless (laid-out? target)
    (def name (string "nodecode-" version "-" (release-platform)))
    (def url (string (release-url) "/" name (if util/windows? ".zip" ".tar.gz")))
    (def [archive reason] (fetch url 1800))
    (unless archive (upgrade-fail "staging " version " failed: download failed: " url " (" reason ")"))
    (def [sidecar _] (fetch (string url ".sha256")))
    (def want (when sidecar (first (string/split " " (util/trim sidecar)))))
    (when (util/blank? want)
      (upgrade-fail "staging " version " failed: no sha256 is published for " url ": a release nothing vouches for is not installed"))
    (def got (util/sha256-hex archive))
    (unless (= (string/ascii-lower want) got)
      (upgrade-fail "staging " version " failed: sha256 mismatch: expected " want ", got " got))
    (def release (take-lock dir))
    (defer (release)
      # An install that held the lock before this one may have laid the
      # same release out meanwhile: that folder is kept, not replaced.
      (unless (laid-out? target)
        (def work (util/path-join dir (string ".work-" (os/getpid) "-" (util/token 4))))
        (util/mkdirp work)
        (defer (util/rm-rf work)
          # Unpacked in this process (archive.janet), the .zip as the
          # .tar.gz: no tar is run, on Windows or POSIX.
          (try ((util/archive 'extract) ((util/archive 'read-archive) archive) work)
            ([e] (upgrade-fail "staging " version " failed: the archive did not unpack: " e)))
          (def unpacked (util/path-join work name))
          (unless (util/file? (util/path-join unpacked exe-name))
            (upgrade-fail "staging " version " failed: the archive did not carry an executable"))
          # Beside the old, never over it: a running organism keeps every
          # file it started with.
          (def fresh (string target ".new"))
          (util/rm-rf fresh)
          (os/rename unpacked fresh)
          (util/rm-rf target)
          (os/rename fresh target)))
      # Windows' os/touch refuses a folder (the C runtime's _utime).
      (if util/windows? (sys/touch-folder target) (os/touch target))
      (def [said why] (answers (util/path-join target exe-name)))
      (unless said
        (util/rm-rf target)
        (upgrade-fail "staging " version " failed: the staged executable did not answer: " why))
      (spit (util/path-join target "version") (string said "\n"))))
  target)

(defn- in-use?
  "Windows: whether something runs from the folder DIR -- an executable or
  DLL of it that will not open for writing, as install.ps1's Test-InUse
  reads it (Windows holds a running image's file, whichever path started
  it)."
  [dir]
  (some (fn [name]
          (def lower (string/ascii-lower name))
          (and (or (string/has-suffix? ".exe" lower) (string/has-suffix? ".dll" lower))
               (let [f (try (file/open (util/path-join dir name) :r+) ([_] nil))]
                 (if f (do (file/close f) false) true))))
        (util/list-dir dir)))

(defn- held-releases
  "The release folders under ROOT something runs from or holds open, by
  /proc (on Windows by `in-use?`); nil where nothing lists them."
  [root]
  (when util/windows?
    (def out @{})
    (each name (util/list-dir root)
      (def p (util/path-join root name))
      (when (and (util/dir? p) (not (link-target p)) (in-use? p)) (put out name true)))
    (break out))
  (when (util/dir? "/proc/self")
    (def out @{})
    (def prefix (string root "/"))
    (defn note [link]
      (when-let [t (try (os/readlink link) ([_] nil))]
        (when (string/has-prefix? prefix t)
          (put out (first (string/split "/" (string/slice t (length prefix)))) true))))
    (each pid (os/dir "/proc")
      (when (scan-number pid)
        (note (string "/proc/" pid "/exe"))
        (each fd (or (try (os/dir (string "/proc/" pid "/fd")) ([_] nil)) [])
          (note (string "/proc/" pid "/fd/" fd)))))
    out))

(defn- release-folder-name?
  # A release's folder, or a lay-out or removal left behind: the
  # installer's rule, a label of 7 to 40 hex digits; anything else stays.
  [name]
  (def lbl (first (string/split "." name)))
  (and (<= 7 (length lbl) 40) (truthy? (peg/match ~(* (some (range "09" "af")) -1) lbl))
       (or (= name lbl) (= name (string lbl ".new")) (string/has-prefix? (string lbl ".prune-") name))))

(defn prune-releases
  "Every release folder goes but the one `current' names (VERSION), the one
  it named before (PREVIOUS), one laid out or staged within the hour, and
  any a process runs from or holds open. Nothing here fails the update.
  => the names removed."
  [version previous]
  (def root (release-directory))
  (def held (held-releases root))
  (def removed @[])
  (when held
    (each name (util/list-dir root)
      (def p (util/path-join root name))
      (when (and (= :directory (os/lstat p :mode)) (not (and util/windows? (link-target p)))
                 (release-folder-name? name)
                 (not= name version) (not= name previous) (not (held name))
                 (not (util/file? (util/path-join p ".install-lock")))
                 (or (string/find "." name) (> (- (os/time) (or (os/stat p :modified) 0)) 3600)))
        (def aside (if (string/find "." name) p (string p ".prune-" (os/getpid))))
        (when (try (do (unless (= aside p) (os/rename p aside)) true) ([_] false))
          (try (do (util/rm-rf aside) (array/push removed name)) ([_] nil))))))
  removed)

(defn link-release
  "Point `current' at VERSION, laid out earlier -- one rename, so a launch
  finds the old link or the new one, never none -- and probe the executable
  it names; a link to one that does not answer is moved back. Nothing
  restarts. => the release `current' named before."
  [version]
  (def dir (release-directory))
  (def target (release-version-directory version))
  (unless (util/file? (util/path-join target exe-name))
    (upgrade-fail "linking " version " failed: " version " is not laid out at " target))
  (def current (util/path-join dir "current"))
  (def previous (current-label))
  (defn point [lbl]
    (if util/windows?
      # install.ps1's Set-Current, under its Invoke-Retried: the junction
      # removed and made again (a junction cannot be renamed over), retried
      # while another install holds it.
      (do
        (var tries 0)
        (while (not (try (do (when (link-target current) (os/rmdir current))
                             (sys/junction-create current (release-version-directory lbl))
                             true)
                      ([e] (when (>= (++ tries) 20) (error e)) false)))
          (ev/sleep 0.15)))
      (do
        (def tmp (string current ".new-" (os/getpid)))
        (when (or (util/exists? tmp) (try (os/readlink tmp) ([_] nil))) (os/rm tmp))
        (os/symlink lbl tmp)
        (os/rename tmp current))))
  (def release (take-lock dir))
  (defer (release)
    (point version)
    (def [said why] (answers (util/path-join current exe-name)))
    (unless said
      (when (and previous (not= previous version)) (point previous))
      (upgrade-fail "linking " version " failed: the executable did not answer: " why
                    (if (and previous (not= previous version)) (string "; current is " previous " again") "")))
    (try (prune-releases version previous) ([_] nil)))
  previous)

# ------------------------------------------------------------- the hold

(defn hold-path [] (paths/home "release-pin"))

(defn hold-release
  "Hold this home at release VERSION until `nodecode update` lifts it."
  [version]
  (util/write-atomic (hold-path) (string (json/encode {"version" version "at" (util/iso-time)}) "\n")))

(defn held-release
  "The release this home is held at, or nil."
  []
  (def j (try (json/decode (util/slurp-or (hold-path) "")) ([_] nil)))
  (when (dictionary? j) (j "version")))

(defn lift-hold
  "Lift the hold. => whether one stood."
  []
  (when (util/exists? (hold-path)) (os/rm (hold-path)) true))

# ------------------------------------------------------------- the update

(def state
  "One update at a time, and the release this process linked for its next
  launch (the poller leaves it be rather than take it again).  :restart-way
  and :restart-when-idle are restart.janet's, asked once a release is
  linked: how this organism starts again on it, and the wait for idle."
  @{:lock nil :refused nil :refused-text nil :restart-way nil :restart-when-idle nil})

(defn- update-lock
  "The lock one update at a time takes, made at its first use: a lock is
  no value an image can carry."
  []
  (or (state :lock) (let [l (ev/lock)] (put state :lock l) l)))

(defn release-target
  "The release an update moves to: VERSION, else the channel's latest;
  refuses when neither names one, or VERSION is no release label."
  [version]
  (when (and version (not (release-label? version)))
    (upgrade-fail version " is not a release label"))
  (or version
      (let [channel ((update-settings) :channel)
            [latest reason] (latest-release channel)]
        (or latest (upgrade-fail "no " channel " release named for " (release-platform) ": " reason)))))

(def whole-line
  "What an update says of a Janet release, where upstream names the
  definitions it can take live: there are none."
  "a new executable, which runs whole from the next launch")

(registry/defl update-answer-text
  "RESULT (upgrade-organism's) as the sentence the verb prints."
  [result]
  (def to (result :to))
  (case (result :applied)
    :current (string "already at " (release-name to))
    :checked (string to " is staged, nothing runs it yet: " (result :line))
    :staged (string to " is staged: " (result :line) " · `nodecode update' applies it")
    (result :line)))

(defn upgrade-organism
  "This organism's update, whole: VERSION -- the channel's latest when nil
  -- staged beside this build, and under APPLY linked for the next launch.
  Applied under HOLD, VERSION is the operator's own pick and holds this home
  there. Under CHECK it is staged only. => {:from :to :line :applied}, one of
  :current :checked :staged :live."
  [&named version check apply hold]
  (ev/with-lock (update-lock)
    (def from (effective-label))
    (def to (release-target version))
    (def back (and (not= to from) (or (nil? version) (and apply (not check)))
                   (= :backward (release-direction from to))))
    (when (and back (nil? version))
      (upgrade-fail to ", the " ((update-settings) :channel) " channel's latest, is older than this build, " from
                    ", so this build stays: `nodecode update " to "' goes back to it and holds this home there"))
    (when (and apply (not check)) (if hold (hold-release to) (lift-hold)))
    (cond
      (= to from) {:from from :to to :line "" :applied :current}
      (and apply (not check) (= to (state :refused)))
      {:from from :to to :line (or (state :refused-text) (string to " runs at the next launch")) :applied :live}
      (do
        (stage-release to)
        (cond
          check {:from from :to to :line whole-line :applied :checked}
          (not apply)
          (do (update-note :info (string "update " to " is staged: " whole-line " · `nodecode update' applies it"))
            {:from from :to to :line whole-line :applied :staged})
          (do
            (link-release to)
            # The process starts again on `current' by itself where it can:
            # a headless organism hands its home over once idle.
            (def restarts (when-let [way (state :restart-way)] (way)))
            (def text (string to " runs at " (if restarts "the gateway's restart, once no turn is running" "the next launch")
                              ": no definition of it can go live here (" whole-line ")"))
            (put state :refused to)
            (put state :refused-text text)
            (update-note :info text)
            (when (organism/state :store)
              (try (store/append (organism/store) nil "organism.upgraded"
                                 @{"from" from "to" to "mode" "restart" "line" whole-line
                                   "held" @[(string "refused live — " whole-line)]})
                ([_] nil)))
            (when restarts ((state :restart-when-idle) to))
            {:from from :to to :line text :applied :live}))))))

(registry/defl check-for-update
  "One look at the channel: nothing while the pointer names this build's
  own label, or the release this process already linked for its next
  launch; else the update, linked in `auto' mode, staged and said in `ask'."
  []
  (def {:mode mode :channel channel} (update-settings))
  (def [latest reason] (latest-release channel))
  (if-let [held (held-release)]
    (update-note :info (string "release " held " is held by `nodecode update " held "'"
                               (if (and latest (not= latest held)) (string "; " latest " is out") "")
                               "; `nodecode update' lifts the hold"))
    (let [here (effective-label)]
      (cond
        (nil? latest) (update-note :warning (string "the " channel " channel did not answer: " reason))
        (= latest here) (update-note :info)
        (= latest (state :refused)) nil
        (let [way (release-direction here latest)]
          (if (index-of way [:backward :local])
            (update-note :info (string latest " is out; this build, " here ", is "
                                       (if (= way :local) "one no channel published" "newer") ", so it stays: "
                                       (if (= way :local) (string "`nodecode update' takes " latest)
                                         (string "`nodecode update " latest "' goes back to it and holds there"))))
            (try (upgrade-organism :version latest :apply (= mode "auto"))
              ([e] (update-note :warning (if (and (dictionary? e) (e :upgrade-refusal)) (refusal-text e)
                                           (string latest " could not be taken: " e)))))))))))

# ------------------------------------------------------- the feed and the poller

(def feed-read-timeout "Seconds the feed may go without a line before the connection is called dead." 60)
(def feed-retry-seconds "Seconds between reconnects, doubling while it keeps failing, capped at a minute." 5)
(def feed-outage-seconds "How long the feed keeps failing before the reader says so." 60)
(def poke-retry-seconds "How long a poke waits before asking again when the check did not land the label." [30 60])
(def first-look-seconds "How long after the organism starts the poller takes its first look." 30)
(def settings-look-seconds "How often the poller reads the `update' section for a moved channel or host." 60)

(def poller @{:task nil :feed nil :seen nil :stopping false :poke nil})

(defn feed-url
  "The feed's URL for a release host at HOST and CHANNEL: the feed route
  beside its /dl path, naming the pointer this platform reads, with a fresh
  cache-buster."
  [host channel]
  (def h (string/trimr host "/"))
  (def base (if (and (string/has-suffix? "/dl" h) (> (length h) 3)) (string/slice h 0 -4) h))
  (string base "/api/release/feed?pointer=" channel "-" (release-platform) "&cb=" (os/time)))

(defn poke-update-check
  "A label the feed named: the update check, whole, asked again after a
  pause while it did not land."
  [lbl]
  (check-for-update)
  (each w poke-retry-seconds
    (when (or (= (poller :seen) (effective-label)) (= (poller :seen) (state :refused)) (poller :stopping)) (break))
    (ev/sleep w)
    (unless (poller :stopping) (check-for-update))))

(defn feed-note-label
  "One event's payload: the label it names, when it is not the one already
  seen, is a poke at the update check."
  [payload]
  (def lbl (util/trim (or payload "")))
  (when (and (not (empty? lbl)) (not= lbl (poller :seen)))
    (put poller :seen lbl)
    ((or (poller :poke) poke-update-check) lbl)))

(defn release-feed-session
  "One connection's whole life: open URL, read every event, close.
  => [OK REASON]."
  [url]
  (def [ok r]
    (try [true (http/stream-sse {:url url :headers {"accept" "text/event-stream"}}
                                (fn [e] (feed-note-label (e :data))))]
      ([e] [false (string e)])))
  (cond (not ok) [false r]
        (<= 200 (r :status) 299) [true nil]
        [false (string "the feed answered HTTP " (r :status))]))

(defn start-release-feed
  "Start the reader unless one runs, the update mode is off or the config
  turned the feed off: connect, read, reconnect, the delay doubling five to
  sixty seconds while it keeps failing."
  []
  (def {:mode mode :feed feed} (update-settings))
  (unless (or (= mode "off") (= feed "off") (poller :feed))
    (put poller :seen nil)
    (put poller :stopping false)
    (put poller :feed
         (tasks/spawn "release-feed"
                      (fn []
                        (var pause feed-retry-seconds)
                        (var since nil)
                        (var said false)
                        (while (not (poller :stopping))
                          (def {:channel channel :feed host} (update-settings))
                          (def [ok reason] (release-feed-session (feed-url host channel)))
                          (if ok
                            (do (set since nil) (set said false))
                            (let [now (util/monotonic)]
                              (unless since (set since now))
                              (when (and reason (not said) (>= (- now since) feed-outage-seconds))
                                (set said true)
                                (tasks/log "release feed: " reason))))
                          (set pause (if ok feed-retry-seconds (min 60 (* 2 pause))))
                          (unless (poller :stopping) (ev/sleep pause))))))))

(defn stop-release-feed []
  (when-let [t (poller :feed)]
    (put poller :stopping true)
    (tasks/cancel t)
    (put poller :feed nil)))

(defn start-update-poller
  "Look at the channel every `check_minutes' unless the config says off,
  and hold the release feed while it is on; a channel, host or feed the
  config moves to is looked at within settings-look-seconds."
  []
  (def {:mode mode} (update-settings))
  (unless (or (= mode "off") (poller :task))
    (start-release-feed)
    (put poller :task
         (tasks/spawn "update-poller"
                      (fn []
                        (var next (+ (util/monotonic) first-look-seconds))
                        (var seen nil)
                        (forever
                          (ev/sleep (max 0 (min settings-look-seconds (- next (util/monotonic)))))
                          (def s (try (update-settings) ([_] nil)))
                          (def target (when s [(s :channel) (s :url) (s :feed)]))
                          (when (or (>= (util/monotonic) next) (and seen target (not= target seen)))
                            (when (and seen target (not= target seen)) (stop-release-feed) (start-release-feed))
                            (set seen target)
                            (try (check-for-update) ([e] (tasks/log "update check: " e)))
                            (set next (+ (util/monotonic) (* 60 (or (when s (s :minutes)) 30)))))))))))

(defn stop-update-poller []
  (when-let [t (poller :task)] (tasks/cancel t) (put poller :task nil))
  (stop-release-feed))

# ------------------------------------------------------------- the verb

(defn no-install-text
  "The answer of `nodecode update` typed to an executable that runs from no
  install when none lies where it would lay a release out."
  [version]
  (string "this nodecode is a build from source, " (effective-version)
          ", outside an install, so no update reaches it: `jpm build' rebuilds it."))

(defn outside-install-text [] "a build from source (`jpm build' rebuilds it)")

(defn update-locally
  "`nodecode update` with no organism serving: stage, then link for the
  next launch."
  [version check]
  (def installed (current-label))
  (if (and (not (installed-build?)) (not installed))
    (no-install-text version)
    (let [result (upgrade-organism :version version :check true)
          to (result :to)]
      (if (or check (= :current (result :applied)))
        (update-answer-text result)
        (do (link-release to)
          (if version (hold-release to) (lift-hold))
          (string (if (= installed to) (string (release-name to) " is installed already")
                    (string "updated to " (release-name to)))
                  (if (stale-window-text) "" ": the next launch runs it")))))))

(def help
  ``nodecode update [VERSION] [--check]
  Move this home to the latest release, or to VERSION.

  The release is fetched beside the running build, checked against the sha256 its release publishes, unpacked and probed where it lies; then `current' moves to it and the next launch runs it. A Janet release is one executable, so nothing goes live in a running organism: one serving headless (nodecode serve) hands this home to it once no turn is in flight, and a shell's organism keeps its build until the shell's next launch. --check stages without linking. Naming a VERSION holds this home there -- the way back after an update -- until a bare `update' lifts it. The organism also looks at the release channel by itself: `update.mode' in the config sets auto (the default for an installed build), ask, or off.``)

(defn organism-update
  "The organism's update, applied: the admin op `nodecode update` calls when
  an organism serves this home. => {\"to\" \"text\"} as JSON text."
  [version check]
  (if (and (not (installed-build?)) (not (current-label)))
    (json/encode {"from" (effective-label) "to" (effective-label) "applied" "current"
                  "text" (no-install-text version)})
    (let [result (upgrade-organism :version version :hold (truthy? version) :check check :apply true)]
      (json/encode {"from" (result :from) "to" (result :to) "applied" (string (result :applied))
                    "text" (update-answer-text result)}))))

(defn update-text
  "`nodecode update [VERSION] [--check]': the organism serving this home
  through CALL (a function of the admin op's args answering its text), when
  one serves, else here. => [TEXT CODE STREAM]."
  [words &named call]
  (if (some |(index-of $ ["--help" "-h" "help"]) words)
    [help 0 :output]
    (let [check (truthy? (index-of "--check" words))
          unknown (find |(and (string/has-prefix? "-" $) (not= $ "--check")) words)
          versions (filter |(not (string/has-prefix? "-" $)) words)
          version (first versions)]
      (cond
        unknown [(string "update takes VERSION and --check, not " unknown) 2 :error]
        (> (length versions) 1) [(string "update takes one VERSION, not " (string/join versions " ")) 2 :error]
        (try
          (if call
            (let [answer (json/decode (call [(or version :null) check]))
                  text (answer "text")
                  organism (answer "to")
                  binary (effective-label)
                  stale (stale-window-text)]
              [(cond stale (string text "\n" stale)
                     (and organism (not= organism binary))
                     (string "this home's organism: " text "\nthis binary: " binary
                             (if (installed-build?) "" (string ", " (outside-install-text))))
                     text) 0 :output])
            (let [install (when (and (not (installed-build?)) (current-label)) (release-directory))
                  text (string (update-locally version check)
                               (if-let [s (stale-window-text)] (string "\n" s) ""))]
              [(if install
                 (string "the install at " install ": " text "\nthis binary: " (effective-version) ", " (outside-install-text))
                 text) 0 :output]))
          ([e] [(refusal-text e) 1 :error]))))))
