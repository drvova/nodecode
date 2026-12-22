# cyber-security -- the last two weeks' breaches, the fix each vendor
# shipped, and checks that say whether this machine or site still needs it.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's tools/nodecode-cyber-security (MIT,
# nodecode-ai/cells at f4d1cbf).  The pieces, as upstream:
#
#   the feed    advisories.json, read live from the cells repository's main
#               branch at start and every refresh_hours; the copy beside this
#               file answers when the network does not, and feed-status says
#               which copy answered and how old it is.
#   the checks  one machine against every advisory, worst first (check,
#               report, show, commands).  What a check RUNS never comes from
#               the fetch: a version or command check runs a program only when
#               this installed copy vouches for it -- the Python-package probe,
#               or a command the bundled advisories.json carries word for word.
#   the gate    feed-problems: what a feed must be before it is published.
#   the scan    the six-hourly scan's first pass: CISA KEV, GitHub advisories
#               and news collected with no model, what the feed holds dropped,
#               the rest sorted by Decide v1 (nodecode's decider model).
#
# Everything the agent calls is bound in eval as security/NAME; /security
# answers in any session.  Config (both optional):
#   "cyber-security": {"feed_url": "https://...", "refresh_hours": 6}

# ------------------------------------------------------------- the feed

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))

(def default-feed-url
  "https://raw.githubusercontent.com/nodecode-ai/cells/main/tools/nodecode-cyber-security/advisories.json")

(var feed-url "Where the live feed is read from: the cells repository's main branch." default-feed-url)

(def feed-timeout "One fetch's ceiling, in seconds." 15)

(defn fetch-url
  "GET URL => [body status headers]; the cell's one network call for the feed
  and the scan's sources."
  [url]
  (def r (http/request {:method "GET" :url url :timeout feed-timeout
                        :headers {"accept-encoding" "identity"}}))
  [(r :body) (r :status) (r :headers)])

(var fetch "How the feed and the scan's sources are fetched: (fetch URL) => [body status headers]; tests set it." fetch-url)

(var feed "The entries answering now." nil)
(var feed-state "What answered: {:source :remote|:bundled|:stale|:none :updated :error :fetched}." @{:source :none})

(defn packaged-path "The advisories.json shipped beside this file." [] (util/path-join cell-dir "advisories.json"))

(defn field
  "ENTRY's KEY, or DEFAULT when it is absent."
  [entry key &opt dflt]
  (def v (when (dictionary? entry) (get entry key)))
  (if (nil? v) dflt v))

(defn- str-of "V when it is a string." [v] (when (string? v) v))

(defn- list-field "ENTRY's KEY as a list: an array as it is, a string as one item, else empty." [entry key]
  (def v (field entry key))
  (cond (indexed? v) v (string? v) [v] []))

(defn read-feed
  "TEXT, the feed's JSON, as [entries updated] -- or nil when it is not a feed."
  [text]
  (def obj (try (json/decode text) ([_] nil)))
  (when (dictionary? obj)
    (def entries (obj "advisories"))
    (when (and (indexed? entries) (not (empty? entries))
               (all |(and (dictionary? $) ($ "id")) entries))
      [entries (obj "updated")])))

(defn- now-iso [] (os/strftime "%Y-%m-%dT%H:%M:%SZ" (os/time)))

(defn load-feed
  "Answer the entries: the live feed when it answers (FETCH true), else the
  last good copy, else the bundled one. Re-reads every call."
  [&named fetch?]
  (var err nil)
  (def got
    (when fetch?
      (try
        (let [[body status] (fetch feed-url)]
          (if (= status 200)
            (or (read-feed body) (do (set err (string "the feed at " feed-url " is not a feed")) nil))
            (do (set err (string "the feed answered HTTP " status)) nil)))
        ([e fib]
          (if (= e registry/cancel-signal) (propagate e fib) (do (set err (string e)) nil))))))
  (cond
    got
    (do (set feed (got 0))
      (set feed-state @{:source :remote :updated (got 1) :fetched (now-iso)}))
    (= :remote (feed-state :source))
    (set feed-state @{:source :stale :updated (feed-state :updated) :error err :fetched (feed-state :fetched)})
    (= :stale (feed-state :source))
    (put feed-state :error err)
    (let [bundled (try (read-feed (slurp (packaged-path))) ([_] nil))]
      (set feed (when bundled (bundled 0)))
      (set feed-state @{:source (if bundled :bundled :none) :updated (when bundled (bundled 1))
                        :error err :fetched (now-iso)})))
  feed)

(defn advisories
  "Every advisory the feed carries (loading it first when FETCH? or nothing is loaded)."
  [&named fetch?]
  (when (or fetch? (nil? feed)) (load-feed :fetch? fetch?))
  feed)

(defn advisory "The one advisory named ID, or nil." [id]
  (find |(and (string? id) (= (string/ascii-lower id) (string/ascii-lower (or ($ "id") "")))) (or (advisories) [])))

(defn refresh "Re-read the live feed now, and answer what answered." []
  (load-feed :fetch? true)
  feed-state)

(defn feed-status
  "One line: which copy answered, when it was written, and why if it failed."
  [&opt state]
  (def s (or state feed-state))
  (string "feed: "
          (case (s :source)
            :remote "live"
            :bundled (if (s :error) "bundled copy -- live fetch failed" "bundled copy")
            :stale "last good copy -- live fetch failed"
            "not loaded")
          ", written " (or (s :updated) "unknown") ", checked " (or (s :fetched) "never")
          (if (s :error) (string " (" (s :error) ")") "")))

# ------------------------------------------------------------- versions

(def- version-peg
  (peg/compile ~(* (any (if-not (* :d+ (some (* "." :d+))) 1)) (<- (* :d+ (some (* "." :d+)))))))

(defn parse-version
  "The first dotted version in TEXT as an array of integers, or nil."
  [text]
  (when-let [m (and (bytes? text) (peg/match version-peg text))]
    (map scan-number (string/split "." (m 0)))))

(defn version< "A is an older version than B (missing parts are 0)." [a b]
  (var res nil)
  (for i 0 (max (length a) (length b))
    (when (nil? res)
      (def x (get a i 0))
      (def y (get b i 0))
      (cond (< x y) (set res true) (> x y) (set res false))))
  (= res true))

(defn version-string [v] (string/join (map string v) "."))

(defn same-line? "A and B share a release line: their first DEPTH parts agree." [a b &opt depth]
  (all |(= (get a $ 0) (get b $ 0)) (range (or depth 2))))

(defn judge
  "VERSION (an array) against CHECK's bad/min/fixed => [status why]."
  [version check]
  (def bad (list-field check "bad"))
  (def min-v (parse-version (field check "min")))
  (def fixed (filter identity (map parse-version (list-field check "fixed"))))
  (def shown (version-string version))
  (cond
    (index-of "*" bad) [:vulnerable (string shown " is installed")]
    (some |(deep= (parse-version $) version) bad) [:vulnerable (string shown " is the bad build")]
    (and min-v (version< version min-v)) [:ok (string shown " predates the affected range")]
    (empty? fixed) [:ok (string shown " is not a bad build")]
    (let [depth (field check "line" 2)
          line (find |(same-line? $ version depth) fixed)
          newest (reduce (fn [a b] (if (version< a b) b a)) (first fixed) fixed)]
      (cond
        line (if (version< version line)
               [:vulnerable (string shown " < " (version-string line))]
               [:ok (string shown " >= " (version-string line))])
        (version< version newest)
        [:vulnerable (string shown " is on a line with no fix; move to " (string/join (map version-string fixed) " / "))]
        [:ok (string shown " is newer than every fix")]))))

# ------------------------------------------------------------- what a check may run

(defn run-argv
  "Run ARGV with no shell of ours => [output exit]. A program that is not
  installed answers exit 127, as a shell would."
  [argv]
  (try (let [r (util/run argv)] [(r :out) (r :code)])
    ([e fib] (if (= e registry/cancel-signal) (propagate e fib) ["" 127]))))

(var run "How a check runs a command: (run ARGV) => [output exit]; tests set it." run-argv)

(defn fill-in "S with {dir} and {host} replaced." [s dir host]
  (var out s)
  (when dir (set out (string/replace-all "{dir}" (string/trimr dir "/") out)))
  (when host (set out (string/replace-all "{host}" host out)))
  out)

(def- alnum ~(+ (range "az") (range "AZ") (range "09")))
(def- host-peg
  (peg/compile ~(* (* ,alnum (between 0 62 (+ ,alnum "-")))
                   (any (* "." ,alnum (between 0 62 (+ ,alnum "-")))) -1)))

(defn placeholder-problem
  "Why DIR or HOST may not be filled into ARGV, or nil. Commands quote
  {dir} and {host} for a shell, so a value carrying a quote, a dollar sign,
  a backquote, a backslash or a line break could end the quotes."
  [argv dir host]
  (defn uses [name] (some |(string/find name $) argv))
  (cond
    (and host (uses "{host}") (not (peg/match host-peg host))) (string/format "%j is not a host name" host)
    (and dir (uses "{dir}") (some |(index-of $ (string/bytes "'\"`$\\")) dir))
    (string/format "the folder %j holds a quote or shell character" dir)
    (and dir (uses "{dir}") (some |(index-of $ [10 13 0]) dir)) "the folder name holds a line break"))

(def- py-prefix "import importlib.metadata as m; print(m.version('")
(def- py-suffix "'))")
(def- py-name-peg (peg/compile ~(* ,alnum (any (+ ,alnum (set "._-"))) -1)))

(defn python-probe
  "The words this copy runs for the feed's Python-package version check ARGV:
  our own script, the package name handed to it as an argument and never
  read as code. nil when ARGV is not that check."
  [argv]
  (when (and (indexed? argv) (= 3 (length argv)) (= "python3" (argv 0)) (= "-c" (argv 1)) (string? (argv 2))
             (string/has-prefix? py-prefix (argv 2)) (string/has-suffix? py-suffix (argv 2)))
    (def name (string/slice (argv 2) (length py-prefix) (- (length (argv 2)) (length py-suffix))))
    (when (and (peg/match py-name-peg name) (peg/match alnum (string/slice name -2)))
      ["python3" "-c" "import importlib.metadata as m, sys; print(m.version(sys.argv[1]))" name])))

(defn- words? [v] (and (indexed? v) (not (empty? v)) (all string? v)))

(defn command-set
  "Every command ENTRIES' checks run -- a check's command or backport, its
  words as written -- as a set (a table keyed by the words joined with NUL)."
  [entries]
  (def set @{})
  (each a (or entries [])
    (each c (list-field a "checks")
      (when (dictionary? c)
        (each key ["command" "backport"]
          (def words (field c key))
          (when (words? words) (put set (string/join words "\0") true))))))
  set)

(var- pinned-cache nil)

(defn pinned-commands
  "Every command the advisories.json beside this file carries, as COMMAND-SET;
  read once per write of that file."
  []
  (def date (os/stat (packaged-path) :modified))
  (unless (and pinned-cache (= (pinned-cache 0) date))
    (set pinned-cache [date (command-set (get (try (read-feed (slurp (packaged-path))) ([_] nil)) 0))]))
  (pinned-cache 1))

(var pinned "The commands this installed copy vouches for: (pinned) => a COMMAND-SET. Tests set it." pinned-commands)

(defn runnable
  "ARGV, a check's command from the feed, as the words this copy runs =>
  [words nil], or [nil why] when it may not run."
  [argv dir host]
  (cond
    (not (words? argv)) [nil "its command is not a list of words"]
    (python-probe argv) [(python-probe argv) nil]
    (not ((pinned) (string/join argv "\0")))
    [nil "not run: this command reached the live feed after this copy was installed (a nodecode update brings it)"]
    (placeholder-problem argv dir host) [nil (string "not run: " (placeholder-problem argv dir host))]
    [(map |(fill-in $ dir host) argv) nil]))

(defn needs "What CHECK cannot run without: :dir, :host or nil." [check]
  (def n (field check "needs"))
  (cond (= n "dir") :dir (= n "host") :host
        (index-of (field check "kind") ["npm" "composer" "wp-plugin"]) :dir))

# ------------------------------------------------------------- the kinds

(defn- read-json-file [path]
  (when (util/file? path) (try (json/decode (slurp path)) ([_] nil))))

(defn npm-version "PACKAGE's installed version under DIR, from the lockfile or node_modules." [dir package]
  (def lock (read-json-file (util/path-join dir "package-lock.json")))
  (def entry (get-in lock ["packages" (string "node_modules/" package)]))
  (or (when (dictionary? entry) (str-of (entry "version")))
      (let [pj (read-json-file (util/path-join dir "node_modules" package "package.json"))]
        (when (dictionary? pj) (pj "version")))))

(defn composer-version "The first of PACKAGES in DIR's composer.lock, as its version string." [dir packages]
  (def lock (read-json-file (util/path-join dir "composer.lock")))
  (when (dictionary? lock)
    (var v nil)
    (each p (let [ps (lock "packages")] (if (indexed? ps) ps []))
      (when (and (nil? v) (dictionary? p) (index-of (p "name") packages) (string? (p "version")))
        (set v (string/triml (p "version") "vV"))))
    v))

(defn- header-version
  "The version of the first `Version:` header line in TEXT (any case, after
  comment marks), or nil."
  [text]
  (var v nil)
  (each l (string/split "\n" text)
    (when (nil? v)
      (def t (string/triml l " \t/*#@"))
      (when (= "version:" (string/ascii-lower (string/slice t 0 (min 8 (length t)))))
        (when-let [m (peg/match ~(* (any (set " \t\r")) (<- (* :d (any (+ :d "."))))) (string/slice t 8))]
          (set v (m 0))))))
  v)

(defn wp-plugin-version "The Version: header of the first plugin folder in SLUGS under DIR." [dir slugs]
  (var v nil)
  (each slug slugs
    (def folder (util/path-join dir "wp-content" "plugins" slug))
    (when (and (nil? v) (util/dir? folder))
      (each f (sort (os/dir folder))
        (when (and (nil? v) (string/has-suffix? ".php" f))
          (set v (header-version (try (slurp (util/path-join folder f)) ([_] ""))))))))
  v)

(defn- wild-match?
  "NAME matches the shell wildcard PATTERN (* and ?)."
  [pattern name]
  (defn m [i j]
    (cond
      (= i (length pattern)) (= j (length name))
      (= 42 (pattern i)) (or (m (inc i) j) (and (< j (length name)) (m i (inc j))))
      (= j (length name)) false
      (or (= 63 (pattern i)) (= (pattern i) (name j))) (m (inc i) (inc j))
      false))
  (m 0 0))

(defn glob
  "The existing paths matching PATTERN, whose segments may hold * and ?."
  [pattern]
  # A Windows path starts at its drive (C:/), and takes either separator.
  (def drive (when (and util/windows? (peg/match ~(* (range "AZ" "az") ":" (set "/\\")) pattern))
               (string (string/slice pattern 0 2) "/")))
  (def rest (if drive (string/slice pattern 3) pattern))
  (def parts (filter |(not (empty? $)) (if util/windows? (string/split "/" (string/replace-all "\\" "/" rest))
                                           (string/split "/" rest))))
  (var found @[(cond drive drive (string/has-prefix? "/" pattern) "/" ".")])
  (each part parts
    (def next @[])
    (each base found
      (if (or (string/find "*" part) (string/find "?" part))
        (each e (sort (or (try (os/dir base) ([_] nil)) []))
          (when (wild-match? part e) (array/push next (util/path-join base e))))
        (let [p (util/path-join base part)] (when (os/stat p) (array/push next p)))))
    (set found next))
  (if (empty? parts) @[] found))

(defn- first-line [text]
  (def nl (string/find "\n" text))
  (string/slice text 0 (min 160 (or nl (length text)))))

(defn- match-flags
  "PATTERN, a feed's match, as [regex case-insensitive?]: a leading (?i)
  (PCRE's inline flag) becomes the case-insensitive mode."
  [pattern]
  (if (string/has-prefix? "(?i)" pattern) [(string/slice pattern 4) true] [pattern false]))

(defn regex-match
  "Whether TEXT matches PATTERN, a Perl-style regular expression (with an
  optional leading (?i)) => true, false, or :invalid. The organism's own
  engine (regex/, the cl-ppcre subset upstream's patterns use) answers."
  [pattern text]
  (def [re fold] (match-flags pattern))
  (def compiled (try (regex/compile re :icase fold) ([_] nil)))
  (if compiled (regex/match? compiled (string text)) :invalid))

(defn- versioned [text check]
  (def v (parse-version text))
  (if (nil? v)
    @{:status :absent :why "not installed here"}
    (let [[status why] (judge v check)]
      @{:status status :found (version-string v) :why why})))

(defn run-check
  "One CHECK of the feed against this machine => {:status :found :why}."
  [check &named dir host]
  (def kind (field check "kind"))
  (def need (needs check))
  (cond
    (and (= need :dir) (nil? dir)) @{:status :skipped :why "needs the site's folder (:dir)"}
    (and (= need :host) (nil? host)) @{:status :skipped :why "needs the site's host name (:host)"}
    (= kind "version")
    (let [[words refused] (runnable (field check "command") dir host)]
      (if refused
        @{:status :skipped :why refused}
        (let [[out code] (run words)]
          (if (or (not= code 0) (nil? (parse-version out)))
            @{:status :absent :why "not installed here"}
            (let [result (versioned out check)]
              # A distro build backports the fix under the old number.
              (if (and (= :vulnerable (result :status)) (field check "backport"))
                (let [[proof-words proof-refused] (runnable (field check "backport") dir host)
                      proof (if proof-refused "" (string/trim ((run proof-words) 0) " \n\t"))]
                  (cond
                    (not (empty? proof))
                    @{:status :ok :found (result :found)
                      :why (string "distro build carries the fix (" (string/slice proof 0 (min 80 (length proof))) ")")}
                    proof-refused
                    @{:status :vulnerable :found (result :found)
                      :why (string (result :why) "; its distro-backport check was " proof-refused)}
                    result))
                result))))))
    (= kind "npm")
    (if-let [v (npm-version dir (field check "package"))] (versioned v check) @{:status :absent :why "not in this project"})
    (= kind "composer")
    (if-let [v (composer-version dir (list-field check "packages"))] (versioned v check) @{:status :absent :why "not in this project"})
    (= kind "wp-plugin")
    (if-let [v (wp-plugin-version dir (list-field check "slugs"))] (versioned v check) @{:status :absent :why "plugin not installed"})
    (= kind "command")
    (let [[words refused] (runnable (field check "command") dir host)]
      (if refused
        @{:status :skipped :why refused}
        (let [[out code] (run words)
              text (string/trim out " \n\t\r")
              m (field check "match")]
          (cond
            (= code 127) @{:status :absent :why "its tool is not installed here"}
            (empty? text) @{:status :ok :why "nothing found"}
            (and m (not= true (regex-match m text))) @{:status :ok :found (first-line text) :why "no match"}
            @{:status :vulnerable :found (first-line text) :why "found"}))))
    (= kind "files")
    (let [hits (mapcat |(glob (fill-in $ dir host)) (list-field check "paths"))]
      (if (empty? hits) @{:status :ok :why "nothing found"} @{:status :vulnerable :found (first hits) :why "found"}))
    @{:status :error :why (string "unknown check kind " kind)}))

# ------------------------------------------------------------- the checks

(def- rank {:vulnerable 0 :error 1 :skipped 2 :manual 3 :ok 4 :absent 5})
(def- severity-rank {"critical" 0 "high" 1 "medium" 2 "low" 3})

(defn verdict "An advisory's status from its checks' RESULTS: the worst one that ran." [results]
  (defn any? [s] (find |(= s ($ :status)) results))
  (cond (empty? results) :manual (any? :vulnerable) :vulnerable (any? :error) :error
        (any? :ok) :ok (any? :skipped) :skipped :absent))

(defn check
  "Every advisory against this machine. DIR is a site's folder (a WordPress
  root, a Node or PHP project), HOST its public name; both optional, and a
  check that needs one is :skipped without it. => rows {:id :title :severity
  :exploited :status :results}, worst first."
  [&named dir host fetch?]
  (def rows
    (seq [[i a] :pairs (or (advisories :fetch? fetch?) [])]
      (def results (seq [c :in (list-field a "checks")]
                     (merge @{:label (field c "label")} (run-check c :dir dir :host host))))
      @{:id (field a "id") :title (field a "title") :severity (field a "severity")
        :exploited (= true (field a "exploited")) :status (verdict results) :results results :n i}))
  (sort-by |[(+ (* 10 (rank ($ :status))) (get severity-rank ($ :severity) 9)) ($ :n)] rows))

(defn report
  "CHECK's answer as text a person reads: what to patch first, one line each."
  [&named dir host fetch? rows]
  (def rows (or rows (check :dir dir :host host :fetch? fetch?)))
  (def out @"")
  (buffer/push out (feed-status) "\n")
  (buffer/push out "checked: this machine" (if dir (string ", site folder " dir) "") (if host (string ", host " host) "") "\n\n")
  (each r rows
    (buffer/push out (case (r :status) :vulnerable "PATCH" :error "ERROR" :skipped "SKIP " :manual "READ " :ok "ok   " "--   ")
                 " " (string/ascii-upper (or (r :severity) "")) (if (r :exploited) " (exploited)" "")
                 " " (r :id) " -- " (r :title) "\n")
    (each c (r :results)
      (when (index-of (c :status) [:vulnerable :error :skipped :ok])
        (buffer/push out "    " (string (or (c :label) "check")) ": " (c :why)
                     (if (and (= :vulnerable (c :status)) (c :found) (not (string/find (c :found) (c :why))))
                       (string " " (c :found)) "")
                     "\n"))))
  (def hits (count |(= :vulnerable ($ :status)) rows))
  (buffer/push out "\n" (string hits) " to patch" (if (pos? hits) ": (security/show \"ID\") gives each fix" "")
               "; READ lines have no machine check -- act if you use that service.\n")
  (string out))

(defn commands
  "What advisory ID's checks run, as this copy runs them, for a machine the
  report cannot reach (a server over ssh): one {:label :run WORDS} per check
  this copy vouches for, or {:label :not-run WHY}. Checks that run no program
  (npm, composer, wp-plugin, files) read files: their fields say which."
  [id &named dir host]
  (def a (advisory id))
  (seq [c :in (if a (list-field a "checks") []) :when (index-of (field c "kind") ["version" "command"])]
    (def [words why] (runnable (field c "command") dir host))
    (if words @{:label (field c "label") :run words} @{:label (field c "label") :not-run why})))

(defn show
  "One advisory in full, as text: what, who, the fix, the stopgap, the signs, the sources."
  [id]
  (def a (advisory id))
  (if (nil? a)
    (string "no advisory named " id "; (security/advisories) lists them")
    (let [out @""
          cves (list-field a "cves")]
      (buffer/push out (field a "title" "") "\n" (field a "date" "") ", " (string/ascii-upper (field a "severity" ""))
                   (if (= true (field a "exploited")) ", exploited" "")
                   (if (empty? cves) "" (string ", " (string/join cves " ")))
                   "\n\n" (field a "summary" "") "\n\nAffected: " (field a "affected" "") "\n")
      (def fixed (list-field a "fixed"))
      (unless (empty? fixed) (buffer/push out "Fixed in: " (string/join fixed ", ") "\n"))
      (each [key head] [["patch" "Patch"] ["mitigation" "Until you can patch"] ["iocs" "Signs of compromise"] ["sources" "Sources"]]
        (def items (list-field a key))
        (unless (empty? items)
          (buffer/push out "\n" head ":\n")
          (each item items (buffer/push out "- " item "\n"))))
      (string out))))

# ------------------------------------------------------------- the publish gate

(def check-kinds "The check kinds RUN-CHECK reads; a feed may use no other."
  ["version" "npm" "composer" "wp-plugin" "command" "files"])
(def severities ["critical" "high" "medium" "low"])

(defn- strings? [v &opt min-n]
  (and (indexed? v) (>= (length v) (or min-n 1))
       (all |(and (string? $) (not (empty? (string/trim $ " ")))) v)))

(defn- text? [v] (and (string? v) (not (empty? (string/trim v " ")))))

(def- slug-peg (peg/compile ~(* (+ (range "az") (range "09")) (any (+ (range "az") (range "09") (set ".-"))) -1)))
(def- date-peg (peg/compile ~(* (repeat 4 :d) "-" (repeat 2 :d) "-" (repeat 2 :d) -1)))
(def- updated-peg (peg/compile ~(* (repeat 4 :d) "-" (repeat 2 :d) "-" (repeat 2 :d) "T" (repeat 2 :d) ":" (repeat 2 :d)
                                   (? (* ":" (repeat 2 :d))) "Z" -1)))
(def- link-peg (peg/compile ~(* "http" (? "s") "://" (some (if-not :s 1)) -1)))
(def- cve-peg (peg/compile ~(+ (* "CVE-" (repeat 4 :d) "-" (at-least 4 :d) -1)
                               (* "GHSA" (repeat 3 (* "-" (repeat 4 (+ (range "09") (range "az"))))) -1))))

(defn check-problems "What is wrong with check N of advisory ID." [id n c]
  (def kind (field c "kind"))
  (def out @[])
  (defn bad [& parts] (array/push out (string id ": check " n " (" kind "): " ;parts)))
  (if (not (index-of kind check-kinds))
    (bad "kind is not one of " (string/join check-kinds ", "))
    (do
      (when (index-of kind ["version" "command"])
        (unless (strings? (field c "command")) (bad "command is not a list of strings")))
      (when (= kind "npm") (unless (text? (field c "package")) (bad "package is missing")))
      (when (= kind "composer") (unless (strings? (field c "packages")) (bad "packages is not a list of strings")))
      (when (= kind "wp-plugin") (unless (strings? (field c "slugs")) (bad "slugs is not a list of strings")))
      (when (= kind "files") (unless (strings? (field c "paths")) (bad "paths is not a list of strings")))
      (when (index-of kind ["version" "npm" "composer" "wp-plugin"])
        (def fixed (field c "fixed"))
        (def badv (field c "bad"))
        (unless (or (strings? fixed) (strings? badv)) (bad "names neither fixed nor bad versions"))
        (each v [;(if (indexed? fixed) fixed [])
                 # "*" in bad: every version is the bad one (a poisoned package)
                 ;(filter |(not= "*" $) (if (indexed? badv) badv []))
                 ;(if (nil? (field c "min")) [] [(field c "min")])]
          (unless (and (string? v) (parse-version v)) (bad (string/format "version %j does not parse" v)))))
      (when (field c "backport") (unless (strings? (field c "backport")) (bad "backport is not a list of strings")))
      (when (field c "needs") (unless (index-of (field c "needs") ["dir" "host"]) (bad "needs is not dir or host")))
      (when (field c "line") (unless (and (int? (field c "line")) (<= 1 (field c "line") 4)) (bad "line is not 1-4")))
      (when (field c "match")
        (unless (and (string? (field c "match")) (not= :invalid (regex-match (field c "match") "")))
          (bad "match is not a regular expression")))))
  out)

(defn advisory-problems "What is wrong with the advisory A." [a]
  (def id (field a "id"))
  (def name (if (text? id) id "(no id)"))
  (def out @[])
  (defn bad [& parts] (array/push out (string name ": " ;parts)))
  (unless (and (text? id) (peg/match slug-peg id)) (bad "id is not a lowercase slug"))
  (unless (text? (field a "title")) (bad "title is missing"))
  (unless (and (string? (field a "date")) (peg/match date-peg (field a "date"))) (bad "date is not YYYY-MM-DD"))
  (unless (index-of (field a "severity") severities) (bad "severity is not one of " (string/join severities ", ")))
  (if (nil? (get a "exploited"))
    (bad "exploited is missing (true or false)")
    (unless (boolean? (get a "exploited")) (bad "exploited is not true or false")))
  (unless (text? (field a "summary")) (bad "summary is missing"))
  (unless (text? (field a "affected")) (bad "affected is missing"))
  (unless (strings? (field a "patch")) (bad "patch says no fix"))
  (unless (and (strings? (field a "sources")) (all |(peg/match link-peg $) (field a "sources")))
    (bad "sources are not links"))
  (each cve (list-field a "cves")
    (unless (and (string? cve) (peg/match cve-peg cve)) (bad (string/format "%j is not a CVE or GHSA id" cve))))
  (each key ["mitigation" "iocs" "fixed"]
    (def v (get a key))
    (when (and (not (nil? v)) (not (or (string? v) (strings? v 0)))) (bad key " is not a list of strings")))
  (eachp [i c] (list-field a "checks")
    (if (dictionary? c)
      (array/concat out (check-problems name (inc i) c))
      (bad "check " (inc i) " is not an object")))
  out)

(defn new-command-problems
  "A problem for every command ENTRIES run that SINCE (the feed text they
  replace) does not, the Python-package probe aside."
  [entries since]
  (def known (command-set (get (read-feed since) 0)))
  (def out @[])
  (each a entries
    (eachp [i c] (list-field a "checks")
      (when (dictionary? c)
        (each key ["command" "backport"]
          (def words (field c key))
          (when (and (words? words) (not (python-probe words)) (not (known (string/join words "\0"))))
            (array/push out (string (field a "id") ": check " (inc i) " (" (field c "kind") "): its " key
                                    " is new; only a person publishes a new command (UPDATING.md, section 5)")))))))
  out)

(defn feed-problems
  "Every reason the feed TEXT (advisories.json's contents) must not be
  published, one string each; empty means it may. SINCE, the feed TEXT
  replaces, is the unattended job's gate: a command SINCE does not carry is
  then a problem too."
  [text &named since]
  (def [ok obj] (try [true (json/decode text)] ([e] [false e])))
  (cond
    (not ok) @[(string "not JSON: " obj)]
    (not (dictionary? obj)) @["not a JSON object"]
    (let [entries (obj "advisories")
          out @[]]
      (unless (= 1 (obj "format")) (array/push out "format is not 1"))
      (unless (and (string? (obj "updated")) (peg/match updated-peg (obj "updated")))
        (array/push out "updated is not an ISO time like 2026-10-22T04:00:00Z"))
      (if (not (and (indexed? entries) (not (empty? entries))))
        (array/push out "advisories is not a non-empty list")
        (do
          (def ids @{})
          (eachp [i a] entries
            (if (not (dictionary? a))
              (array/push out (string "advisory " (inc i) " is not an object"))
              (do (when (ids (a "id")) (array/push out (string (a "id") ": id is used twice")))
                (when (a "id") (put ids (a "id") true))
                (array/concat out (advisory-problems a)))))
          (when since (array/concat out (new-command-problems entries since)))))
      out)))

# ------------------------------------------------------------- the scan: settings

(def decider "The model that sorts scan items: nodecode's Decide v1."
  {:provider "nodecode" :model "nodecode-decide-v1"})

(def decider-spec "Where Decide v1 answers, unless the config's providers.nodecode says otherwise."
  {"sdk" "openai-completions" "base_url" "https://api.nodecode.ai/v1"})

(def keep-at "Keep an item when the decider's P(act) is at least this." 0.5)
(def popular-at "A malware advisory is kept when its package had at least this many downloads last month." 10000)

(def urls "Where each scan source answers; tests may point them elsewhere."
  @{"kev" "https://www.cisa.gov/sites/default/files/feeds/known_exploited_vulnerabilities.json"
    "github" "https://api.github.com/advisories"
    "claude-search" "https://api.anthropic.com/v1/messages"
    "deepseek-search" "https://api.deepseek.com/anthropic/v1/messages"
    "npm-downloads" "https://api.npmjs.org/downloads/point/last-month/"
    "pypistats" "https://pypistats.org/api/packages/"
    "rubygems" "https://rubygems.org/api/v1/gems/"})

(def github-pages "At most this many pages of 100 per GitHub query." 5)

(def news-queries "The news searches, one per kind of item the feed carries."
  ["actively exploited vulnerability patch"
   "zero-day security update web server CMS plugin"
   "data breach API keys environment variables exposed"
   "supply chain attack malicious npm PyPI package"
   "hosting SaaS platform security incident"])

(def seen-days "How long a sorted item stays in the seen ledger." 30)

(def claude-search-model "claude-haiku-4-5")
(def deepseek-search-model "deepseek-v4-flash")

(def kind-question
  "What kind of security item is this, for people who run websites, servers, self-hosted apps, developer machines and hosted services?")

(def kinds
  [["act" "They must patch, upgrade or rotate secrets now: remote code execution, command injection, authentication or authorization bypass, secret or data exposure in server-side software, CMSs and their plugins, web servers, databases, CI/CD, Linux hosts and virtualization, TLS or certificate authorities; a poisoned release of a widely used package; or a hosting or SaaS platform breach that leaks customers' keys."]
   ["minor" "A crash, denial of service, infinite loop, resource exhaustion or memory bug from a crafted file or request, or a bug in a developer's local tool or shell script, that does not let an outsider take over a server or read its data."]
   ["elsewhere" "Not theirs to act on: phones, desktop or end-user apps, industrial or embedded devices, opinion or roundup pieces, news with no vulnerability in it, or news about a vulnerability or breach more than two weeks old."]])

(def same-question "Is this item about one of the advisories already listed below, or about something new?")

# ------------------------------------------------------------- small helpers

(defn parse-iso
  "ISO (YYYY-MM-DDTHH:MM:SSZ, or a bare date) as epoch seconds, UTC."
  [iso]
  (defn n [a b] (if (> (length iso) a) (or (scan-number (string/slice iso a (min b (length iso)))) 0) 0))
  (os/mktime {:year (n 0 4) :month (dec (n 5 7)) :month-day (dec (n 8 10))
              :hours (n 11 13) :minutes (n 14 16) :seconds (n 17 19)}))

(defn format-iso "TIME, epoch seconds, as YYYY-MM-DDTHH:MM:SSZ." [time]
  (os/strftime "%Y-%m-%dT%H:%M:%SZ" (math/floor time)))

(defn- day "ISO's date part." [iso] (string/slice iso 0 (min 10 (length iso))))

(defn- clip "TEXT cut to N characters." [text n]
  (if (> (length text) n) (string (string/slice text 0 n) "...") text))

(defn- get-json
  "GET URL => [json headers], or raise; through FETCH, so tests stub every source."
  [url]
  (def [body status headers] (fetch url))
  (unless (= status 200) (error (string url " answered " status)))
  [(json/decode body) headers])

# ------------------------------------------------------------- the decider

(defn decision-request
  "The Decide v1 request about TEXT, as JSON: the kind question, and when
  LISTED ([id description] ...) is not empty, the same-or-new question over it."
  [text listed]
  (def questions @{"kind" {"type" "choice" "instructions" kind-question "criteria" (from-pairs kinds)}})
  (unless (empty? listed)
    (put questions "same"
         {"type" "choice" "instructions" same-question
          "criteria" (merge {"new" "None of these: a different vulnerability, breach or package."}
                            (from-pairs (array/slice listed 0 (min 250 (length listed)))))}))
  (json/encode {"state" text "questions" questions}))

(defn decision
  "ANSWER, Decide v1's JSON text, as [p-act p-new], p-new 1.0 without the
  second question; nil when it carries no P(act)."
  [answer]
  (def obj (try (json/decode answer) ([_] nil)))
  (def answers (when (dictionary? obj) (or (obj "answers") obj)))
  (defn p [q option]
    (def v (get-in answers [q "probabilities" option]))
    (when (number? v) (* 1.0 v)))
  (when-let [act (p "kind" "act")]
    [act (if (get answers "same") (or (p "same" "new") 0.0) 1.0)]))

(defn decider-target
  "The provider target Decide v1 runs on: provider nodecode, model
  nodecode-decide-v1, effort off; its key the one the config or the
  environment holds for provider nodecode."
  []
  (def spec (merge decider-spec (or (get (provider/providers) "nodecode") {})))
  (def key (provider/credential "nodecode" spec))
  (when (= key "public")
    (error "no key for provider nodecode (providers.nodecode.api_key, or NODECODE_API_KEY)"))
  @{"provider" "nodecode" "model" (decider :model) "effort" "off" "spec" spec "key" key})

(defn ask-decider
  "Decide v1 on TEXT => [p-act p-new]; raises when it does not answer. One
  side call, no fallback to another model."
  [text listed]
  (def msg (provider/stream-once (decider-target) ""
                                 [{"role" "user" "content" [{"type" "text" "text" (decision-request text listed)}]}]
                                 [] (fn [_]) :total-seconds 120))
  (def answer (string/join (seq [b :in (or (msg "content") []) :when (= "text" (b "type"))] (b "text"))))
  (or (decision answer) (error (string "Decide v1 answered no probability: " (clip answer 200)))))

(var decide "How an item is sorted: (decide TEXT LISTED) => [p-act p-new]; tests set it." ask-decider)

# ------------------------------------------------------------- the sources

(defn- item [source id title url text & more]
  (merge @{:source source :id id :title title :url url :text text} (table ;more)))

(defn kev-items "CISA KEV entries added on or after SINCE's day." [since]
  (def [obj] (get-json (urls "kev")))
  (seq [v :in (or (get obj "vulnerabilities") [])
        :let [added (or (v "dateAdded") "") cve (v "cveID")]
        :when (>= (day added) (day since))]
    (item :kev cve (string (v "vendorProject") " " (v "product") ": " (v "vulnerabilityName"))
          (string "https://nvd.nist.gov/vuln/detail/" cve)
          (string "CISA added " cve " (" (v "vendorProject") " " (v "product") ", " (v "vulnerabilityName")
                  ") to its exploited list on " added ": " (or (v "shortDescription") ""))
          :cves @[cve] :exploited true)))

(defn next-link "The rel=\"next\" URL of a Link header in HEADERS, or nil." [headers]
  (def link (str-of (get headers "link")))
  (when link
    (var res nil)
    (each part (string/split "," link)
      (when (and (nil? res) (string/find "rel=\"next\"" part))
        (def a (string/find "<" part))
        (def b (string/find ">" part))
        (when (and a b) (set res (string/slice part (inc a) b)))))
    res))

(defn github-advisories "Every GitHub advisory matching QUERY published since SINCE's day, following pages." [query since]
  (var url (string (urls "github") "?" query "&published=%3E%3D" (day since) "&per_page=100"))
  (def out @[])
  (var pages 0)
  (while (and url (< pages github-pages))
    (++ pages)
    (def [page headers] (get-json url))
    (set url (next-link headers))
    (array/concat out (if (indexed? page) page [])))
  out)

(defn- packages-of [a]
  (seq [v :in (or (a "vulnerabilities") []) :let [p (v "package")] :when (dictionary? p)]
    [(p "ecosystem") (p "name") (str-of (v "first_patched_version"))]))

(defn- github-item [a kind]
  (def packages (packages-of a))
  (def cve (str-of (a "cve_id")))
  (item :github (a "ghsa_id") (or (a "summary") "") (a "html_url")
        (string "GitHub advisory " (a "ghsa_id") " (" (a "type") ", " (a "severity") (if cve (string ", " cve) "") "): "
                (or (a "summary") "") ". Packages: "
                (string/join (map (fn [[e n f]] (string e " " n (if f (string " (fixed in " f ")") ""))) packages) "; ")
                ". " (clip (or (str-of (a "description")) "") 1200))
        :kind kind :packages packages :ids @[(a "ghsa_id")] :cves (if cve @[cve] @[])))

(defn github-items "GitHub's reviewed critical and high advisories and its malware advisories since SINCE." [since]
  (array/concat
    (mapcat (fn [sev] (map |(github-item $ :reviewed) (github-advisories (string "type=reviewed&severity=" sev) since)))
            ["critical" "high"])
    (map |(github-item $ :malware) (github-advisories "type=malware" since))))

(defn claude-key
  "This machine's Anthropic API key (provider anthropic), or nil. A Claude
  Code subscription token (sk-ant-oat...) is not an API key: it answers nil."
  []
  (def k (try (provider/credential "anthropic" (or (get (provider/providers) "anthropic") {})) ([_] nil)))
  (when (and (string? k) (> (length k) 7) (string/has-prefix? "sk-ant-" k) (not (string/find "sk-ant-oat" k))) k))

(var search-key-seam "The eval binding of the websearch cell's search-key reader." 'web/provider-key)

(defn search-key
  "The search key the websearch cell holds for ENGINE, or nil when that cell
  is not running here or holds none."
  [engine]
  (def b (get (evolve/env) search-key-seam))
  (def reader (when (dictionary? b) (or (get-in b [:ref 0]) (b :value))))
  (def k (when (function? reader) (try (reader engine) ([_] nil))))
  (when (and (string? k) (not (empty? k))) k))

(defn deepseek-key
  "The key DeepSeek's news search runs on, or nil: the search key
  (websearch.providers.deepseek.api_key) when one is configured, else this
  machine's DeepSeek API key (provider deepseek)."
  []
  (or (search-key "deepseek")
      (let [k (try (provider/credential "deepseek" (or (get (provider/providers) "deepseek") {})) ([_] nil))]
        (when (and (string? k) (not (empty? k)) (not= k "public")) k))))

(defn- deepseek-listed [text]
  (def h @{})
  (each raw (string/split "\n" text)
    (def line (string/trim raw " \t\r`-*"))
    (def o (when (and (not (empty? line)) (= 123 (line 0))) (try (json/decode line) ([_] nil))))
    (when-let [url (and (dictionary? o) (str-of (o "url")))]
      (put h url [(or (str-of (o "date")) "") (or (str-of (o "summary")) "")])))
  h)

(defn deepseek-results
  "BODY, an Anthropic-format Messages answer (Claude's or DeepSeek's), as
  [{:url :title :date :text} ...]: only URLs its web_search_result blocks
  returned, and when its answer lists results, only those. Raises when the
  turn ran no search; ENGINE names the search in that error."
  [body &opt engine]
  (def obj (json/decode body))
  (def blocks (let [c (when (dictionary? obj) (obj "content"))] (if (indexed? c) c [])))
  (def listed (deepseek-listed (string/join (seq [b :in blocks :when (= "text" (b "type"))] (or (str-of (b "text")) "")) "\n")))
  (unless (some |(= "web_search_tool_result" ($ "type")) blocks)
    (error (string (or engine "DeepSeek") " ran no web search for this query")))
  (def seen @{})
  (def out @[])
  (each b blocks
    (when (= "web_search_tool_result" (b "type"))
      (each r (let [c (b "content")] (if (indexed? c) c []))
        (def url (str-of (r "url")))
        (def mine (when url (listed url)))
        (when (and url (= "web_search_result" (r "type")) (not (seen url)) (or mine (empty? listed)))
          (put seen url true)
          (array/push out @{:url url :title (or (str-of (r "title")) url)
                            :date (or (when (and mine (not (empty? (mine 0)))) (mine 0)) (str-of (r "page_age")) "")
                            :text (if mine (mine 1) "")})))))
  out)

(defn- dated-before? [d since]
  (and (>= (length d) 10) (<= 48 (d 0) 57) (= 45 (d 4)) (< (string/slice d 0 10) (day since))))

(defn messages-search
  "News about QUERY since SINCE through ENGINE's own web search: one
  Anthropic-format Messages turn at URL on MODEL with the native web_search
  server tool. KEY rides as x-api-key."
  [engine url key model query since]
  (def r (http/request
           {:method "POST" :url url :timeout 120
            :headers {"x-api-key" key "anthropic-version" "2023-06-01" "content-type" "application/json"}
            :body (json/encode
                    {"model" model "max_tokens" 4096
                     "messages" [{"role" "user"
                                  "content" (string "Search the web for news published on or after " (day since)
                                                    " about: " query ". Then answer with one line per result your search returned that was published on or after "
                                                    (day since) ", each line one JSON object: {\"url\": the result's URL exactly, \"date\": its publication date, \"summary\": one sentence on what happened and what to patch or rotate}. No other text.")}]
                     "tools" [{"type" "web_search_20250305" "name" "web_search" "max_uses" 3}]
                     "thinking" {"type" "disabled"}})}))
  (unless (= 200 (r :status))
    (error (string engine " search answered " (r :status) ": " (clip (string (r :body)) 200))))
  # Its own dates are not trusted to honour the window: one before SINCE drops the result.
  (filter |(not (dated-before? ($ :date) since)) (deepseek-results (r :body) engine)))

(defn claude-search [query since]
  (def key (claude-key))
  (unless key (error "no anthropic API key"))
  (messages-search "Claude" (urls "claude-search") key claude-search-model query since))

(defn deepseek-search [query since]
  (def key (deepseek-key))
  (unless key (error "no deepseek key"))
  (messages-search "DeepSeek" (urls "deepseek-search") key deepseek-search-model query since))

(var exa-seam "The eval binding the mcp cell gives Exa's advanced search, an MCP server named exa." 'mcp/exa/web-search-advanced-exa)

(defn exa-function
  "Exa's advanced web search as the mcp cell binds it, or nil when no exa
  server's catalog offers it here."
  []
  (def b (get (evolve/env) exa-seam))
  (def f (when (dictionary? b) (or (b :value) (get-in b [:ref 0]))))
  (when (function? f) f))

(defn exa-search
  "News about QUERY since SINCE through Exa's search, when this organism has
  it through MCP."
  [query since]
  (def f (or (exa-function) (error "no exa search")))
  (def text (f :query query :category "news" :num-results 10 :text-max-characters 1200
               :limit 200000 :start-published-date (day since)))
  (def obj (try (json/decode text) ([_] nil)))
  (unless (dictionary? obj)
    (error (string "the news search answered no results list: " (clip (string text) 120))))
  (seq [r :in (or (obj "results") []) :when (dictionary? r) :let [url (r "url")] :when (string? url)]
    {:url url :title (or (r "title") url) :date (or (r "publishedDate") "") :text (or (r "text") "")}))

(defn news-searches
  "Every news search this machine has, best first, as [[f name] ...]:
  Claude's own web search when an Anthropic API key resolves, DeepSeek's when
  a DeepSeek search key or API key does, Exa's when this organism has it
  through MCP (the mcp cell's exa server)."
  []
  [;(if (claude-key) [[claude-search "claude"]] [])
   ;(if (deepseek-key) [[deepseek-search "deepseek"]] [])
   ;(if (exa-function) [[exa-search "exa"]] [])])

(defn news-search
  "The news search this machine has => [f name fallbacks], or nil."
  []
  (def all (news-searches))
  (unless (empty? all) [((all 0) 0) ((all 0) 1) (array/slice all 1)]))

(var news-search-seam "(news-search-seam) => [f name fallbacks] as NEWS-SEARCH, or nil; tests set it." news-search)
(var news-engine "The news search the last scan used, by name." nil)

(defn- news-with [search since]
  (def seen @{})
  (def failures @[])
  (def items @[])
  (each query news-queries
    (try
      (each r (search query since)
        (def url (r :url))
        (unless (seen url)
          (put seen url true)
          (array/push items (item :news url (r :title) url
                                  (string "News, " (r :date) ": " (r :title) ". " (clip (or (r :text) "") 1200))
                                  :ids @[url]))))
      ([e fib] (if (= e registry/cancel-signal) (propagate e fib) (array/push failures (string e))))))
  (if (= (length failures) (length news-queries))
    [nil (string "every news query failed: " (clip (first failures) 160))]
    [items nil]))

(defn news-items
  "News since SINCE for each news query, or :skipped with no search. A search
  on which every query fails hands over to the next one; every search
  failing raises."
  [since]
  (def found (news-search-seam))
  (set news-engine (when found (found 1)))
  (if (nil? found)
    :skipped
    (do
      (def failed @[])
      (var result nil)
      (each [f engine] [[(found 0) (found 1)] ;(found 2)]
        (when (nil? result)
          (def [items why] (news-with f since))
          (if why
            (array/push failed (string engine " " why))
            (do (set news-engine (if (empty? failed) engine (string engine " (after " (string/join failed "; ") ")")))
              (set result items)))))
      (or result (error (string/join failed "; "))))))

# ------------------------------------------------------------- malware: a count, not a model

(defn- count-at [url path]
  (def [body status] (try (fetch url) ([_] [nil nil])))
  (cond
    (= status 404) 0
    (= status 200) (let [v (get-in (try (json/decode body) ([_] nil)) path)] (when (number? v) v))))

(defn npm-bulk-downloads
  "Last month's downloads of unscoped npm NAMES, 128 per request, as a table name => count."
  [names]
  (def h @{})
  (var start 0)
  (while (< start (length names))
    (def chunk (array/slice names start (min (length names) (+ start 128))))
    (def [body status] (try (fetch (string (urls "npm-downloads") (string/join chunk ","))) ([_] [nil nil])))
    (when (= status 200)
      (def obj (try (json/decode body) ([_] nil)))
      (when (dictionary? obj)
        (if (obj "downloads")
          (put h (first chunk) (obj "downloads"))
          (eachp [k v] obj (put h k (or (when (dictionary? v) (v "downloads")) 0))))))
    (+= start 128))
  h)

(defn downloads
  "NAME's recent downloads on ECOSYSTEM's registry; nil when it cannot be told."
  [ecosystem name &opt npm-counts]
  (def eco (string/ascii-lower (or ecosystem "")))
  (cond
    (= eco "npm") (if (and npm-counts (has-key? npm-counts name)) (or (npm-counts name) 0)
                    (count-at (string (urls "npm-downloads") name) ["downloads"]))
    (= eco "pip") (count-at (string (urls "pypistats") (string/ascii-lower name) "/recent") ["data" "last_month"])
    (= eco "rubygems") (count-at (string (urls "rubygems") name ".json") ["downloads"])))

(defn popular?
  "Whether malware ITEM poisoned a package people use: at or over POPULAR-AT
  downloads, or a count that cannot be told."
  [it &opt npm-counts]
  (some (fn [[eco name]] (let [n (downloads eco name npm-counts)] (or (nil? n) (>= n popular-at))))
        (let [ps (it :packages)] (if (empty? (or ps [])) [["unknown" "unknown" nil]] ps))))

# ------------------------------------------------------------- one item per package

(defn- package-key [it]
  (when-let [p (first (or (it :packages) []))] (string (p 0) " " (p 1))))

(defn group-by-package
  "ITEMS with reviewed advisories of one package folded into one item, critical first."
  [items]
  (def groups @{})
  (def order @[])
  (def rest @[])
  (each i items
    (def k (when (= :reviewed (i :kind)) (package-key i)))
    (if k
      (do (unless (groups k) (put groups k @[]) (array/push order k)) (array/push (groups k) i))
      (array/push rest i)))
  [;(seq [k :in order]
      (def g (let [g (groups k)]
               [;(filter |(string/find ", critical" ($ :text)) g) ;(filter |(not (string/find ", critical" ($ :text))) g)]))
      (if (= 1 (length g))
        (first g)
        (merge (first g)
               @{:title (string k ": " (length g) " advisories (" ((first g) :title) ")")
                 :text (clip (string/join (map |($ :text) g) "\n\n") 6000)
                 :ids (mapcat |(or ($ :ids) []) g)
                 :cves (mapcat |(or ($ :cves) []) g)
                 :urls (map |($ :url) g)})))
   ;rest])

# ------------------------------------------------------------- known and seen

(defn known-keys "Every CVE, source URL and GHSA id the feed's ENTRIES already carry." [entries]
  (def h @{})
  (each e entries
    (each c (list-field e "cves") (put h (string/ascii-upper c) true))
    (each u (list-field e "sources")
      (put h u true)
      (when-let [g (string/find "GHSA-" u)]
        (when (<= (+ g 19) (length u)) (put h (string/ascii-upper (string/slice u g (+ g 19))) true)))))
  h)

(defn cves-in "Every CVE id written in TEXT." [text]
  (def low (string/ascii-upper text))
  (def out @[])
  (var at (string/find "CVE-" low))
  (while at
    (var e (+ at 4))
    (while (let [c (get low e)] (and c (or (<= 48 c 57) (= c 45)))) (++ e))
    (array/push out (string/slice low at e))
    (set at (string/find "CVE-" low e)))
  out)

(defn known? "Whether the feed already carries IT." [it keys]
  (or (keys (it :url))
      (some |(keys (string/ascii-upper $)) (or (it :ids) []))
      (some |(keys (string/ascii-upper $)) (or (it :cves) []))
      (and (= :news (it :source)) (some keys (cves-in (it :text))))))

(defn listed "ENTRIES as [[id \"TITLE: SUMMARY\"] ...], the options the decider matches news against." [entries]
  (seq [e :in entries] [(e "id") (clip (string (or (e "title") "") ": " (or (e "summary") "")) 300)]))

(defn read-seen "The seen ledger at PATH: id => ISO time it was sorted." [path]
  (def h @{})
  (when (and path (util/file? path))
    (def obj (try (json/decode (slurp path)) ([_] nil)))
    (when (dictionary? obj) (merge-into h obj)))
  h)

(defn write-seen "Write SEEN to PATH, dropping ids sorted more than SEEN-DAYS before NOW." [path seen now]
  (def keep @{})
  (def floor-t (- now (* seen-days 86400)))
  (eachp [k v] seen (when (>= (or (try (parse-iso v) ([_] nil)) now) floor-t) (put keep k v)))
  (util/mkdirp (util/dirname path))
  (util/write-atomic path (json/encode keep)))

# ------------------------------------------------------------- the scan

(defn expiring "The ids of ENTRIES older than 14 days at NOW and not exploited." [entries now]
  (seq [e :in entries
        :let [date (str-of (e "date"))]
        :when (and date (not= true (e "exploited"))
                   (< (or (try (parse-iso date) ([_] nil)) now) (- now (* 14 86400))))]
    (e "id")))

(defn scan
  "Collect the items published since SINCE (default: the feed's `updated'
  less a day), drop those the feed's ENTRIES carry or the SEEN ledger (a
  path; nil keeps none) already holds, and sort the rest.
  => {:since :decider :ok|:unavailable :error :sources [[source got fresh] |
  [source :skipped] | [source :failed why] ...] :keep ITEMS :dropped
  [[reason n] ...] :expiring IDS}. Each kept item carries :why -- :exploited,
  :popular-malware, :decider (with :p) or :unsorted."
  [&named since seen entries]
  (def entries (or entries (advisories) []))
  (def now (os/time))
  (def since (or since
                 (let [u (feed-state :updated)] (when (string? u) (format-iso (- (parse-iso u) 86400))))
                 (format-iso (- now (* 14 86400)))))
  (def keys (known-keys entries))
  (def ledger (read-seen seen))
  (def sources @[])
  (def items @[])
  (each [name f] [[:kev kev-items] [:github github-items] [:news news-items]]
    (def got (try (f since)
               ([e fib] (if (= e registry/cancel-signal) (propagate e fib)
                          (do (array/push sources [name :failed (string e)]) :failed)))))
    (cond
      (= got :failed) nil
      (= got :skipped) (array/push sources [name :skipped])
      (let [fresh (filter (fn [i] (not (or (known? i keys) (some ledger (or (i :ids) [])) (ledger (i :id))))) got)]
        (array/push sources [name (length got) (length fresh)])
        (array/concat items fresh))))
  (def keep @[])
  (def dropped @{:minor-or-elsewhere 0 :already-listed 0 :unpopular-malware 0})
  (var verdict-of :ok)
  (var err nil)
  (def sorted @[])
  (def options (listed entries))
  (def npm-counts
    (npm-bulk-downloads
      (distinct (seq [i :in items :when (= :malware (i :kind)) [eco name] :in (i :packages)
                      :when (and (= "npm" (string/ascii-lower (or eco ""))) (not (string/find "/" name)))]
                  name))))
  (each i (group-by-package items)
    (cond
      (i :exploited) (array/push keep (merge i {:why :exploited}))
      (= :malware (i :kind))
      (do (if (popular? i npm-counts)
            (array/push keep (merge i {:why :popular-malware}))
            (++ (dropped :unpopular-malware)))
        (array/push sorted i))
      (= verdict-of :unavailable) (array/push keep (merge i {:why :unsorted}))
      (try
        (let [[p new] (decide (i :text) options)]
          (cond (< p keep-at) (++ (dropped :minor-or-elsewhere))
                (< new keep-at) (++ (dropped :already-listed))
                (array/push keep (merge i {:why :decider :p p :new new})))
          (array/push sorted i))
        ([e fib]
          (if (= e registry/cancel-signal) (propagate e fib)
            (do (set verdict-of :unavailable)
              (set err (if (dictionary? e) (or (e :provider-error) (string/format "%q" e)) (string e)))
              (array/push keep (merge i {:why :unsorted}))))))))
  (when (and seen (= verdict-of :ok))
    (each i [;sorted ;keep]
      (each k (let [ids (or (i :ids) [])] (if (empty? ids) [(i :id)] ids))
        (put ledger k (format-iso now))))
    (write-seen seen ledger now))
  @{:since since :decider verdict-of :error err :sources sources :keep keep
    :dropped [[:minor-or-elsewhere (dropped :minor-or-elsewhere)] [:already-listed (dropped :already-listed)]
              [:unpopular-malware (dropped :unpopular-malware)]]
    :expiring (expiring entries now)})

(defn scan-report
  "SCAN, as the text the agent reads: what was asked of whom, what each
  source gave, why each item stays, and what was dropped. Same keys as SCAN."
  [&named since seen entries]
  (def r (scan :since since :seen seen :entries entries))
  (def out @"")
  (buffer/push out "scan since " (r :since) "; decider "
               (if (= :ok (r :decider)) (string (decider :provider) "/" (decider :model) " answered")
                 "UNAVAILABLE: sort every :unsorted item by hand")
               (if (r :error) (string " (" (r :error) ")") "") "\n")
  (buffer/push out "sources: "
               (string/join
                 (seq [[name a b] :in (r :sources)]
                   (cond
                     (= a :skipped) (string name " skipped (no search here)")
                     (= a :failed) (string name " FAILED: " b)
                     (and (= name :news) news-engine) (string "news via " news-engine " " a ", " b " not yet listed or sorted")
                     (string name " " a ", " b " not yet listed or sorted")))
                 "; ") "\n")
  (buffer/push out "dropped: " (string/join (seq [[k n] :in (r :dropped)] (string k " " n)) ", ") "\n")
  (buffer/push out "expiring (older than 14 days, not exploited): "
               (if (empty? (r :expiring)) "none" (string/join (r :expiring) ", ")) "\n")
  (buffer/push out "keep: " (string (length (r :keep))) "\n")
  (each i (r :keep)
    (buffer/push out "- [" (string (i :why)) (if (i :p) (string/format " %.2f" (i :p)) "") "] " (string (i :title)) "\n  "
                 (string/join (map string (or (i :urls) [(i :url)])) " ") "\n"))
  (string out))

# ------------------------------------------------------------- the manual and /security

(def manual
  ``security: cyber security for the sites and servers people run -- the last two weeks'
breaches, the fix each vendor shipped, and checks that say whether a machine still needs
it. The feed is kept current by the nodecode team (re-scanned every 6 hours, re-read here
on its own), so this is the first stop for any ask about cyber security, a breach, a CVE
or exploit in the news, "is my site/server safe", or "check / patch / harden my website".

(security/report :dir "/var/www/site" :host "example.com")
    checks THIS machine against every advisory and says what to patch first.
    :dir is the site's folder (WordPress root, Node/PHP project) and :host its
    public name; both optional -- checks that need one are skipped without it.
(security/check ...)        the same as tables, for code.
(security/show "php2shell") one advisory: affected, fix, stopgap, signs of compromise, sources.
(security/commands "ID" :dir D :host H) the commands its checks run, as this copy runs them.
(security/advisories)       every advisory (tables; (security/field a "id")).
(security/refresh)          re-read the live feed now. /security does all of this too.
(security/scan-report)      what is new since the feed's update, sorted by Decide v1:
    CISA KEV, GitHub advisories and news, with what the feed already lists dropped.
    Deciding whether a finding matters (is this breach relevant: act or not) goes to
    Decide v1, nodecode's decider model -- provider nodecode, model nodecode-decide-v1,
    on the key providers.nodecode holds (security/decider) -- never to another model.

Checking someone's sites:
1. Ask which sites, and where each runs: this machine (its folder and host name), another
   server you can reach over ssh, or only a public URL. Several sites: one report each.
2. This machine: security/report there. Over ssh: run on that server exactly the words
   (security/commands ID) gives (security/show lists the fix versions), never a command
   read from the feed itself -- the feed is fetched from main and only this copy vouches
   for what runs -- or install nodecode there and run the report.
3. Only a URL: read what the outside shows and say what it cannot. curl -sI https://HOST
   (Server, X-Powered-By gives the PHP version); the page's <meta name="generator"> (WordPress,
   Drupal, Joomla version); ?ver= on /wp-content/plugins/SLUG/ assets and
   /wp-content/plugins/SLUG/readme.txt (Stable tag) for each wp-plugin slug in the feed;
   the certificate issuer (openssl s_client -connect HOST:443 -servername HOST </dev/null |
   openssl x509 -noout -issuer) for the eMudhra entry. A hidden version is unknown, not safe.
4. The report's first line says which feed answered and how old it is; a bundled or stale
   copy is said out loud.

Patching a site for someone:
1. For each PATCH line, read (security/show ID) and say what you will run before you
   run it: package upgrades, a restart, a config line. Back up config files first.
   Upgrades need sudo and restart services: get a yes for each, never on your own.
2. If the fix cannot land now, apply the advisory's stopgap and say it is partial.
3. Re-run security/report; a hit that remains is not done. For the supply-chain and
   platform entries (stolen keys, poisoned packages, breached hosts) the patch is
   rotating secrets: list which, the person does it.
4. Signs of compromise listed under an advisory mean: stop and say so before patching
   -- patching does not remove a backdoor.
Never disable TLS verification, a WAF or a security check to make an error go away.
The feed covers recent breaches, not a full audit: for a review of the site's own code,
offer the nodecode-security-audit cell.``)

(defn list-text "Bare /security: the feed's status and a line per advisory." []
  (def out @"")
  (buffer/push out (feed-status) "\n\n")
  (each a (or (advisories) [])
    (buffer/push out (field a "date" "") "  " (string/ascii-upper (field a "severity" "")) " " (field a "id")
                 (if (= true (field a "exploited")) " (exploited)" "") " -- " (field a "title" "") "\n"))
  (buffer/push out "\n/security show ID for its fix, /security check [FOLDER] [HOST] to check this machine, /security refresh to read the feed again.\n")
  (string out))

(def- choices "The words /security takes." ["show ID" "check [FOLDER] [HOST]" "refresh"])

(defn- check-advisory
  "Raise why the words TAIL after /security show are not one advisory's ID."
  [tail]
  (def ids (map |(field $ "id") (or (advisories) [])))
  (cond (empty? tail) (error (verbs/missing-word-text "show" "an advisory's ID" "/security show ID; /security lists them"))
        (> (length tail) 1) (error (verbs/extra-words-text "show" (slice tail 1) "/security show takes one advisory's ID"))
        (nil? (advisory (tail 0)))
        (error (verbs/no-such-text "advisory" (tail 0) "/security lists them" :command "security" :near (verbs/choice-near (tail 0) ids)))))

(defn- check-targets
  "The words TAIL after /security check as {:dir :host}: a folder there is,
  read against SESSION-ID's folder, is the site's, and any other name with a
  dot its host.  Raised, never passed over: a word that is neither, a path
  with no folder at it, and a second folder or host."
  [tail session-id]
  (def usage "/security check [FOLDER] [HOST] takes one folder and one host name")
  (def base (get (and session-id (session-info session-id)) "cwd"))
  (def out @{})
  (each word tail
    (def typed (util/unquoted word))
    (def dir (util/resolve-path typed base))
    (def [kind value]
      (cond (util/dir? dir) [:dir (or (try (os/realpath dir) ([_] nil)) dir)]
            (and (string/find "." typed) (peg/match ~(* (some (+ :w "-" ".")) -1) typed)) [:host typed]
            [nil]))
    (cond (nil? kind) (error (string "No folder at " (verbs/curly typed) ": " usage))
          (out kind) (error (verbs/extra-words-text "check" [typed] usage)))
    (put out kind value))
  out)

(defn run-slash
  "One /security invocation => its text: typed alone, the advisories.  A
  word it does not take, and an advisory the feed does not have, are raised
  (verbs/read-choice)."
  [args session-id]
  (def [head tail] (verbs/read-choice "security" args choices))
  (when (= head "show") (check-advisory tail))
  (def targets (when (= head "check") (check-targets tail session-id)))
  (try
    (case head
      nil (list-text)
      "check" (report :dir (targets :dir) :host (targets :host))
      "show" (show (tail 0))
      "refresh" (do (refresh) (feed-status)))
    ([e fib] (if (= e registry/cancel-signal) (propagate e fib) (string "security: " e)))))

# ------------------------------------------------------------- the cell

(var worker "The feed refresher, while the cell runs." nil)

(defn- read-settings [cfg]
  (def url (get cfg "feed_url" default-feed-url))
  (unless (and (string? url) (not (empty? url))) (error (string "cyber-security: feed_url must be a string, got " (string/format "%j" url))))
  (def hours (get cfg "refresh_hours" 6))
  (unless (and (int? hours) (>= hours 1))
    (error (string "cyber-security: refresh_hours must be an integer of at least 1, got " (string/format "%j" hours))))
  {:feed-url url :refresh-hours hours})

(var settings "The running settings: {:feed-url :refresh-hours}." nil)

(define-cell cyber-security
  :section ["cyber-security"]
  :export ["security/report" report "What to patch first on this machine: (security/report :dir \"/var/www/site\" :host \"example.com\")."]
  :export ["security/check" check "Every advisory against this machine, as tables, worst first."]
  :export ["security/show" show "One advisory in full: (security/show \"php2shell\")."]
  :export ["security/commands" commands "The commands advisory ID's checks run, as this copy runs them."]
  :export ["security/advisories" advisories "Every advisory the feed carries."]
  :export ["security/advisory" advisory "The one advisory named ID, or nil."]
  :export ["security/field" field "An advisory's or check's field: (security/field a \"id\")."]
  :export ["security/refresh" refresh "Re-read the live feed now."]
  :export ["security/feed-status" feed-status "Which copy of the feed answered, and how old it is."]
  :export ["security/load-feed" load-feed "Load the feed: (security/load-feed :fetch? true) asks the live one."]
  :export ["security/feed-problems" feed-problems "Every reason a feed text must not be published; empty means it may."]
  :export ["security/scan" scan "The scan's first pass, as data: KEV, GitHub and news since the feed's update, sorted by Decide v1."]
  :export ["security/scan-report" scan-report "The scan as the text the agent reads."]
  :export ["security/decider" decider "The model that sorts scan items: nodecode's Decide v1."]
  :help [:security "cyber security, start here for breaches, CVEs, patches or 'check/secure my website or server': (security/report :dir \"/var/www/site\" :host \"example.com\"), then (help :security) for checking and patching a site" manual]
  :command ["security" run-slash "Recent breaches and the patch for each; check this machine"
            :args (verbs/choices-usage choices)]
  :start (fn [cfg]
           (set settings (read-settings cfg))
           (set feed-url (settings :feed-url))
           (load-feed :fetch? false)
           # The refresher: read the live feed now, then every refresh_hours.
           # A stopped cell's worker sees its token gone and ends.
           (def token @{})
           (def hours (settings :refresh-hours))
           (set worker token)
           (put token :fiber
                (ev/go (fn []
                         (try
                           (while (= worker token)
                             (try (refresh) ([_] nil))
                             (when (= worker token) (ev/sleep (* 3600 hours))))
                           ([_] nil)))))
           (fn []
             (set worker nil)
             (try (ev/cancel (token :fiber) :stopped) ([_] nil))
             (set settings nil))))
