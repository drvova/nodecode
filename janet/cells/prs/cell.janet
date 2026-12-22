# prs -- pull request triage: the verbs, the watch, /prs.
#
# SPDX-License-Identifier: MIT
# Derived from nodecode-prs in the Nodecode cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-prs, MIT).
#
# What a maintainer's prose would ask of a triage agent is what these verbs
# refuse to do otherwise.  prs/rank is the one write a rank turn has: four
# ranks, one label family, one review of event COMMENT at the head the model
# was shown (never an approval, never a change request), and a close only for
# three reasons, each with a citation checked against the repository before
# anything is written.  prs/prep runs the PR's code in a scratch clone whose
# push URL goes nowhere.  prs/merge lands the contributor's own PR.  prep and
# merge are the operator's: a session begun by the watch or by cron is
# refused them, read off the session's first turn.
#
# The watch is one fiber: it polls each watched repository's open PRs every
# poll_seconds, sorted by update and sent with the last listing's ETag, so
# GitHub answers 304 while nothing moved.  A head owes a turn when the PR is
# ready, someone else's and its newest rank marker names another sha; the turn
# is one submit into the PR's own session, prs-<repo>-<n>, with the command id
# `prs:<repo>#<n>:<sha>', which the log admits once.  In a PR's own session a
# snippet runs only when every form in it calls prs/show, prs/queue or
# prs/rank with literal arguments (a hook on the tool point).
#
# Every byte this cell moves to GitHub goes through (seams :http), so a test
# answers it and never opens a socket; the ingress, the clone and the calling
# session's source are seams too.  Every refusal passes through redact: the
# token never reaches the model.  Upstream's prs:queue, prs:show, prs:rank,
# prs:prep and prs:merge are prs/queue, prs/show, prs/rank, prs/prep and
# prs/merge here; a line comment is a struct {:path "file" :line N :body
# "text"}.  The API answers at https://api.github.com, or where the
# NODECODE_GITHUB_API_URL environment variable points.
#
# Config: "prs": {"repos": ["owner/name"], "token_file": "~/.nodecode/secrets/github-token",
#                 "checks": ["just lint"]}

# --- the settings, the refusal ------------------------------------------------------------

(def settings "The section as started, the token read once; empty while stopped." @{})

(defn redact "TEXT with the configured token replaced by [redacted]." [text]
  (def token (settings :token))
  (if (and token (pos? (length token))) (string/replace-all token "[redacted]" (string text)) (string text)))

(defn- fail [& parts] (error (redact (string ;parts))))
(defn- trimmed [s] (string/trim (string (or s ""))))
(defn- one-line [s cap]
  (def t (string/join (filter |(not= "" $) (map trimmed (string/split "\n" (string (or s ""))))) " "))
  (if (> (length t) cap) (string (string/slice t 0 (- cap 1)) "…") t))
(defn- clip [s n &opt disclose]
  (def s (string s))
  (if (> (length s) n)
    (string (string/slice s 0 n) "\n[… " (- (length s) n) " more characters" (if disclose (string "; " disclose) "") "]")
    s))
(defn- lines-of [s] (filter |(not= "" $) (string/split "\n" (string (or s "")))))
(defn- plural [n word] (string n " " word (if (= 1 n) "" "s")))

(def seams
  "The cell's edges, each one function a test replaces: :http (method url
  headers body) => [status headers text]; :submit (session prompt command-id
  source-id) => the admission's status; :clone-dir and :clone-url over a
  repo; :calling-source => the source kind that began the calling session."
  @{})

(def state
  "The live tables: :etags repo -> its last listing's ETag; :pulls repo -> its
  open PRs as last listed; :seen `repo#n:sha' -> settled; :marks `repo#n' ->
  [head mark]; :files `repo#n@sha' -> files; :running sessions whose rank
  turn may run; :login the token's own; :failing repos whose last poll
  failed; :watch the watch fiber's controls."
  @{})

(defn- clear-state []
  (each k [:etags :pulls :seen :marks :files] (put state k @{}))
  (put state :running @[])
  (put state :failing @[])
  (put state :login nil))

# --- GitHub ---------------------------------------------------------------------------------

(defn api-base "Where the REST API answers." []
  (or (os/getenv "NODECODE_GITHUB_API_URL") "https://api.github.com"))

(defn- http-default [method url headers body]
  (def r (http-request {:method method :url url :headers headers :body body :timeout 30}))
  [(r :status) (r :headers) (r :body)])

(defn token []
  (or (settings :token)
      (fail "no GitHub token: set token_env or token_file in the prs section of ~/.nodecode/config.jsonc, "
            "then (restart-cells)")))

(defn github-message
  "What GitHub said in an error BODY: its message and each error's own."
  [body]
  (def json (try (json-decode body) ([_] nil)))
  (if (dictionary? json)
    (string (or (json "message") "")
            ;(seq [e :in (or (json "errors") [])]
               (string "; " (if (dictionary? e) (or (e "message") (one-line (json-encode e) 200)) e))))
    (one-line (if (string? body) body "") 300)))

(defn api
  "One GitHub REST call: => [json status headers], JSON nil on a 304 or an
  empty answer.  PATH is absolute (\"/repos/...\") or a whole URL, a Link
  header's next page.  A status of 400 and up refuses with GitHub's words; a
  read GitHub answered 5xx is asked once more."
  [method path &named body etag]
  (def headers @{"authorization" (string "Bearer " (token))
                 "accept" "application/vnd.github+json"
                 "x-github-api-version" "2022-11-28"
                 "user-agent" "nodecode-prs"})
  (when etag (put headers "if-none-match" etag))
  (when body (put headers "content-type" "application/json"))
  (def url (if (string/has-prefix? "https://" path) path (string (api-base) path)))
  (var answer nil)
  (var attempt 0)
  (while (nil? answer)
    (++ attempt)
    (def r (try ((seams :http) method url headers (when body (json-encode body)))
             ([e] (fail "GitHub did not answer " method " " path ": " e))))
    (def status (r 0))
    (unless (and (= method "GET") (= attempt 1) (int? status) (>= status 500))
      (set answer r)))
  (def [status hs text] answer)
  (cond
    (= status 304) [nil status hs]
    (and (int? status) (< status 400))
    [(when (and text (pos? (length text))) (json-decode text)) status hs]
    (fail "GitHub answered " status " to " method " " path ": " (github-message text))))

(defn next-page "The URL a Link header names as rel=\"next\", or nil." [headers]
  (def link (and (dictionary? headers) (headers "link")))
  (when (string? link)
    (first (peg/match ~(any (+ (* "<" (<- (some (if-not ">" 1))) ">" (any (set " \t")) ";" (any (set " \t")) "rel=\"next\"") 1)) link))))

(defn api-all
  "Every page of the list at PATH as one array: => [items status headers],
  the first page's STATUS and HEADERS; ITEMS nil on a 304."
  [path &named etag]
  (def [page status headers] (api "GET" path :etag etag))
  (if (= status 304)
    [nil status headers]
    (let [items (array ;(or page []))]
      (var next (next-page headers))
      (while next
        (def [more _ more-headers] (api "GET" next))
        (array/concat items (or more []))
        (set next (next-page more-headers)))
      [items status headers])))

# --- names ------------------------------------------------------------------------------------

(def- repo-peg (peg/compile ~(* (some (+ :w (set "_.-"))) "/" (some (+ :w (set "_.-"))) -1)))

(defn check-repo [repo]
  (unless (and (string? repo) (peg/match repo-peg repo))
    (fail "a repository is \"owner/name\", not " (string/format "%j" repo)))
  repo)

(defn repo-path "\"/repos/REPO\" and the rest." [repo & parts] (string "/repos/" (check-repo repo) ;parts))
(defn key-of [repo n] (string repo "#" n))
(defn short [sha] (string/slice sha 0 (min 7 (length sha))))

(defn url-encode "TEXT percent-encoded for a URL path segment." [text]
  (def out @"")
  (each c (string text)
    (if (or (and (>= c (chr "a")) (<= c (chr "z"))) (and (>= c (chr "A")) (<= c (chr "Z")))
            (and (>= c (chr "0")) (<= c (chr "9"))) (index-of c (map chr ["-" "_" "." "~"])))
      (buffer/push-byte out c)
      (buffer/push out (string/format "%%%02X" c))))
  (string out))

# --- a pull request, as GitHub answers it -------------------------------------------------

(defn pull [repo n]
  (unless (and (int? n) (pos? n)) (fail "a pull request is a positive number, not " (string/format "%j" n)))
  ((api "GET" (repo-path repo "/pulls/" n)) 0))

(defn number-of [p] (p "number"))
(defn head-of [p] (get-in p ["head" "sha"]))
(defn author-of [p] (get-in p ["user" "login"]))
(defn title-of [p] (p "title"))
(defn label-names [p] (seq [l :in (or (p "labels") [])] (l "name")))

(defn open-pulls "REPO's open PRs, oldest first." [repo]
  ((api-all (repo-path repo "/pulls?state=open&sort=created&direction=asc&per_page=100")) 0))

(defn pull-files "The files PR N of REPO touches at HEAD, with their patches; kept by head." [repo n head]
  (def k (string (key-of repo n) "@" head))
  (or ((state :files) k)
      (let [files ((api-all (repo-path repo "/pulls/" n "/files?per_page=100")) 0)]
        (put-in state [:files k] files)
        files)))

(defn file-names [files] (map |($ "filename") files))

(defn marker "The line a rank's review ends with: the only record of a rank." [sha rank]
  (string "<!-- nodecode-prs sha=" sha " rank=" rank " -->"))

(def- marker-peg
  (peg/compile ~(any (+ (* "<!-- nodecode-prs sha=" (<- (repeat 40 (range "09" "af"))) " rank=" (<- (* "p" (range "03"))) " -->") 1))))

(defn marker-of "[sha rank] the marker in TEXT names, or nil." [text]
  (when (string? text)
    (def m (peg/match marker-peg text))
    (when (and m (>= (length m) 2)) [(m (- (length m) 2)) (last m)])))

(defn- strip-markers [text]
  (trimmed (peg/replace-all ~(* "<!-- nodecode-prs " (any (if-not "-->" 1)) "-->") "" text)))

(defn last-mark
  "The newest review on PR N carrying the marker: {:sha :rank :text :url}, or nil."
  [repo n]
  (var found nil)
  (each review ((api-all (repo-path repo "/pulls/" n "/reviews?per_page=100")) 0)
    (def body (review "body"))
    (when-let [[sha rank] (marker-of body)]
      (set found {:sha sha :rank rank :text (strip-markers body) :url (review "html_url")})))
  found)

(defn mark "The newest rank PR N of REPO carries, read once per HEAD." [repo n head]
  (def entry ((state :marks) (key-of repo n)))
  (if (and entry (= (entry 0) head))
    (entry 1)
    (let [m (last-mark repo n)]
      (put-in state [:marks (key-of repo n)] [head m])
      m)))

# --- time -----------------------------------------------------------------------------------

(defn iso-seconds "The epoch seconds of an ISO-8601 UTC time, or nil." [iso]
  (when-let [m (and (string? iso)
                    (peg/match ~(* (<- 4) "-" (<- 2) "-" (<- 2) "T" (<- 2) ":" (<- 2) ":" (<- 2)) iso))]
    (def [y mo d h mi s] (map scan-number m))
    (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds s})))

(defn duration-text "SECONDS, coarse: its largest unit." [seconds]
  (def s (max 0 (math/floor seconds)))
  (cond (>= s 86400) (string (div s 86400) "d") (>= s 3600) (string (div s 3600) "h")
        (>= s 60) (string (div s 60) "m") (string s "s")))

(defn age [iso &opt now]
  (if-let [then (iso-seconds iso)] (duration-text (- (or now (os/time)) then)) "?"))

# --- reading ---------------------------------------------------------------------------------

(defn resolve-repo "REPO, else the one repository the section watches, else a refusal." [repo]
  (cond
    repo (check-repo repo)
    (= 1 (length (settings :repos))) ((settings :repos) 0)
    (fail "name the repository: :repo \"owner/name\""
          (if (empty? (settings :repos)) "" (string " (watched: " (string/join (settings :repos) ", ") ")")))))

(defn expect-head "HEAD, when SHA is nil or names it; a refusal when the PR moved past SHA." [repo n head sha]
  (when (and sha (not (and (string? sha) (>= (length sha) 7) (string/has-prefix? sha head))))
    (fail (key-of repo n) " moved: its head is " (short head) " now, not " sha
          "; a request for the new head is on its way"))
  head)

(def unattended-sources "Sources whose sessions may not prep or merge: nobody is watching them." ["prs" "cron"])

(defn session-source-kind "The source kind of SESSION's first turn, or nil." [session]
  (when session
    (when-let [e (find |(= "turn.started" ($ "type")) (session-facts session))]
      (get-in e ["payload" "source" "kind"]))))

(defn refuse-unattended [verb]
  (def source ((seams :calling-source)))
  (when (index-of source unattended-sources)
    (fail "(prs/" verb ") is the operator's: this session was begun by " source ", which runs unattended")))

(defn rank-state "Where PULL stands: draft, unranked, the rank at its head, or pushed since." [repo p]
  (def head (head-of p))
  (def m (when (not (p "draft")) (mark repo (number-of p) head)))
  (cond (p "draft") "draft"
        (nil? m) "unranked"
        (= (m :sha) head) (string (m :rank) " at " (short head))
        (string (m :rank) " at " (short (m :sha)) ", pushed since")))

(defn state-order [s]
  (cond (peg/match ~(* "p" (range "03") " at " (some (range "09" "af")) -1) s) (scan-number (string/slice s 1 2))
        (= s "unranked") 4
        (= s "draft") 6
        5))

(defn queue-text [repo]
  (def rows (map |[(rank-state repo $) $] (open-pulls repo)))
  (if (empty? rows)
    (string repo ": no open pull requests")
    (string repo ": " (length rows) " open"
            ;(seq [[s p] :in (sort-by |(state-order ($ 0)) rows)]
               (string "\n#" (number-of p) "  " s "  " (age (p "created_at")) "  @" (author-of p)
                       " (" (string/ascii-lower (or (p "author_association") "")) ")  " (one-line (title-of p) 80))))))

(defn queue
  "Every open PR of REPO -- of every watched repository when nil -- one line each, p0 first."
  [&opt repo]
  (def repos (if repo [(check-repo repo)] (settings :repos)))
  (when (empty? (or repos [])) (fail "no repository is watched: (prs/queue \"owner/name\")"))
  (string/join (map queue-text repos) "\n\n"))

(defn checks-line "The check runs at HEAD as one line." [repo head]
  (def runs (or (get ((api "GET" (repo-path repo "/commits/" head "/check-runs?per_page=100")) 0) "check_runs") []))
  (def failed (seq [r :in runs :when (index-of (r "conclusion") ["failure" "timed_out" "cancelled" "action_required"])] (r "name")))
  (if (empty? runs)
    "none"
    (string (length (filter |(index-of ($ "conclusion") ["success" "neutral" "skipped"]) runs)) " passed, "
            (length failed) " failed" (if (empty? failed) "" (string " (" (string/join failed ", ") ")")) ", "
            (length (filter |(not= "completed" ($ "status")) runs)) " pending")))

(defn overlaps
  "The other open PRs of REPO touching any of FILES, one phrase each; a PR
  whose files GitHub would not list is named as unread, not a failure."
  [repo n files]
  (def mine (file-names files))
  (def out @[])
  (each other (open-pulls repo)
    (def m (number-of other))
    (unless (= m n)
      (def theirs (try (file-names (pull-files repo m (head-of other))) ([_] :unread)))
      (if (= theirs :unread)
        (array/push out (string "#" m " (its files could not be read)"))
        (let [shared (filter |(index-of $ theirs) mine)]
          (unless (empty? shared)
            (array/push out (string "#" m " " (string/format "%j" (one-line (title-of other) 60)) " ("
                                    (string/join (array/slice shared 0 (min 3 (length shared))) ", ")
                                    (if (> (length shared) 3) ", ..." "") ")")))))))
  out)

(def diff-limit "How much of the diff a dossier carries; (prs/prep N) holds the rest." 40000)

(defn diff-text [files]
  (clip (string/join (seq [f :in files]
                       (string "=== " (f "filename") " (" (f "status") " +" (or (f "additions") 0) " -" (or (f "deletions") 0) ")\n"
                               (or (f "patch") "(no patch: binary, or too large for the API)") "\n"))
                     "")
        diff-limit "(prs/prep N) checks the whole change out"))

(defn dossier "Everything a rank reads about PR N of REPO, as one text." [repo n]
  (def p (pull repo n))
  (def head (head-of p))
  (def files (pull-files repo n head))
  (def m (mark repo n head))
  (def over (overlaps repo n files))
  (def body (or (p "body") ""))
  (def labels (label-names p))
  (string "PR " (key-of repo n) ": " (title-of p) "\n"
          "by @" (author-of p) " (" (string/ascii-lower (or (p "author_association") "")) "), opened "
          (age (p "created_at")) " ago, updated " (age (p "updated_at")) " ago\n"
          "head " (short head) " (" (get-in p ["head" "label"]) ") onto " (get-in p ["base" "ref"]) "; +"
          (or (p "additions") 0) " -" (or (p "deletions") 0) " in " (plural (length files) "file")
          "; mergeable: " (or (p "mergeable_state") "unknown") (if (p "draft") "; draft" "") "\n"
          "labels: " (if (empty? labels) "none" (string/join labels ", ")) "\n"
          "checks at head: " (checks-line repo head) "\n"
          "last rank: " (if m
                          (string (m :rank) " at " (short (m :sha)) (if (= (m :sha) head) "" ", pushed since")
                                  " (" (m :url) ")\n" (clip (m :text) 1500))
                          "none") "\n"
          (if (empty? over) "" (string "overlaps open PRs: " (string/join over "; ") "\n"))
          "\n--- description ---\n" (if (pos? (length (trimmed body))) (clip body 4000 "the rest is on GitHub") "(none)")
          "\n\n--- files ---\n"
          (string/join (seq [f :in files]
                         (string (f "status") " +" (or (f "additions") 0) " -" (or (f "deletions") 0) "  " (f "filename") "\n")) "")
          "\n--- diff ---\n" (diff-text files)))

(defn show "PR N whole: who, what, checks, overlapping PRs, the last rank, the diff." [n &named repo]
  (dossier (resolve-repo repo) n))

# --- the one write a rank turn has --------------------------------------------------------------

(def ranks ["p0" "p1" "p2" "p3"])

(defn rank-name [rank]
  (def name (when (or (string? rank) (keyword? rank) (symbol? rank)) (string/ascii-lower (string rank))))
  (or (find |(= name $) ranks) (fail "a rank is :p0, :p1, :p2 or :p3, not " (string/format "%j" rank))))

(defn cited-number [cite]
  (when-let [m (peg/match ~(* (? "#") (<- (some :d)) -1) (trimmed cite))] (scan-number (m 0))))

(defn cited-sha [cite]
  (def c (trimmed cite))
  (when (peg/match ~(* (between 7 40 (range "09" "af")) -1) c) c))

(defn on-default-branch? "Whether commit SHA is in the history of REPO's default branch." [repo sha]
  (def default (((api "GET" (repo-path repo "")) 0) "default_branch"))
  (truthy? (index-of (((api "GET" (repo-path repo "/compare/" sha "..." default)) 0) "status") ["ahead" "identical"])))

(defn close-line
  "The line a closing review opens with, CITE checked against REPO first.
  Three reasons, each with a citation a reader can follow; any other close
  is the operator's, not a rank's."
  [repo n close cite]
  (def reason (when (or (string? close) (keyword? close) (symbol? close))
                (find |(= (string/ascii-lower (string close)) $) ["on-main" "duplicate" "cannot-reproduce"])))
  (unless reason
    (fail ":close is :on-main, :duplicate or :cannot-reproduce, not " (string/format "%j" close)
          "; any other close is the operator's"))
  (def cite (when (string? cite) cite))
  (def number (when cite (cited-number cite)))
  (def sha (when cite (cited-sha cite)))
  (case reason
    "duplicate"
    (do (unless (and number (not= number n))
          (fail ":close :duplicate needs :cite \"#N\", the PR or issue this one repeats"))
      (api "GET" (repo-path repo "/issues/" number))
      (string "Closing as a duplicate of #" number "."))
    "on-main"
    (do (unless sha (fail ":close :on-main needs :cite, the commit on the default branch that already has this"))
      (unless (on-default-branch? repo sha)
        (fail sha " is not on " repo "'s default branch; :close :on-main cites a commit that is"))
      (string "Closing: the default branch already has this change, as " sha "."))
    "cannot-reproduce"
    (do (unless sha (fail ":close :cannot-reproduce needs :cite, the commit the problem was tried at"))
      (api "GET" (repo-path repo "/commits/" sha))
      (string "Closing: the problem does not reproduce at " sha "."))))

(defn review-comments "COMMENTS, {:path :line :body} structs, as the review's line comments." [comments]
  (seq [c :in comments]
    (def ok (and (dictionary? c) (string? (c :path)) (int? (c :line)) (pos? (c :line)) (string? (c :body))))
    (unless ok (fail "a comment is {:path \"file\" :line N :body \"text\"}, not " (string/format "%j" c)))
    @{"path" (c :path) "line" (c :line) "side" "RIGHT" "body" (c :body)}))

(defn set-rank-label "PR N wears review:RANK and no other review:p label." [repo n p rank]
  (def label (string "review:" rank))
  (def names (label-names p))
  (each stale names
    (when (and (peg/match ~(* "review:p" (range "03") -1) stale) (not= stale label))
      (api "DELETE" (repo-path repo "/issues/" n "/labels/" (url-encode stale)))))
  (unless (index-of label names)
    (api "POST" (repo-path repo "/issues/" n "/labels") :body @{"labels" [label]}))
  label)

(defn rank
  "Rank PR N: the review:RANK label and one COMMENT review at its head; with
  CLOSE, closed citing CITE."
  [n rank &named repo sha review comments close cite]
  (def repo (resolve-repo repo))
  (def rank (rank-name rank))
  (def p (pull repo n))
  (def head (expect-head repo n (head-of p) sha))
  (unless (= "open" (p "state")) (fail (key-of repo n) " is " (p "state") ", not open"))
  (unless (and (string? review) (pos? (length (trimmed review))))
    (fail ":review is what the author reads, and it is empty"))
  (def lines (when comments (review-comments comments)))
  (def closing (when close (close-line repo n close cite)))
  (def body (string (if closing (string closing "\n\n") "") (trimmed review) "\n\n" (marker head rank)))
  (def posted ((api "POST" (repo-path repo "/pulls/" n "/reviews")
                    :body (merge @{"commit_id" head "event" "COMMENT" "body" body}
                                 (if lines {"comments" lines} {}))) 0))
  (def url (get posted "html_url"))
  (put-in state [:marks (key-of repo n)] [head {:sha head :rank rank :text (trimmed review) :url url}])
  (set-rank-label repo n p rank)
  (when closing (api "PATCH" (repo-path repo "/pulls/" n) :body @{"state" "closed"}))
  (notice (string "prs " (key-of repo n) " ranked " rank (if closing " and closed" "") ": "
                  (one-line (first (lines-of (trimmed review))) 120)) :level :info)
  (string (key-of repo n) " ranked " rank " at " (short head) ": label review:" rank ", review " url
          (if closing (string "; closed: " closing) "")))

# --- the operator's two ---------------------------------------------------------------------

(defn- clone-dir-default [repo]
  (home-path "cache" "prs" (string/replace-all "/" "-" (check-repo repo))))

(defn- clone-url-default [repo] (string "https://github.com/" repo ".git"))

(defn git-environment "The token as an http header only git sees, never on a command line." []
  {"GIT_TERMINAL_PROMPT" "0" "GIT_CONFIG_COUNT" "1"
   "GIT_CONFIG_KEY_0" "http.https://github.com/.extraheader"
   "GIT_CONFIG_VALUE_0" (string "AUTHORIZATION: basic " (base64-encode (string "x-access-token:" (token))))})

(defn git "git ARGS in DIR: => its output, or a refusal with its error output." [dir & args]
  (def r (run-bounded ["git" ;args] :directory dir :seconds 300 :env (git-environment)))
  (unless (= 0 (r :code))
    (fail "git " (string/join args " ") " " (if (= :timeout (r :code)) "timed out" (string "exited " (r :code)))
          ": " (trimmed (r :err))))
  (r :out))

(defn- mkdirs [dir]
  (var acc "")
  (each part (string/split "/" dir)
    (set acc (if (= acc "") (if (= part "") "/" part) (string acc (if (string/has-suffix? "/" acc) "" "/") part)))
    (unless (or (= acc "") (os/stat acc)) (os/mkdir acc))))

(defn ensure-clone [repo dir]
  (unless (os/stat (string dir "/.git"))
    (mkdirs dir)
    (git dir "init" "--quiet")
    (git dir "remote" "add" "origin" ((seams :clone-url) repo))
    # Nothing here pushes, and the clone could not if something did.
    (git dir "remote" "set-url" "--push" "origin" "prs-never-pushes")))

(defn rebase "Rebase DIR's HEAD onto ONTO: [true] or [false conflicts] after an abort." [dir onto]
  (def r (run-bounded ["git" "-c" "user.name=nodecode-prs" "-c" "user.email=prs@nodecode.invalid"
                       "-c" "commit.gpgsign=false" "rebase" "--quiet" onto] :directory dir :seconds 300))
  (if (= 0 (r :code))
    [true nil]
    (let [conflicts (lines-of (git dir "diff" "--name-only" "--diff-filter=U"))]
      (run-bounded ["git" "rebase" "--abort"] :directory dir)
      [false conflicts])))

(defn run-check "COMMAND through sh in DIR under the check limit: a pass line, or a FAIL line and its output's tail." [dir command]
  (def t0 (os/clock :monotonic))
  (def r (run-bounded (util/shell-argv (string "exec 2>&1; " command)) :directory dir :seconds (* 60 (settings :check-minutes))))
  (def took (duration-text (- (os/clock :monotonic) t0)))
  (if (= 0 (r :code))
    (string "pass  " command " (" took ")")
    (let [ls (lines-of (r :out))]
      (string "FAIL  " command " (" (if (= :timeout (r :code)) "timed out" (string "exit " (r :code))) ", " took ")"
              ;(seq [l :in (array/slice ls (max 0 (- (length ls) 20)))] (string "\n      " l))))))

(defn prep
  "PR N checked out in the repository's scratch clone, rebased onto its
  base, the checks run there.  Never pushes."
  [n &named repo]
  (refuse-unattended "prep")
  (def repo (resolve-repo repo))
  (def p (pull repo n))
  (def base (get-in p ["base" "ref"]))
  (def dir ((seams :clone-dir) repo))
  (def branch (string "pr-" n))
  (ensure-clone repo dir)
  (git dir "fetch" "--quiet" "origin" (string "+refs/heads/" base ":refs/remotes/origin/" base)
       (string "+refs/pull/" n "/head:refs/prs/" n))
  (git dir "checkout" "--quiet" "--force" "--detach" (string "refs/prs/" n))
  (def [rebased conflicts] (rebase dir (string "origin/" base)))
  (if (not rebased)
    (string (key-of repo n) " does not rebase onto " base ": conflicts in " (string/join conflicts ", ")
            "; " dir " is at the PR's own head")
    (do
      (git dir "branch" "--force" branch "HEAD")
      (def checks (settings :checks))
      (string (key-of repo n) " rebased onto " base " in " dir ", branch " branch "\n"
              (trimmed (git dir "diff" "--stat" (string "origin/" base) "HEAD")) "\n"
              (if (empty? checks) "checks: none configured (prs.checks)"
                (string "checks:" ;(seq [c :in checks] (string "\n  " (run-check dir c)))))))))

(defn merge-pr
  "Merge PR N, the contributor's own commits, as \"Merge PR #N: title (@author)\"."
  [n &named repo sha method]
  (refuse-unattended "merge")
  (def repo (resolve-repo repo))
  (def p (pull repo n))
  (def head (expect-head repo n (head-of p) sha))
  (def method (let [m (or method (settings :merge-method))] (if (keyword? m) (string m) m)))
  (def title (string "Merge PR #" n ": " (title-of p) " (@" (author-of p) ")"))
  (unless (index-of method ["squash" "merge" "rebase"])
    (fail ":method is \"squash\", \"merge\" or \"rebase\", not " (string/format "%j" method)))
  (when (p "draft") (fail (key-of repo n) " is a draft: its author has not asked for a merge"))
  (def merged ((api "PUT" (repo-path repo "/pulls/" n "/merge")
                    :body @{"commit_title" title "merge_method" method "sha" head}) 0))
  (notice (string "prs " (key-of repo n) " merged: " title) :level :info)
  (string (key-of repo n) " merged (" method ") as " (short (or (get merged "sha") "")) ": " title))

# --- the watch ---------------------------------------------------------------------------------

(defn pr-session [repo n]
  (string "prs-" (string/ascii-lower (peg/replace-all ~(some (if-not (+ :w) 1)) "-" repo)) "-" n))

(defn- submit-default [session prompt command-id source-id]
  ((submit-turn session prompt :command-id command-id :source {"kind" "prs" "id" source-id}) :status))

(defn ensure-session "SESSION standing by, pinned to the section's model, unless it exists." [session repo]
  (unless (session-info session)
    (def dir ((seams :clone-dir) repo))
    (mkdirs dir)
    (create-session :id session :cwd dir :kind "prs"
                    :target (when (or (settings :model) (settings :provider))
                              {"provider" (settings :provider) "model" (settings :model)}))))

(defn rank-request
  "The line every rank request opens with.  Data, so a layer can reword it."
  [key-text short-head n repo head budget]
  (string "[prs: rank " key-text " at " short-head ". This session is the pull request's record: each push brings a new "
          "request here, and what was said before is above. The dossier below is everything the rank "
          "needs; do not run the PR's code. Call, once:\n"
          "  (prs/rank " n " :pN :repo " (string/format "%j" repo) " :sha " (string/format "%j" head) " :review \"...\")\n"
          "p0 merge now (small, right, fixes something); p1 merge this week; p2 worth landing after "
          "changes; p3 unlikely to land. The review is what the author reads: what is right, what blocks, "
          "what to change, in plain words. Add :comments [{:path \"file\" :line N :body \"...\"}] for lines "
          "of the diff. Close only with :close :duplicate :cite \"#N\", :close :on-main :cite \"<commit>\" or "
          ":close :cannot-reproduce :cite \"<commit>\". Then answer with the rank and one line why. You "
          "have " budget ".]"))

(defn submit-rank "One rank turn for PULL's head: => the admission's status." [repo p]
  (def n (number-of p))
  (def head (head-of p))
  (def session (pr-session repo n))
  (ensure-session session repo)
  (def status ((seams :submit) session
                (string (rank-request (key-of repo n) (short head) n repo head (duration-text (* 60 (settings :turn-minutes))))
                        "\n\n" (dossier repo n))
                (string "prs:" (key-of repo n) ":" head)
                (key-of repo n)))
  (when (and (index-of status ["accepted" "queued"]) (not (index-of session (state :running))))
    (array/push (state :running) session))
  status)

(defn list-changes "REPO's open PRs, listed again only when the first page's ETag moved." [repo]
  (def [pulls status headers]
    (api-all (repo-path repo "/pulls?state=open&sort=updated&direction=desc&per_page=100")
             :etag ((state :etags) repo)))
  (if (= status 304)
    ((state :pulls) repo)
    (do (put-in state [:etags repo] (when (dictionary? headers) (headers "etag")))
      (put-in state [:pulls repo] pulls)
      pulls)))

(defn owed? "Whether the watch still has to settle PULL's head." [repo p]
  (and (not (p "draft"))
       (not= (author-of p) (state :login))
       (not ((state :seen) (string (key-of repo (number-of p)) ":" (head-of p))))))

(defn- active? [session] (truthy? (or (running-turn-id session) (not (empty? (queued-turns session))))))

(defn poll-repo [repo]
  (unless (state :login) (put state :login (((api "GET" "/user") 0) "login")))
  (put state :running (filter active? (state :running)))
  (var stop false)
  (each p (sort-by |($ "created_at") (filter |(owed? repo $) (or (list-changes repo) [])))
    (when (>= (length (state :running)) (settings :concurrent)) (set stop true))
    (unless stop
      (def m (mark repo (number-of p) (head-of p)))
      (unless (= (get m :sha) (head-of p)) (submit-rank repo p))
      (put-in state [:seen (string (key-of repo (number-of p)) ":" (head-of p))] true))))

(defn poll "One pass over every watched repository; a failure stands under prs:<repo> until a pass succeeds." []
  (each repo (settings :repos)
    (def k (string "prs:" repo))
    (try
      (do (poll-repo repo)
        (when (index-of repo (state :failing))
          (put state :failing (filter |(not= repo $) (state :failing)))
          (notice nil :key k)))
      ([e]
        (unless (index-of repo (state :failing)) (array/push (state :failing) repo))
        (notice (redact (string "prs: " repo " not polled: " e)) :level :warning :key k)))))

(defn poke "Wake the watch now." []
  (when-let [w (state :watch)]
    (when (zero? (ev/count (w :chan))) (ev/give (w :chan) :poke))))

(defn stop-watch "Stop the watch fiber, if one runs." []
  (when-let [w (state :watch)]
    (put w :going false)
    (put state :watch nil)
    (when (zero? (ev/count (w :chan))) (ev/give (w :chan) :stop))))

(defn start-watch "The watch fiber: a poll at once, then every poll_seconds and at every poke." []
  (def w @{:chan (ev/chan 1) :going true})
  (put state :watch w)
  (ev/go (fn []
           (while (w :going)
             (try (poll) ([e] (eprint "prs: " e)))
             (try (ev/with-deadline (settings :poll-seconds) (ev/take (w :chan))) ([_] nil))))))

(defn- budget-hook
  "On turn-budget: a turn in a PR's session runs under turn_minutes."
  [next turn]
  (def session (turn :session-id))
  (if (and (string? session) (string/has-prefix? "prs-" session))
    @{:seconds (* 60 (settings :turn-minutes))}
    (next turn)))

# --- a PR's session only judges -------------------------------------------------------------

(def judging-verbs "What a snippet in a PR's own session may call." ['prs/show 'prs/queue 'prs/rank])

(defn literal?
  "Whether FORM is data: a string, number, keyword, nil, true or false, a
  quoted form, or a bracket tuple, array, struct or table of such."
  [form]
  (cond
    (or (string? form) (number? form) (keyword? form) (nil? form) (boolean? form)) true
    (and (tuple? form) (= :brackets (tuple/type form))) (all literal? form)
    (array? form) (all literal? form)
    (dictionary? form) (and (all literal? (keys form)) (all literal? (values form)))
    (and (tuple? form) (= 2 (length form)) (= 'quote (form 0))) true
    false))

(defn judging?
  "Whether SOURCE reads as one or more calls to judging-verbs with literal
  arguments, and nothing else.  Read, never evaluated."
  [source]
  (try
    (do
      (def p (parser/new))
      (parser/consume p (or source ""))
      (parser/eof p)
      (when (= :error (parser/status p)) (error (parser/error p)))
      (var forms 0)
      (var ok true)
      (while (parser/has-more p)
        (def form (parser/produce p))
        (if (and (tuple? form) (= :parens (tuple/type form)) (index-of (get form 0) judging-verbs)
                 (all literal? (slice form 1)))
          (++ forms)
          (set ok false)))
      (and ok (pos? forms)))
    ([_] false)))

(defn- judge-only
  "On the tool point: in a PR's own session, a call judging? does not pass
  is refused before it runs."
  [next op]
  (def session (op :session-id))
  (if (and (string? session) (string/has-prefix? "prs-" session)
           (not (and (= "eval" (op :name)) (judging? (get (op :arguments) "form")))))
    ["refused: a pull request's session only judges -- eval calls to prs/show, prs/queue or prs/rank with literal arguments and nothing else; the call did not run" true]
    (next op)))

# --- /prs -----------------------------------------------------------------------------------

(defn watched-text "REPO as the watch last listed it." [repo]
  (def pulls ((state :pulls) repo))
  (if (empty? (or pulls []))
    (string repo ": nothing listed yet" (if (index-of repo (state :failing)) " (its last poll failed)" ""))
    (string repo ": " (length pulls) " open"
            ;(seq [p :in pulls :let [entry ((state :marks) (key-of repo (number-of p))) m (when entry (entry 1))]]
               (string "\n#" (number-of p) "  "
                       (cond (p "draft") "draft" (nil? m) "unranked" (= (m :sha) (head-of p)) (m :rank)
                             (string (m :rank) ", pushed since"))
                       "  @" (author-of p) "  " (one-line (title-of p) 70))))))

(defn panel [repos]
  (list-dialog :title "Pull requests"
               :summary (string (length repos) (if (= 1 (length repos)) " repository" " repositories") " watched")
               :rows [(run-row "Ask GitHub now" "/prs poll" :detail "the watch polls at once, not at its next beat")]))

(def- choices "The words /prs takes." ["poll"])

(defn run-slash
  "The answer to one /prs: typed alone, what the watch saw last and its
  panel; `poll' wakes the watch now.  A word it does not take is raised
  (verbs/read-choice)."
  [args session-id]
  (def repos (or (settings :repos) []))
  (def [word] (verbs/read-choice "prs" args choices))
  (cond
    (empty? repos) "prs: no repository is watched; name one in config.jsonc, \"prs\": {\"repos\": [...]}"
    (= word "poll") (do (poke) "prs: polling now")
    [(string/join (map watched-text repos) "\n") (panel repos)]))

# --- the manual -------------------------------------------------------------------------------

(def primer
  "What (help :prs) answers while the cell runs."
  ``Pull request triage is available through the prs cell: Janet functions called through eval.
Every one returns a string; every refusal is an error with the reason. :repo is "owner/name", and
may be left out while prs.repos names one repository.
  (prs/queue "owner/name")   every open PR, one line each, p0 first: number, its rank and the
      head it was given at (or unranked, or pushed since), age, author, title.
  (prs/show N :repo r)   one PR whole: author, head and base, size, mergeable state, checks at
      the head, other open PRs touching the same files, the last rank's review, the description,
      the files and the diff (clipped).
  (prs/rank N :p0|:p1|:p2|:p3 :repo r :sha s :review s :comments c :close k :cite s)   the one
      write: the review:pN label (any other review:p label comes off) and ONE review of event
      COMMENT at the head - never an approval, never a change request. :review is what the author
      reads; :comments is a list of {:path "file" :line N :body "text"} on lines of the diff; :sha
      refuses when the PR moved past it. :close closes after the review, only as :duplicate
      (:cite "#N"), :on-main (:cite a commit on the default branch) or :cannot-reproduce (:cite
      the commit tried), each citation checked first; any other close is the operator's.
  (prs/prep N :repo r)   the PR fetched into the repository's scratch clone, rebased onto its
      base, and prs.checks run there; answers the clone's directory, the rebase and each check.
      It runs the PR's code: read the diff first. Nothing is ever pushed.
  (prs/merge N :repo r :sha s :method m)   merge the contributor's own PR as "Merge PR #N: title
      (@author)", by prs.merge_method unless :method says. prep and merge refuse in a session
      begun by the watch or by cron.
Ranks: p0 merge now (small, right, fixes something); p1 merge this week; p2 worth landing after
changes; p3 unlikely to land. The watch polls prs.repos every poll_seconds - no tokens while
nothing moves - and gives each new head of someone else's ready PR one turn in session
prs-<repo>-<n>, its request carrying (prs/show N); there a snippet may only call prs/show, prs/queue
and prs/rank with literal arguments. A head whose turn ended without a rank waits for its next
push, or a (prs/rank ...) from here. /prs lists what the watch saw last.``)

# --- the declaration ---------------------------------------------------------------------------

(defn- expand-home [path]
  (if (string/has-prefix? "~/" path) (util/expand-home path) path))

(defn- secret [text]
  (def t (trimmed text))
  (when (pos? (length t)) t))

(defn read-settings
  "The section as declared, plus the token it names: read once, here."
  [cfg]
  (def repos (section-value cfg "prs" "repos" :array :fallback []))
  (each r repos
    (unless (and (string? r) (peg/match repo-peg r))
      (error (string "prs.repos holds " (string/format "%j" r) "; a repository is \"owner/name\""))))
  (def env (section-value cfg "prs" "token_env" :string))
  (def file (section-value cfg "prs" "token_file" :string))
  (when (and env file) (error "prs: set one of token_env and token_file, not both"))
  (def method (section-value cfg "prs" "merge_method" :string :fallback "squash"))
  (unless (index-of method ["squash" "merge" "rebase"])
    (error (string "prs.merge_method is " (string/format "%j" method) "; squash, merge or rebase")))
  (def checks (section-value cfg "prs" "checks" :array :fallback []))
  (each c checks (unless (string? c) (error (string "prs.checks holds " (string/format "%j" c) "; a check is a shell command"))))
  @{:repos repos
    :token (cond
             env (or (secret (os/getenv env)) (error (string "prs.token_env names " env ", which is unset or empty")))
             file (or (secret (try (slurp (expand-home file)) ([_] nil)))
                      (error (string "prs.token_file " file " cannot be read, or is empty"))))
    :poll-seconds (section-value cfg "prs" "poll_seconds" :integer :fallback 60 :min 15)
    :concurrent (section-value cfg "prs" "concurrent" :integer :fallback 2 :min 1)
    :turn-minutes (section-value cfg "prs" "turn_minutes" :integer :fallback 5 :min 1)
    :model (section-value cfg "prs" "model" :string)
    :provider (section-value cfg "prs" "provider" :string)
    :checks checks
    :check-minutes (section-value cfg "prs" "check_minutes" :integer :fallback 15 :min 1)
    :merge-method method})

(defn- install-seams []
  (put seams :http http-default)
  (put seams :submit submit-default)
  (put seams :clone-dir clone-dir-default)
  (put seams :clone-url clone-url-default)
  (put seams :calling-source (fn [] (session-source-kind (session-id)))))

(define-cell prs
  :section ["prs"]
  :hook ['turn-budget "prs" budget-hook]
  :hook ['tool-call "prs" judge-only]
  :help [:prs "prs/queue lists open pull requests, prs/rank labels and reviews one; the watch ranks each push" primer]
  :verb ["prs/queue" queue "(prs/queue \"owner/name\"): every open PR, p0 first."]
  :verb ["prs/show" show "(prs/show N :repo r): one PR whole, the dossier."]
  :verb ["prs/rank" rank "(prs/rank N :p1 :review \"...\"): the one write: a label and one COMMENT review."]
  :verb ["prs/prep" prep "(prs/prep N): the PR rebased in a scratch clone, the checks run. Never pushes."]
  :verb ["prs/merge" merge-pr "(prs/merge N): merge the contributor's own PR."]
  :command ["prs" run-slash "Pull requests the watch saw last, and a poll of GitHub now"
            :args (verbs/choices-usage choices)]
  :start (fn [cfg]
           (def s (read-settings cfg))
           (table/clear settings)
           (merge-into settings s)
           (install-seams)
           (clear-state)
           (when (not (empty? (settings :repos))) (start-watch))
           (fn []
             (stop-watch)
             (each repo (state :failing) (notice nil :key (string "prs:" repo)))
             (put state :failing @[])
             (table/clear settings))))
