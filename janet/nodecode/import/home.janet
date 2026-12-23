# home.janet -- which files of a home to look at, and what the walk makes of them.
#
# SPDX-License-Identifier: MIT
#
# The worlds table (worlds.janet) says WHERE a home is; the shapes
# (shape.janet) say what a file HOLDS.  This is the third piece: the
# conventions that say which of a home's files are worth opening --
#
#   a config file     .json .jsonc .json5 .yaml .yml .toml, or an
#                     environment file -- read whole, classified whole
#   a skill           a directory holding SKILL.md, under a directory whose
#                     name starts with `skills', or a root
#   instructions      markdown named the way the ecosystem names it
#                     (AGENTS, CLAUDE, GEMINI, SOUL, IDENTITY, ...)
#   a memory entry    a .md under a directory named memory or memories, or
#                     one of the named memory files: one named entry when its
#                     frontmatter names it, else split on its own `§' lines;
#                     a MEMORY.md of links is the home's hot index instead
#   a conversation    transcripts.janet, given the roots
#
# -- and the bounds: a depth, a file count, a byte cap per file, the
# directories nobody's settings live in, and no link into a folder the walk
# has been in.  What was seen and not understood
# comes back as the home's :unmapped list; a file that would not parse is a
# note.

(import ../util)
(import ../json)
(import ../layer)
(import ../paths)
(import ./text)
(import ./toml)
(import ./yaml)
(import ./shape)
(import ./worlds)
(import ./source)
(import ./transcripts)
(import ./tally)

# --- the bounds -------------------------------------------------------------

(def walk-file-depth "How far below a root the walk goes." 5)
(def walk-entry-limit "How many files and folders one home's walk opens." 6000)
(def support-depth "How far below its own folder a skill's support files are looked for." 4)
(def support-entry-limit "How many of a skill's support files and folders are looked at." 200)
(def text-byte-cap "The largest instruction or memory file the walk reads." (* 512 1024))

(def skip-directories
  "Directory names no harness keeps settings in, skipped in every world."
  ["node_modules" ".git" ".venv" "venv" "__pycache__" "cache" "caches" "tmp" ".tmp"
   "temp" "logs" "log" "bin" "dist" "build" "backups" "backup" "snapshot" "snapshots"
   "tool-output" "trash" "debug" "coverage" ".cache" "target" "vendor" ".github"
   ".husky" "fixtures" "testdata" "extensions" "site-packages"])

(def memory-directories ["memory" "memories"])

(def transcript-directories
  "Directory names a harness keeps its conversations in: crossed, never read."
  ["sessions" "projects" "chats" "history" "storage" "conversations" "threads" "rollouts"])

(def instruction-depth "How far below a root standing instructions are looked for." 1)

(def instruction-names
  ["AGENTS" "AGENT" "CLAUDE" "GEMINI" "QWEN" "SYSTEM-PROMPT" "SYSTEM_PROMPT" "GLOBAL_RULES"
   "GLOBAL-RULES" "RULES" "INSTRUCTIONS"])

(def persona-names ["SOUL" "IDENTITY" "PERSONA"])

(def markdown-types ["md" "markdown" "txt"])

# --- the home ---------------------------------------------------------------

(defn make-home
  "One foreign home: :world its row or nil for a bare path, :name what the
  report calls it, :roots the directories (`/'-ended) and files walked."
  [world name roots]
  @{:world world :name name :roots roots :facts @[] :unmapped @[] :notes @[]})

(defn home-world-name [home] (if-let [w (home :world)] (w :name) (home :name)))

(defn- dir-path [p] (if (string/has-suffix? "/" p) p (string p "/")))

# --- the walk ---------------------------------------------------------------

(defn hidden-name? [name] (and (string? name) (string/has-prefix? "." name)))

(defn skip-directory?
  "Whether a directory is not worth entering: a hidden one (unless HIDDEN is
  false or the world names it), a name no harness keeps settings in, or one
  the world skips."
  [home name &opt hidden]
  (default hidden true)
  (def world (home :world))
  (truthy?
    (or (and hidden (hidden-name? name) (not (and world (index-of name (world :enter)))))
        (index-of (string/ascii-lower name) skip-directories)
        (and world (some |(= (string/ascii-lower $) (string/ascii-lower name)) (world :skip))))))

(defn environment-file?
  "Whether a file NAME is an environment file's: `.env', `.env.local',
  `x.env' -- never a template such as `.env.example' or `.env.dist'."
  [name]
  (def lower (string/ascii-lower name))
  (and (or (string/has-prefix? ".env." name) (string/has-suffix? ".env" name))
       (not (string/has-suffix? ".dist" name))
       (not (some |(string/find $ lower) ["example" "sample" "template"]))))

(defn backup-file?
  "Whether a file NAME says it is a copy kept aside: `.env.bak-0612',
  `config.old.json', `.env.pre-email-disable'."
  [name]
  (def words (filter |(not (empty? $))
                     (peg/match ~(any (+ (<- (some (if-not (set ".-_~ ") 1))) 1)) (string/ascii-lower name))))
  (truthy? (or (some |(index-of $ ["bak" "backup" "backups" "old" "orig" "save" "saved"]) words)
               (and (environment-file? name) (index-of "pre" words)))))

(defn cache-file? [name] (truthy? (string/find "cache" (string/ascii-lower name))))

(defn name-type
  "What follows a file NAME's last dot, nil when no dot follows its first character."
  [name]
  (def dot (last (string/find-all "." name)))
  (when (and dot (> dot 0)) (string/slice name (inc dot))))

(defn directory-entries
  "DIRECTORY's entries as [FILES SUBDIRECTORIES], names sorted, a link
  counted as what it reaches and one that reaches nothing left out."
  [directory]
  (util/breathe)
  (def files @[])
  (def subs @[])
  (each name (try (sort (os/dir directory)) ([_] @[]))
    (case (os/stat (string directory name) :mode)
      :directory (array/push subs name)
      nil nil
      (array/push files name)))
  [files subs])

(defn relative-to [path root]
  (if (string/has-prefix? root path) (string/slice path (length root)) path))

# --- convention: a skill ----------------------------------------------------

(defn skill-support
  "[LINES NAMED]: the small text files beside a skill's SKILL.md as
  sections a converted skill carries, and every other file named with its
  size, a folder past the bounds by its name alone; hidden files and
  __pycache__ left out."
  [directory]
  (def inlined @[])
  (def named @[])
  (def enter? (util/folder-gate))
  (var left support-entry-limit)
  (defn walk [folder trail depth]
    (-- left)
    (def [files subs] (directory-entries folder))
    (each name (take (max 0 left) files)
      (-- left)
      (def relative (string trail name))
      (def native (string folder name))
      (def bytes (or (os/stat native :size) 0))
      (unless (or (hidden-name? name) (= "skill.md" (string/ascii-lower relative)))
        (if (and (index-of (name-type name) ["md" "txt"]) (<= bytes 8192))
          (array/push inlined [(string "--- " relative " ---") ;(text/lines-of (util/slurp-or native ""))])
          (array/push named (string relative " (" bytes " bytes)")))))
    (each name subs
      (def sub (string folder name "/"))
      (cond
        (or (hidden-name? name) (= "__pycache__" name)) nil
        (or (<= left 0) (>= depth support-depth)) (array/push named (string trail name "/ (a folder not looked into)"))
        (enter? sub) (walk sub (string trail name "/") (inc depth)))))
  (def top (dir-path directory))
  (enter? top)
  (walk top "" 0)
  (when (<= left 0) (array/push named (string "what lies past the first " support-entry-limit " files")))
  [[;(mapcat identity inlined)
    ;(if (empty? named) []
       [(string "support files not carried: " (string/join named ", "))
        (string "they sit in " (dir-path directory))])]
   named])

(defn- read-capped [file cap]
  (def size (os/stat file :size))
  (when (and size (<= size cap)) (util/slurp-or file)))

(defn skill-fact [file relative world]
  (def directory (util/dirname file))
  (def text (read-capped file text-byte-cap))
  (def declared (when text (get (layer/skill-frontmatter text) 0)))
  (def slug (string/ascii-lower (string/replace-all " " "-" (string/trim (or declared (util/basename directory)) " \t"))))
  (def name (if (and (not (empty? slug)) (all |(or (text/alnum? $) (index-of $ [45 95 46])) slug))
              slug (util/basename directory)))
  (shape/make-fact :skill name world relative
                   @{:name name :directory (dir-path directory) :text text
                     :summary (when text (text/one-line-of text 80))}))

# --- the import's frontmatter -----------------------------------------------

(def- fm-line (peg/compile ~(* (<- (any (set " \t"))) (<- (some (+ :w (set "_.-")))) ":" (any (set " \t"))
                               (<- (any 1)))))

(defn frontmatter
  "[FIELDS BODY]: TEXT's leading `---' block as [[KEY VALUE] ...], a key
  indented under a bare `key:' line read as `key.child', a quoted value
  unquoted, a block scalar's lines joined; and the text after the block.
  [nil TEXT] when it has none."
  [s]
  (def block (layer/frontmatter-block s))
  (if (nil? block)
    [nil s]
    (do
      (var section nil)
      (def fields @[])
      (def lines (array ;(block 0)))
      (defn blank? [l] (empty? (string/trim l " \t\r")))
      (defn shift! [] (def l (lines 0)) (array/remove lines 0) l)
      (defn indentation [l] (or (find-index |(not (index-of $ [32 9])) l) 0))
      (while (not (empty? lines))
        (def line (string/trimr (shift!) " \t\r"))
        (when-let [m (peg/match fm-line line)]
          (def [indent key raw] m)
          (var value (if (and (>= (length raw) 2) (index-of (raw 0) [34 39]) (= (raw 0) (last raw)))
                       (string/slice raw 1 -2) raw))
          (when (peg/match ~(* (set ">|") (? (set "+-")) (? :d) -1) value)
            (def folded (= (value 0) 62))
            (def body @[])
            (while (and (not (empty? lines))
                        (or (blank? (lines 0)) (> (indentation (lines 0)) (length indent))))
              (array/push body (string/trim (shift!) " \t\r")))
            (set value (string/trim (if folded (string/join (filter |(not (empty? $)) body) " ")
                                      (string/join body "\n"))
                                    "\n")))
          (cond (not (empty? indent)) (when section (array/push fields [(string section "." key) value]))
                (= value "") (set section key)
                (do (set section nil) (array/push fields [key value])))))
      [fields (let [b (block 1)]
                (if (string/find "\r" b) (string/join (text/lines-of b) "\n") (string/trimr b "\n")))])))

(defn field [fields key]
  (def k (string/ascii-lower key))
  (when-let [p (find |(= k (string/ascii-lower ($ 0))) (or fields []))] (p 1)))

# --- convention: memory and instructions -------------------------------------

(defn claude-projects
  "The project roots Claude Code's ~/.claude.json names."
  []
  (def text (util/slurp-or (worlds/agent-home-path ".claude.json")))
  (def config (when text (try (json/decode text) ([_] nil))))
  (if (and (dictionary? config) (dictionary? (config "projects"))) (keys (config "projects")) []))

(defn project-roots
  "Claude Code's project roots, by the munged spelling its projects/ folders take."
  []
  (def t @{})
  (each root (sort (claude-projects))
    (def munged (string/ascii-lower (string/join (map |(if (text/alnum? $) (string/from-bytes $) "-") root))))
    (unless (t munged) (put t munged root)))
  t)

(defn- trail-project [trail roots]
  (when-let [at (index-of "projects" trail) munged (get trail (inc at))]
    (get (or roots {}) (string/ascii-lower munged))))

(defn memory-file-fact [home relative trail fields body roots]
  (def scope (field fields "scope"))
  (def body (text/trimmed body))
  (def name (field fields "name"))
  (shape/make-fact :memory name (home-world-name home) relative
                   @{:name name
                     :description (or (field fields "description") (field fields "metadata.short-description")
                                      (text/one-line-of body 100))
                     :type (or (field fields "type") (field fields "metadata.type"))
                     :project (if (and scope (string/has-prefix? "project " scope))
                                (text/trimmed (string/slice scope 8))
                                (trail-project trail roots))
                     :created (field fields "created") :updated (field fields "updated")
                     :sources (when-let [s (field fields "sources")]
                                (filter |(not (empty? $)) (map text/trimmed (string/split "," (string/trim s "[]")))))
                     :text body}))

(def- hot-link (peg/compile ~(* (any (set " \t")) "-" (any (set " \t")) "[" (<- (some (if-not "]" 1))) "]("
                                (some (if-not ")" 1)) ")")))

(defn hot-index-facts
  "A MEMORY.md of links, `- [name](name.md) — description', as one :hot
  fact per name it lists: the home's index of its memories, not memories."
  [home relative s]
  (seq [line :in (string/split "\n" s)
        :let [m (peg/match hot-link line)]
        :when (and m (string/has-suffix? ".md" (string/slice line (+ (string/find "](" line) 2) (string/find ")" line (string/find "](" line)))))]
    (shape/make-fact :hot (m 0) (home-world-name home) relative @{})))

(defn- markdown-base [name]
  (when (index-of (string/ascii-lower (or (name-type name) "")) markdown-types)
    (def dot (last (string/find-all "." name)))
    (string/ascii-upper (string/slice name 0 dot))))

(def- non-comment-line (peg/compile ~(some (+ (* (any (set " \t\r")) (if-not (set "# \t\r\n") 1)) (thru "\n")))))

(defn- strip-html-comments [s]
  (def out @"")
  (var i 0)
  (while (< i (length s))
    (def open (string/find "<!--" s i))
    (if (nil? open)
      (do (buffer/push out (string/slice s i)) (set i (length s)))
      (do (buffer/push out (string/slice s i open))
        (def close (string/find "-->" s (+ open 4)))
        (set i (if close (+ close 3) (length s))))))
  (string out))

(defn- has-content? [s]
  (truthy? (some |(let [t (string/trim $ " \t\r")] (and (not (empty? t)) (not (string/has-prefix? "#" t))))
                 (string/split "\n" s))))

(defn read-text-facts
  "The instruction and memory facts a markdown FILE yields.  One past
  text-byte-cap is a fact with its :size and no :text, one that is no text
  a fact marked :not-text, for the plan to name as left out."
  [home file relative trail roots]
  (def base (markdown-base (util/basename file)))
  (def named (and base (or (index-of base instruction-names) (index-of base persona-names))
                  (<= (length trail) instruction-depth)
                  (not (some |(index-of $ ["skills" "plugins" "marketplaces" "agents" "subagents" "templates"
                                           "commands" "hooks" "examples" "docs" "extensions" "powers" "recipes"])
                             trail))))
  (def memory (and base (not named)
                   (or (some |(index-of $ memory-directories) trail)
                       (and (index-of base ["MEMORY" "MEMORIES" "USER"]) (<= (length trail) instruction-depth)))))
  (def wanted (or memory named))
  (def s (when wanted (read-capped file text-byte-cap)))
  (def world (home-world-name home))
  (def size (when (and wanted (nil? s)) (or (os/stat file :size) 0)))
  (defn left-out [why]
    @[(if memory (shape/make-fact :memory relative world relative why)
        (shape/make-fact :instructions base world relative
                         (merge why {:hash file :persona (truthy? (index-of base persona-names))})))])
  (cond
    (not wanted) @[]
    (and size (> size text-byte-cap)) (left-out @{:size size})
    (and s (not (util/plain-text? s))) (left-out @{:not-text true})
    (nil? s) (do (array/push (home :unmapped) (string relative " — cannot be read")) @[])
    # a harness's own seed: nothing left once its comments and headings are out
    (not (has-content? (if (string/find "<!--" s) (strip-html-comments s) s))) @[]
    (and memory (= base "MEMORY") (not (empty? (hot-index-facts home relative s))))
    (hot-index-facts home relative s)
    memory
    (let [[fields body] (frontmatter s)]
      (if (field fields "name")
        @[(memory-file-fact home relative trail fields body roots)]
        (let [type (if (= base "USER") "user" "project")
              pieces (if (string/find "§" s)
                       (do (def out @[]) (def cur @[])
                         (each line (string/split "\n" s)
                           (if (= "§" (string/trim line " \t\r"))
                             (do (array/push out (string/join cur "\n")) (array/clear cur))
                             (array/push cur line)))
                         (array/push out (string/join cur "\n"))
                         out)
                       [s])]
          (seq [piece :in pieces
                :let [entry (text/trimmed (string/join (map |(string/trimr $ "\r") (string/split "\n" piece)) "\n"))]
                :when (not (empty? entry))]
            (shape/make-fact :memory (string world "-" (text/short-digest entry 10)) world relative
                             @{:text entry :type type})))))
    @[(shape/make-fact :instructions base world relative
                       @{:text s :hash (text/short-digest s 10)
                         :persona (truthy? (index-of base persona-names))})]))

# --- convention: a config file ----------------------------------------------

(defn with-plugin-root
  "FACTS, ${CLAUDE_PLUGIN_ROOT} in each MCP server's command, args and env
  made the folder FILE sits in."
  [facts file]
  (def needle "${CLAUDE_PLUGIN_ROOT}")
  (def root (string/trimr (util/dirname file) "/"))
  (defn expanded [v] (if (and (string? v) (string/find needle v)) (string/replace-all needle root v) v))
  (each f facts
    (when (= :mcp (f :kind))
      (def server (get-in f [:value :object]))
      (when (server "command") (put server "command" (expanded (server "command"))))
      (when (indexed? (server "args")) (put server "args" (map expanded (server "args"))))
      (when (dictionary? (server "env"))
        (eachp [k v] (server "env") (put (server "env") k (expanded v))))))
  facts)

(defn read-config-facts [home file relative]
  (def size (os/stat file :size))
  (def raw (when (and size (<= size (* 2 1024 1024))) (util/slurp-or file)))
  (def type (string/ascii-lower (or (name-type (util/basename file)) "")))
  (def tree
    (when raw
      (try
        (cond (environment-file? (util/basename file))
              (tabseq [[k v] :in (yaml/read-env-file raw)] k v)
              (= type "toml") (toml/read-toml raw)
              (index-of type ["yaml" "yml"])
              # a section that did not read costs itself alone (yaml.janet)
              ((yaml/read-yaml raw) 0)
              (try (json/decode raw) ([_] (json/decode-jsonc raw))))
        ([e] (array/push (home :notes) (string relative " did not read: " (text/error-text e))) nil))))
  (cond
    (nil? raw) (do (array/push (home :unmapped) (string relative " — " (or size 0) " bytes, past the cap")) @[])
    (nil? tree) @[]
    (let [facts (with-plugin-root (shape/classify-tree tree relative (home-world-name home)) file)]
      (when (empty? facts) (array/push (home :unmapped) (string relative " — nothing this build reads")))
      facts)))

(defn usage-facts
  "The use a ledger FILE records, as :usage facts: a usage.jsonl line by
  line, an experience ledger's (sightings.jsonl) helped and harm sightings by
  the memory they name and its tool sightings as calls."
  [home file relative]
  (def sightings (= "sightings.jsonl" (util/basename file)))
  (def text (or (util/slurp-or file) ""))
  (def out @[])
  (var index -1)
  (each l (string/split "\n" text)
    (++ index)
    (def line (try (json/decode l) ([_] nil)))
    (when (dictionary? line)
      (def kind (line "kind"))
      (def [name use-kind] (cond (not sightings) [(line "name") kind]
                            (index-of kind ["helped" "harm"]) [(line "line") kind]
                            (= kind "tool") [(line "tool") "call"]
                            [nil nil]))
      (when (and (string? name) (string? use-kind))
        (array/push out (shape/make-fact :usage (string relative "#" index) (home-world-name home) relative
                                         @{:name name :kind use-kind :at (line "at") :session (line "session")})))))
  out)

# --- the read ---------------------------------------------------------------

(def- lock-files ["package.json" "package-lock.json" "bun.lock" "bun.lockb" "yarn.lock" "tsconfig.json"
                  "jsconfig.json" "composer.lock" "pnpm-lock.yaml"])

(defn walk-home
  "Read HOME's files into its facts, in walk order, at most DEPTH below a
  root (walk-file-depth); TEXT false leaves its prose (instructions,
  memory, skills) unread.  A walk that comes to its limit says so in the
  home's notes."
  [home read-text roots-box &opt depth]
  (default depth walk-file-depth)
  (def max-depth depth)
  (var budget walk-entry-limit)
  (def first-root (let [r (first (home :roots))] (if (string/has-suffix? "/" r) r (util/dirname r))))
  (def first-root (dir-path first-root))
  (def facts (home :facts))
  (defn visit [path name trail &opt relative]
    (def relative (or relative (relative-to path first-root)))
    (def type (string/ascii-lower (or (name-type name) "")))
    (cond
      (and read-text (= "skill.md" (string/ascii-lower name))
           (or (empty? trail) (some |(string/has-prefix? "skills" $) trail)))
      (array/push facts (skill-fact path relative (home-world-name home)))
      (and (not (index-of (string/ascii-lower name) lock-files))
           (not (cache-file? name)) (not (backup-file? name))
           (or (environment-file? name) (index-of type ["json" "jsonc" "json5" "yaml" "yml" "toml"])))
      (array/concat facts (read-config-facts home path relative))
      (and read-text (index-of name ["usage.jsonl" "sightings.jsonl"]))
      (array/concat facts (usage-facts home path relative))
      (and read-text (index-of type markdown-types))
      (array/concat facts (read-text-facts home path relative trail
                                           (when (index-of "projects" trail)
                                             (or (roots-box 0) (get (put roots-box 0 (project-roots)) 0)))))))
  (var enter? nil)
  (defn walk [directory trail depth crossing]
    (when (and (> budget 0) (<= depth max-depth) (enter? directory))
      (-- budget)
      (def [files subs] (directory-entries directory))
      (unless crossing
        (each name files
          (when (> budget 0)
            (-- budget)
            (visit (string directory name) name trail))))
      (each name subs
        (def lower (string/ascii-lower name))
        (def into (and (not (index-of lower memory-directories))
                       (or (and (index-of lower transcript-directories)
                                (not (some |(index-of $ memory-directories) trail)))
                           crossing)))
        (unless (or (skip-directory? home name) (and into (not read-text)))
          (walk (string directory name "/") [;trail lower] (inc depth) into)))))
  (each root (home :roots)
    (set enter? (util/folder-gate))
    (if (string/has-suffix? "/" root)
      (let [name (string/ascii-lower (util/basename (string/trimr root "/")))]
        (walk root (if (index-of name ["skills" ;memory-directories]) [name] []) 0 false))
      (visit root (util/basename root) [] (util/basename root))))
  (unless (> budget 0)
    (array/push (home :notes) (string "the read stopped after " walk-entry-limit " files and folders, so more was left out;"
                                      " /import a folder inside this one to read what is in it"))))

(defn home-at-top?
  "Whether DIRECTORY's own top holds what a coding agent keeps: a file the
  walk reads something from, or a skills or memory folder."
  [directory]
  (def probe (make-home nil directory @[directory]))
  (walk-home probe true @[nil] 0)
  (truthy? (or (not (empty? (probe :facts)))
               (some |(let [l (string/ascii-lower $)] (or (string/has-prefix? "skills" l) (index-of l memory-directories)))
                     ((directory-entries directory) 1)))))

(defn- missing-path-reason
  "Why SOURCE, a typed path that does not exist, is no home: nothing is
  there, and when its leading words name a path that does (`~/.claude extra
  words'), those words as typed, and that the words after them are not part
  of the path.  A relative path is read against BASE (default the working
  folder)."
  [source &opt base]
  (def words (string/split " " source))
  (def there (find |(util/exists? (util/resolve-path $ base))
                   (seq [i :down-to [(dec (length words)) 1]] (string/join (slice words 0 i) " "))))
  (if there
    (string "nothing is there; did you mean " there "? the words after it are not part of a path")
    "nothing is there"))

(defn open-home
  "SOURCE -- a world name, a path or a repository -- as a home with its
  roots resolved and nothing read yet; a repository is fetched first.  A
  relative path is read against BASE, the folder it was typed in (default
  the working folder)."
  [src settings &opt base]
  (def world (worlds/find-world src))
  (def repository (when (nil? world) (source/parse-source src base)))
  (cond
    world
    (let [roots (seq [r :in (world :roots) :when (util/exists? (worlds/agent-home-path r))]
                  (worlds/agent-home-path r))]
      (when (empty? roots)
        (text/fail "no " (world :label) " home here: looked for "
                   (string/join (map |(util/home-abbreviated (worlds/agent-home-path $)) (world :roots)) " and ")))
      (make-home world (world :label) roots))
    repository
    (let [[name root] (source/source-home repository settings)]
      (make-home nil name @[root]))
    (string? src)
    (let [path (util/resolve-path src base)
          real (or (and (util/exists? path) (os/realpath path)) (text/fail "no home at " path ": " (missing-path-reason src base)))
          file (if (util/dir? real) (dir-path real) real)
          named (find (fn [w] (some |(let [r (worlds/agent-home-path $)]
                                       (and (util/exists? r)
                                            (= (string/trimr (os/realpath r) "/") (string/trimr file "/"))))
                                     (w :roots)))
                      worlds/agent-worlds)]
      # The home folder holds every agent's home at its top, and the walk
      # would read five levels of everything else in it: each agent is
      # imported by its own name.
      (when (and (nil? named)
                 (some |(and (util/dir? $) (= (string/trimr (os/realpath $) "/") (string/trimr file "/")))
                       [(worlds/agent-home) (util/home-dir)]))
        (def w (if-let [f (first (worlds/detect))] (f :world) (worlds/find-world "claude")))
        (text/fail "no home at " file ": it is your home folder, where each coding agent keeps its own: /import "
                   (w :name) " brings " (w :label) " over"))
      # The home this import lands in, or a folder holding it: reading it
      # would copy this home's own history and settings back into itself.
      (when (util/dir? real)
        (def here (dir-path (or (and (util/exists? (paths/home)) (os/realpath (paths/home))) (paths/home))))
        (when (string/has-prefix? file here)
          (text/fail "cannot import " file ": " (if (= file here) "it is this home" "it holds this home")
                     "; /import reads another coding agent's home into this one")))
      # A folder that is no agent's home (/tmp, a work folder) is refused
      # before the walk goes five levels into whatever sits below it.
      (unless (or named (not (util/dir? real)) (home-at-top? file))
        (text/fail "no home at " file ": nothing at its top is a coding agent's settings, instructions, memory or skills"))
      (make-home named (if named (named :label) file) @[file]))
    (text/fail "an import source is a world name (" (string/join (worlds/world-names) ", ") ") or a path")))

(defn read-homes
  "Every one of HOMES read into facts: its files (TEXT false leaves the prose
  unread), the models it ran (TALLY), its conversations (SESSIONS, at most
  BUDGET over the home). A home whose read fails keeps the failure as a note."
  [homes &named sessions read-text tally budget]
  (def roots-box @[nil])
  (each home homes
    (try
      (do
        (walk-home home read-text roots-box)
        (when tally
          (def [facts notes] (tally/tally-facts home))
          (array/concat (home :facts) facts)
          (array/concat (home :notes) notes))
        (when sessions
          (array/concat (home :facts) (transcripts/session-facts home (or budget 200) skip-directory?))))
      ([e] (array/push (home :notes) (text/error-text e))))))
