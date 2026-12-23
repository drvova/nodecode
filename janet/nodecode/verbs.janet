# verbs.janet -- a command line's words: one table, every reader.
#
# SPDX-License-Identifier: MIT
#
# Upstream's lib/verbs.lisp.  A command line is a small language: its verbs
# and options, the other spellings each answers to, what each takes and what
# it is for.  Here it is a table of verbs, and every reader derives from the
# one table: the parser resolves a word and its aliases (find-verb), help
# renders the public entries (verbs-text, verb-help-text), a refusal names
# the nearest spelling (unknown-word-text).  The launch's tables are
# main.janet's; the profile verbs' profiles.janet's; the gateway verbs'
# background.janet's.

(import ./util)

(defn make-verb
  "One word a command line reads: a verb, or an option spelled with its
  dashes.  NAME is the spelling help shows; ALIASES the others the parser
  also accepts; ARGUMENTS what follows it, as its usage line writes them;
  LABEL the left column of a list when that is not NAME and ARGUMENTS;
  SUMMARY one line; DETAIL the paragraph its own help adds; INTERNAL for a
  verb help never lists and no suggestion offers; TERMINAL for a verb that
  draws on the controlling terminal."
  [name summary &keys o]
  {:name name :summary summary :aliases (or (o :aliases) []) :arguments (or (o :arguments) "")
   :label (o :label) :detail (o :detail) :internal (o :internal) :terminal (o :terminal)})

(defn find-verb
  "The entry of VERBS that WORD names, by its name or an alias, or nil."
  [word verbs]
  (when (string? word)
    (find |(or (= word ($ :name)) (index-of word ($ :aliases))) verbs)))

(defn help-flag?
  "Whether WORD asks for help the way every command line does: --help, -h,
  or -help, the long flag with one dash, a slip never taken for a name."
  [word]
  (truthy? (index-of word ["--help" "-h" "-help"])))

(def btw-question-cap
  "The most characters a /btw question may hold: what its field takes and
  what the gateway answers."
  4000)

# ------------------------------------------------------- the nearest spelling

(defn edit-distance
  "How many single-character edits turn A into B: an insertion, a deletion,
  a substitution, or two neighbours swapped each count one (the optimal
  string alignment distance), so `porfile' is one step from `profile'."
  [a b]
  (def la (length a))
  (def lb (length b))
  (def d (seq [_ :range [0 (inc la)]] (array/new-filled (inc lb) 0)))
  (for i 0 (inc la)
    (for j 0 (inc lb)
      (put (d i) j
           (if (zero? (min i j))
             (max i j)
             (min (inc (get-in d [(dec i) j]))
                  (inc (get-in d [i (dec j)]))
                  (+ (get-in d [(dec i) (dec j)]) (if (= (a (dec i)) (b (dec j))) 0 1))
                  (if (and (> i 1) (> j 1)
                           (= (a (dec i)) (b (- j 2)))
                           (= (a (- i 2)) (b (dec j))))
                    (inc (get-in d [(- i 2) (- j 2)]))
                    (+ i j)))))))
  (get-in d [la lb]))

(defn nearest-words
  "The CANDIDATES a mistyped WORD most likely meant, in CANDIDATES' order,
  at most LIMIT (3): those at the smallest edit distance, when that is
  within a third of WORD's length (one edit at least); else the one
  candidate WORD begins, when exactly one does.  Nil when nothing is close."
  [word candidates &opt limit]
  (def limit (or limit 3))
  (when (and (string? word) (pos? (length word)))
    (def candidates (distinct candidates))
    (def allowed (max 1 (math/floor (/ (length word) 3))))
    # Lengths further apart than that rule a candidate out: a pasted text is
    # never measured letter by letter against every name.
    (def scored (seq [c :in candidates
                      :when (<= (math/abs (- (length word) (length c))) allowed)
                      :let [dist (edit-distance word c)]
                      :when (<= dist allowed)]
                  [dist c]))
    (if (empty? scored)
      (let [begun (filter |(and (>= (length word) 2) (> (length $) (length word))
                                (string/has-prefix? word $))
                          candidates)]
        (when (= 1 (length begun)) begun))
      (let [best (min ;(map first scored))]
        (take limit (seq [[dist c] :in scored :when (= dist best)] c))))))

(defn- quoted [s] (string/format "%j" s))

(defn joined
  "WORDS joined as a sentence lists them: a, b or c."
  [words]
  (case (length words)
    0 ""
    1 (words 0)
    (string (string/join (slice words 0 -2) ", ") " or " (last words))))

(defn or-list
  "WORDS quoted and joined as upstream's ~{~s~#[~; or ~:;, ~]~} joins them:
  \"a\", \"b\" or \"c\"."
  [words]
  (joined (map quoted words)))

(defn unknown-word-text
  "What a refusal of WORD says, in one line: `no KIND \"WORD\".', then `Did
  you mean \"X\"?' when the public entries of VERBS hold a spelling close to
  it, an alias offered as the name help shows."
  [kind word verbs]
  (def public (filter |(not ($ :internal)) verbs))
  (def name-of (tabseq [v :in public s :in [(v :name) ;(v :aliases)]] s (v :name)))
  (def near (when-let [n (nearest-words word [;(map |($ :name) public) ;(mapcat |($ :aliases) public)])]
              (distinct (map name-of n))))
  (string "no " kind " " (quoted word) "."
          (if near (string " Did you mean " (or-list near) "?") "")))

# ----------------------------------------------------------------------- help

(defn verb-label
  "VERB as a list's left column names it: its label, else its name and arguments."
  [verb]
  (or (verb :label) (string/trimr (string (verb :name) " " (verb :arguments)) " ")))

(defn verbs-text
  "The public entries of VERBS, one line each: the left column indented by
  INDENT (2), then the summary starting at COLUMN (26), or two spaces after
  a left column that reaches it."
  [verbs &named indent column]
  (def indent (or indent 2))
  (def column (or column 26))
  (def out @"")
  (each v (filter |(not ($ :internal)) verbs)
    (def left (string (string/repeat " " indent) (verb-label v)))
    (buffer/push out left (string/repeat " " (max 2 (- column (length left)))) (v :summary) "\n"))
  (string out))

(defn verb-help-text
  "One entry's own help: its usage line under COMMAND (\"nodecode\",
  \"nodecode profile\"), its summary as a sentence, its detail."
  [verb &named command]
  (def command (or command ""))
  (def usage (string/trimr (string (if (pos? (length command)) (string command " ") "")
                                   (verb :name) " " (verb :arguments))
                           " "))
  (var summary (verb :summary))
  (when (pos? (length summary))
    (set summary (util/capitalized summary))
    (unless (index-of (last summary) (string/bytes ".?!"))
      (set summary (string summary "."))))
  (string "usage: " usage "\n\n" summary (if (verb :detail) (string "\n\n" (verb :detail)) "") "\n"))

(defn read-verbs
  "Read WORDS (a list, or one string split on spaces) against VERBS, as
  upstream's with-verbs does: `help [VERB]', or --help or -h anywhere,
  answers [:help TEXT] -- VERB's own help, or USAGE (a function of COMMAND
  and the verbs' list) -- a word no entry names [:refused DETAIL], DETAIL
  pointing at the help, NOUN naming what was looked for; else [:verb NAME
  REST], NAME DEFAULT when WORDS are empty.  A verb matches in any case
  (LIST, Help), as a slash command's name does.  USAGE-FAIL below words the
  refusals the same way."
  [words verbs &keys {:usage usage :noun noun :default dflt :command command}]
  (def words (if (string? words) (util/words words) (array ;words)))
  (defn named [word] (when word (find-verb (string/ascii-lower word) verbs)))
  # A help flag is never the verb: `-h create' asks for create's help.
  (def asked (filter |(not (help-flag? $)) words))
  (def entry (named (first asked)))
  (def verb (if entry (entry :name) dflt))
  (defn help [about]
    (if about (verb-help-text about :command command) (usage command (verbs-text verbs))))
  (defn fail [detail]
    [:refused (string detail " Run \"" command " help\" to see the verbs.")])
  (cond
    (and entry (= verb "help"))
    (let [topic (get asked 1)
          about (named topic)]
      (if (or (nil? topic) about) [:help (help about)] (fail (unknown-word-text noun topic verbs))))
    (and (not (empty? asked)) (nil? entry)) (fail (unknown-word-text noun (first asked) verbs))
    (some help-flag? words) [:help (help entry)]
    [:verb verb (if (empty? words) @[] (array/slice words 1))]))

(defn usage-fail
  "The refusal of a verb's words: DETAIL, then where VERB's usage is read
  (`Run \"COMMAND help VERB\" to see its usage.'), or the verbs' list with
  no VERB."
  [command verb detail]
  (string detail " Run \"" command " help" (if verb (string " " verb) "") "\" to see "
          (if verb "its usage" "the verbs") "."))

# ------------------------------------------------------- a slash refusal

(defn curly "S in the curly quotes every refusal names a typed word in: “S”." [s] (string "“" s "”"))

(defn no-such-text
  "What every slash command says when TYPED names no KIND it has, in one
  sentence: `No KIND named “TYPED”: WAY', WAY where they are listed or
  what it takes; with NEAR (spellings TYPED likely meant), `did you mean
  “X”?' before WAY.  With COMMAND (as typed, with or without its slash) the
  command says it: `/COMMAND has no KIND named “TYPED”: WAY', as a cell's
  refusal, which the TUI shows as written, reads.  TYPED in quotes is named
  without them (`“devloper”', not `“\"devloper\"”'), as resolve-choice
  reads it.  UNDER names where none was found: `No model named “X” under
  acme: …'."
  [kind typed way &named near command under]
  (string (if command (string "/" (string/triml (string command) "/") " has no ") "No ")
          kind " named " (curly (util/unquoted (or typed ""))) (if under (string " under " under) "") ": "
          (if (and near (not (empty? near))) (string "did you mean " (joined (map curly near)) "? ") "")
          way))

(defn resolve-choice
  "The one of CHOICES that TYPED names, as every slash command reads a
  choice: in any case, whole, or begun when it begins that choice alone
  (`hig' high, `tod' today) => [CHOICE nil], CHOICE as CHOICES write it.
  Else [nil NEAR]: NEAR the choices TYPED could mean -- those it begins,
  when more than one does (`m' medium or max), else its nearest spellings
  (nearest-words) -- nil when none is close; what no-such-text's :near
  names."
  [typed choices]
  # A choice in quotes is the choice (`"high"'), as a shell reads a quoted word.
  (def t (string/ascii-lower (util/unquoted (or typed ""))))
  (defn lower [c] (string/ascii-lower c))
  (def begun (filter |(string/has-prefix? t (lower $)) choices))
  (cond
    (empty? t) [nil nil]
    (find |(= t (lower $)) choices) [(find |(= t (lower $)) choices) nil]
    (one? (length begun)) [(first begun) nil]
    (> (length begun) 1) [nil begun]
    # Spelled near in any case, named as CHOICES write it.
    [nil (when-let [near (nearest-words t (map lower choices))]
           (map (fn [n] (find |(= n (lower $)) choices)) near))]))

(defn choice-near
  "What TYPED may have meant of CHOICES, for no-such-text's :near: the one
  it names or begins, else those resolve-choice calls near, or nil."
  [typed choices]
  (def [one some] (resolve-choice typed choices))
  (if one [one] some))

(defn- choice-head "The word a choice (`show ID') is named by: its first." [choice] (first (string/split " " choice)))

(defn no-choice-text
  "What every slash command says when TYPED is none of its CHOICES:
  `/COMMAND has no choice named “TYPED”: it takes A, B or C.', or, when
  TYPED begins choices or is a near spelling of one (resolve-choice),
  `…: did you mean “X”? It takes A, B or C.', the hint where no-such-text
  puts it for every command.  COMMAND is the name as typed, with or without
  its slash; a choice may carry its argument (\"show ID\"), which the list
  shows and the suggestion leaves out."
  [command typed choices]
  (def typed (string (or typed "")))
  (def near (choice-near typed (distinct (map choice-head choices))))
  (no-such-text "choice" typed (string (if near "It" "it") " takes " (joined choices) ".") :command command :near near))

(defn said-by
  "TEXT as COMMAND's own refusal: `/COMMAND: TEXT', COMMAND in lower case
  as its usage writes it, however it was typed; TEXT alone with no COMMAND (a cell's refusal, which
  the TUI opens with its command)."
  [command text]
  (if command (string "/" (string/ascii-lower (string/triml (string command) "/")) ": " text) text))

(defn unclosed-quote-text
  "What COMMAND (said-by) says of TEXT opening with a quote (\"…\", '…' or
  “…”) it never closes, the whole of what follows the quote named, and
  WHAT (\"path\", \"name\") the close goes after; nil when it closes or
  opens with none.  A quote never closed is no part of a word: what was
  meant is unsure.  With nothing after it, there is nothing to name."
  [text what &opt command]
  (def t (string/trim (string text)))
  (when-let [[open close] (find |(string/has-prefix? ($ 0) t) util/quote-pairs)]
    (def quoted (string/trim (string/slice t (length open))))
    (cond (string/find close t (length open)) nil
          (empty? quoted) (said-by command (string "nothing follows the quote: type the " what " after it and close it"))
          (said-by command (string "the quote before " (curly quoted) " is never closed: close it after the " what)))))

(defn empty-quotes-text
  "What COMMAND (said-by) says of quotes round nothing (`\"\"'), where a WHAT
  (\"path\", \"word\") goes: they name none, so there is none to call unknown."
  [what &opt command]
  (said-by command (string "the quotes hold no " what ": type the " what " between them")))

(defn quotes-refusal
  "What COMMAND (said-by) says of TEXT opening with a quote it never closes
  (unclosed-quote-text), or being quotes round nothing (empty-quotes-text),
  WHAT naming what goes between them; else nil."
  [text what &opt command]
  (or (unclosed-quote-text text what command)
      (when (and (not (util/blank? text)) (util/blank? (util/unquoted text)))
        (empty-quotes-text what command))))

(def- escaped-mark
  "A backslash before a space or a shell's mark, as a terminal writes a
  dropped path (`my\\ agent'): the mark it stands for."
  ~(* "\\" (<- (set " '\"()[]{}&;!$#*?<>|`~"))))

(def- escaped-marks (peg/compile ~(% (any (+ ,escaped-mark (<- 1))))))

(defn- home-as-tilde "PATH with the $HOME or ${HOME} it leads with written `~', as a shell reads it." [path]
  (if-let [[rest] (peg/match ~(* (+ "$HOME" "${HOME}") '(+ -1 (* (set ,util/path-separators) (any 1)))) path)]
    (string "~" rest)
    path))

(defn typed-path
  "The path TEXT names, as a shell reads one word: in quotes (\"…\", '…'
  or “…”) the text inside them, spaces and all; bare, its backslashed
  spaces and marks unescaped (not on Windows, where a backslash parts
  folders).  A $HOME it leads with is `~', but in '…'.  => [PATH nil QUOTED], or [nil REFUSAL] for a quote never
  closed, quotes round nothing, words after the closing quote, or a line
  break (a path pasted off a wrapped line), said by COMMAND (said-by)."
  [text &opt command]
  (def t (string/trim (string text)))
  (def quoted (some (fn [[open close]]
                      (when (string/has-prefix? open t)
                        (when-let [end (string/find close t (length open))]
                          [((if (index-of open ["'" "‘"]) identity home-as-tilde) (string/slice t (length open) end)) (string/trim (string/slice t (+ end (length close))))])))
                    util/quote-pairs))
  (def unclosed (unless quoted (unclosed-quote-text t "path" command)))
  (cond
    unclosed [nil unclosed]
    (peg/match '(thru (set "\r\n")) t) [nil (said-by command "the path holds a line break: put it on one line")]
    (and quoted (not (empty? (quoted 1))))
    [nil (said-by command (string (curly (quoted 1)) " is not part of the path: the path ends at its closing quote"))]
    # Quotes round nothing name no path, never this folder.
    (and quoted (util/blank? (quoted 0)))
    [nil (empty-quotes-text "path" command)]
    quoted [(quoted 0) nil true]
    util/windows? [(home-as-tilde t) nil false]
    [(first (peg/match escaped-marks (home-as-tilde t))) nil false]))

(def- escaped-mark-here (peg/compile escaped-mark))

(defn typed-words
  "The words of TEXT, a slash command's line, as a shell splits them: at
  blanks, one that opens with a quote (\"…\", '…' or “…”) running to its
  close, spaces and all, and a backslashed space or mark standing for
  itself (not on Windows, where a backslash parts folders).  A quote inside
  a word (`it's') is part of it.  => [WORDS nil], or [nil REFUSAL], said by
  COMMAND (said-by), for a quote never closed or quotes round nothing."
  [text &opt command]
  (def t (string/trim (string text)))
  (def words @[])
  (var word nil)
  (var refusal nil)
  (var i 0)
  (defn add [part to] (set word (string (or word "") part)) (set i to))
  (while (and (< i (length t)) (nil? refusal))
    (def quote-here (unless word (find |(string/has-prefix? ($ 0) (string/slice t i)) util/quote-pairs)))
    (def mark (unless util/windows? (peg/match escaped-mark-here t i)))
    (cond
      (index-of (t i) (string/bytes " \t\n")) (do (when word (array/push words word) (set word nil)) (++ i))
      quote-here
      (let [from (+ i (length (quote-here 0)))]
        (if-let [end (string/find (quote-here 1) t from)]
          (add (string/slice t from end) (+ end (length (quote-here 1))))
          (set refusal (unclosed-quote-text (string/slice t i) "word" command))))
      mark (add (first mark) (+ i 2))
      (add (string/slice t i (inc i)) (inc i))))
  (when word (array/push words word))
  (when (and (nil? refusal) (some util/blank? words)) (set refusal (empty-quotes-text "word" command)))
  (if refusal [nil refusal] [words nil]))

(defn extra-words-text
  "What a slash command says of the words TAIL after VERB, which takes none
  of them, in one sentence: `VERB does not take “X” “Y”: USAGE', USAGE
  what it does take (`/cron jobs takes nothing after it').  VERB is said
  in lower case, as its usage writes it, however it was typed; AS-WRITTEN
  keeps its case, for a name that has one (a session's id).  With
  COMMAND it opens `/COMMAND: ' (said-by).  A USAGE that already says the
  verb takes nothing after it is the one clause, the words after it
  named (`/usage 7 days takes nothing after it (not “x”)'): two clauses
  would say the same thing twice.  Of more words than four the first three
  are named and the rest counted, so that USAGE stays in sight."
  [verb tail usage &named command as-written]
  (def more (if (> (length tail) 4) (- (length tail) 3) 0))
  (def words (string (string/join (map curly (if (pos? more) (slice tail 0 3) tail)) " ")
                     (if (pos? more) (string " and " more " more") "")))
  (if (string/has-suffix? " takes nothing after it" usage)
    (string usage " (not " words ")")
    (said-by command (string (if as-written verb (string/ascii-lower verb)) " does not take " words ": " usage))))

(def- most-choice-words "More words than any choice, a model's or a theme's name too, is spelled with." 12)

(defn leading-choice
  "The choice WORDS open with when they run past it: the longest run of
  their first words, short of all of them, that NAMES? takes (`7 days' of
  `7 days x'), as [CHOICE TAIL], CHOICE in lower case and TAIL the words
  after it -- what extra-words-text says -- or nil when no run is a choice."
  [words names?]
  (var found nil)
  (loop [k :down-to [(min most-choice-words (dec (length words))) 1] :until found]
    (def lead (string/join (array/slice words 0 k) " "))
    (when (names? lead) (set found [(string/ascii-lower lead) (array/slice words k)])))
  found)

(defn missing-word-text
  "What a slash command says when VERB lacks the word it takes, in one
  sentence: `VERB takes WHAT: USAGE' (`pair takes a code: /channels pair
  CODE'), VERB in lower case however it was typed.  With COMMAND it opens
  `/COMMAND: ' (said-by)."
  [verb what usage &named command]
  (said-by command (string (string/ascii-lower verb) " takes " what ": " usage)))

# ------------------------------------------------------- a cell's own words

(defn choices-usage
  "CHOICES as a command's :args write them: `[status|show ID]'."
  [choices]
  (string "[" (string/join choices "|") "]"))

(defn read-choice
  "ARGS (the line after COMMAND, or its words) read as one of CHOICES, the
  words COMMAND takes, each with what follows it (\"show ID\"): => [HEAD
  TAIL], HEAD the choice's first word as CHOICES write it, typed in any
  case, in quotes or begun (resolve-choice), and TAIL the words after it;
  [nil []] when nothing was typed.  A word that is no choice, words after
  one that takes none, a quote never closed and quotes round nothing are
  raised: the shell keeps the line to fix, a room says `/COMMAND: …'.
  ALSO are choices answered and not listed.  A choice's second word is
  read the same way, COMMAND naming both (\"chrome background\")."
  [command args choices &named also]
  (def [ws unclosed] (if (indexed? args) [args nil] (typed-words (or args ""))))
  (when unclosed (error unclosed))
  (if (empty? ws) [nil []]
    (let [typed (first ws)
          tail (tuple/slice ws 1)
          all-choices [;choices ;(or also [])]
          [head] (resolve-choice typed (distinct (map choice-head all-choices)))]
      (unless head (error (no-choice-text command typed choices)))
      (unless (or (empty? tail) (some |(string/has-prefix? (string head " ") $) all-choices))
        (error (extra-words-text head tail (string "/" command " " head " takes nothing after it"))))
      [head tail])))

(defn read-own-word
  "The one of OWN, a command's own words, that ARGS is, where any other
  text is what the command works on (a goal, a task, a board's name): whole,
  in any case or in quotes, never begun, since `st' may be the text.  Nil
  for that other text, and for nothing typed.  Raised, so that the line is
  kept: a quote never closed, quotes round nothing, WHAT naming what goes
  between them, and words after an own word (`/goal stop now').  With
  SENTENCE the text may open with an own word: three words or more after
  it are text (`stop the server leaking'), and so is all of it in quotes."
  [command args own what &named sentence]
  (def text (string/trim (string (or args ""))))
  (when-let [why (quotes-refusal text what)] (error why))
  (defn named [s] (let [w (string/ascii-lower (util/unquoted s))] (when (index-of w own) w)))
  (def [first-word & tail] (or (peg/match ~(some (* :s* (<- :S+))) text) [""]))
  (or (named text)
      (when-let [word (named first-word)]
        (unless (and sentence (> (length tail) 2))
          (error (string (extra-words-text word tail (string "/" command " " word " takes nothing after it"))
                         (if sentence (string "; in quotes, it is the " what) "")))))))
