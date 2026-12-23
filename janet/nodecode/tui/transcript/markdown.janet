# markdown.janet -- an answer's Markdown as logical lines: fences on slabs,
# banded headings, lists, quotes, tables, and the inline spans.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/transcript/markdown.lisp, with the clickable-target
# helpers of display.lisp it reads (file: URIs, bare URLs and paths).  Spans
# are tables {:start :end :tone :bold :italic :dim :underline :strike
# :hidden :link :ground} over byte offsets; an lline is a table (see
# layout.janet `lline`).

(import ../theme)
(import ../syntax)
(import ../../term/width)
(import ../../util)
(import ../../paths)
(import ../../ui/table)
(import ../../ui/text)

(defn mspan
  "A styled span over [START END) of a logical line.  One with a :source is
  not painted: it holds the text a copy takes for what is drawn there."
  [start end & kvs]
  (def t @{:start start :end end})
  (each [k v] (partition 2 kvs) (when (not (nil? v)) (put t k v)))
  t)

(defn shifted-span "A copy of SPAN moved OFFSET bytes along its line." [span offset]
  (merge span {:start (+ offset (span :start)) :end (+ offset (span :end))}))

(defn lline
  "One logical line ready for layout: text, base style, spans, gutter role,
  hang (and its mark), ground, aside, fill, shadow, rule, grid, image,
  follows, headed, cells (layout's plain-facts)."
  [& kvs]
  (def t @{:text "" :tone :foreground :spans @[] :role :prose :hang 0})
  (each [k v] (partition 2 kvs) (unless (nil? v) (put t k v)))
  t)

(defn tabbed-line
  "[TEXT SPANS]: LINE with its tabs widened to STOP-column stops, each a
  span whose :source is the tab."
  [line stop]
  (def tabs @[])
  (def wide (text/expand-tabs line stop tabs))
  [wide (map (fn [[s e]] (mspan s e :source "\t")) tabs)])

(defn- source-tabs
  "The tab spans of LINE, the end of the source line RAW with its tabs
  widened; none where it is no end of it (a heading's, its last # gone)."
  [raw line]
  (def [wide tabs] (if (string/find "\t" raw) (tabbed-line raw 4) ["" []]))
  (if (string/has-suffix? line wide)
    (filter |(>= ($ :start) 0) (map |(shifted-span $ (- (length line) (length wide))) tabs))
    []))

(defn- bar-spans
  "The spans of BARS, a quote's: drawn as its bars, left behind by a copy."
  [bars]
  [(mspan 0 (length bars) :tone :markdown-bar) (mspan 0 (length bars) :source "")])

(defn seg "One paint run: text plus tone and attribute overrides." [& kvs]
  (def t @{:text ""})
  (each [k v] (partition 2 kvs) (put t k v))
  t)

# ----------------------------------------------------------- clickable targets

(var workspace-directory-memo nil)
(defn workspace-directory "The shell's directory, memoized." []
  (or workspace-directory-memo (set workspace-directory-memo (string/trimr (os/cwd) "/"))))

(defn absolute-path? "Whether PATH names its own root." [path]
  (or (string/has-prefix? "/" path)
      (and (> (length path) 2) (= (in path 1) 58) (string/check-set "/\\" (string/slice path 2 3)))))

(defn absolute-path
  "PATH as an absolute path: `~' against the home, a relative one against
  the shell's directory; nil for nothing."
  [path]
  (def p (string/trim (or path "") " \t"))
  (cond (empty? p) nil
        (absolute-path? p) p
        (or (= p "~") (string/has-prefix? "~/" p) (and util/windows? (string/has-prefix? "~\\" p)))
        (util/expand-home p)
        (string (workspace-directory) "/" p)))

(defn percent-decode "TEXT with its %XX escapes decoded." [text]
  (peg/replace-all ~(* "%" (<- (2 :h))) (fn [_ h] (string/from-bytes (scan-number h 16))) text))

(defn file-uri
  "PATH as a file: URI, PLACE riding as the fragment."
  [path &opt place]
  (when-let [abs (absolute-path path)]
    (def slashed (string/replace-all "\\" "/" abs))
    (string "file://" (util/percent-encode (if (string/has-prefix? "/" slashed) slashed (string "/" slashed)) "/:@")
            (if (and place (pos? (length place))) (string "#" (util/percent-encode place "/:@")) ""))))

(defn file-uri-path
  "The path a file: URI names, or nil.  On Windows it is native: `/C:/x' is
  C:\\x (display.lisp file-uri-path)."
  [uri]
  (when (and (bytes? uri) (string/has-prefix? "file://" uri))
    (def path (percent-decode (string/slice uri 7 (or (string/find "#" uri) (length uri)))))
    (if (= :windows (os/which))
      (string/replace-all "/" "\\"
                          (if (and (> (length path) 2) (= (chr "/") (path 0)) (= (chr ":") (path 2)))
                            (string/slice path 1)
                            path))
      path)))

(defn cited-place
  "[path place] of TEXT: `x#L12' or a trailing `:12', `:12:5', `:10-20'."
  [text]
  (if-let [hash (string/find "#" text)]
    [(string/slice text 0 hash) (string/slice text (inc hash))]
    (if-let [m (peg/match ~(* (<- (to (* ":" :d+ (? (* (set ":-") :d+)) -1))) ":" (<- :d+)) text)]
      [(m 0) (m 1)]
      [text nil])))

(defn web-url? "Whether TEXT is an http(s) address." [text]
  (and (bytes? text) (truthy? (peg/match ~(* (+ "http" "HTTP" "Http") (? (+ "s" "S")) "://") text))))

(defn openable-target? "Whether a click on URI opens a page, a file or a new mail." [uri]
  (or (web-url? uri)
      (and (bytes? uri) (or (string/has-prefix? "file://" uri)
                            (string/has-prefix? "mailto:" (string/ascii-lower uri))))))

(defn- alpha? [b] (and b (or (<= 65 b 90) (<= 97 b 122))))
(defn- word-byte? "Whether B is a byte of an ASCII word or name." [b] (and b (or (alpha? b) (<= 48 b 57) (= b 95))))
(defn- alnum? [b] (and b (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (>= b 0x80))))

(defn path-shaped?
  "Whether TEXT reads as a path rather than as prose.  One name after a /
  with no dot in it and no / closing it is a slash command (`/help') or a
  unit (the `/M' of `$/M') far more often than a file in the root folder,
  in code or out of it."
  [text &opt in-code]
  (def t (string/trim (or text "") " \t"))
  (and (> (length t) 1)
       (not (string/find "://" t))
       (not (some |(string/find $ t) [" " "\t" "\n" "\r" "*" "?" "[" "]" "{" "}" "|" "<" ">" "\"" "'" "`" "$" ";" "&" "="]))
       (some alpha? t)
       (not (peg/match ~(* "/" (some (if-not (set "/.") 1)) -1) t))
       (or (absolute-path? t)
           (truthy? (peg/match ~(* (+ "~" ".." ".") "/") t))
           (and (string/find "/" t)
                (or in-code (truthy? (peg/match ~(* (any (* (thru "/") (not -1))) (thru "/") (? (* (some (if-not (set "./") 1)) "." (some (if-not "/" 1)))) -1) t)))))))

(defn path-target-uri "The file: URI for TEXT when it reads as a path." [text &opt in-code]
  (when (path-shaped? text in-code)
    (def [p place] (cited-place text))
    (file-uri p place)))

(defn markdown-target-uri
  "An explicit Markdown DESTINATION as an openable URI, or nil."
  [destination]
  (var target (string/trim (or destination "") " \t\n\r﻿"))
  (when (and (> (length target) 1) (string/has-prefix? "<" target) (string/has-suffix? ">" target))
    (set target (string/trim (string/slice target 1 -2) " \t\n\r")))
  (set target (string (peg/replace-all ~(+ (* "\\" (<- (set "()<>"))) (* (<- "&") "amp;")) (fn [_ c] c) target)))
  (cond (openable-target? target) target
        (or (empty? target) (string/has-prefix? "#" target)
            (and (peg/match ~(* :a (any (+ :w (set "+.-"))) ":") target) (not (absolute-path? target))))
        nil
        (let [[p place] (cited-place target)] (try (file-uri (percent-decode p) place) ([_] nil)))))

(defn bare-run-end
  "The end of the bare run at POS: whitespace, a quote, an angle bracket or a
  backquote closes it, less trailing sentence punctuation and unopened
  closers."
  [text pos floor]
  (var end pos)
  (while (and (< end (length text)) (not (string/check-set " \t\n\r\"<>`" (string/slice text end (inc end))))) (++ end))
  (var go true)
  (while (and go (> end floor))
    (def ch (in text (dec end)))
    (def opener (case ch 41 40 93 91 125 123))
    (defn cnt [c] (count |(= $ c) (string/slice text pos end)))
    (if (or (string/check-set ".,:;!?'" (string/from-bytes ch))
            (and opener (> (cnt ch) (cnt opener))))
      (-- end)
      (set go false)))
  end)

(defn bare-url-end "The end of the bare http(s) URL at POS, or nil." [text pos start]
  (when-let [m (peg/match ~(* (+ "http" "HTTP") (? (+ "s" "S")) "://" ($)) text pos)]
    (def scheme-end (m 0))
    (when (or (= pos start) (not (alnum? (in text (dec pos)))))
      (def end (bare-run-end text pos scheme-end))
      (when (> end scheme-end) end))))

(defn- autolink
  "[end destination] of the autolink at POS, `<https://...>' or a mail
  address in its brackets, its destination a mailto: (END past the >); nil
  at any other <."
  [text pos]
  (when-let [m (peg/match ~{:main (* "<" (+ (<- (+ :url (* :mailto :mail))) (/ (<- :mail) ,|(string "mailto:" $))) ">" ($))
                            :url (* (+ "http" "HTTP") (? (+ "s" "S")) "://" (some (if-not (+ :s (set "<>")) 1)))
                            :mailto (+ "mailto:" "MAILTO:")
                            :mail (* (some (+ :w (set ".!#$%&'*+/=?^_`{|}~-"))) "@" (some (+ :w (set ".-"))))}
                          text pos)]
    [(m 1) (m 0)]))

(defn bare-path-end "The end of the bare path anchored at POS, or nil." [text pos start]
  (when (and (or (= pos start) (not (alnum? (in text (dec pos)))))
             (peg/match ~(* (? (+ "~" ".." ".")) "/") text pos))
    (def end (bare-run-end text pos (inc pos)))
    (when (and (> end (inc pos)) (path-shaped? (string/slice text pos end))) end)))

# ------------------------------------------------------------------ block shapes

(defn fence-open-info
  "[marker-byte run-length language indent] when LINE opens a fence.  Three
  backticks with more of them further on are inline code: ```npm install```."
  [line]
  (when-let [m (peg/match ~(* (<- (between 0 3 " ")) (<- (+ (* (between 3 1000 "`") (> 0 (* (any (if-not "`" 1)) -1))) (between 3 1000 "~"))) (<- (any 1))) line)]
    (def [spaces run info] m)
    (def info (string/trim info))
    (def info (if-let [x (peg/match ~(* (+ (* "{" (any (if-not "." 1)) ".") ".") (<- (any 1))) info)] (x 0) info))
    (def lang ((peg/match ~(<- (any (if-not (set " \t\r\n\f,}[]") 1))) info) 0))
    [(in run 0) (length run) lang (length spaces)]))

(defn fence-close? "Same marker, a run at least as long, blank rest." [line fence]
  (when-let [m (peg/match ~(* (between 0 3 " ") (<- (+ (some "`") (some "~"))) (any " ") -1) line)]
    (and (= (in (m 0) 0) (fence 0)) (>= (length (m 0)) (fence 1)))))

(def- cut-places
  "The bytes of a text where a line starts at the margin past a blank one."
  (peg/compile ~(any (+ (* "\n" (any (set " \t\r")) "\n" (not (set " \t\r\n")) ($) 1) 1))))

(def- fence-lines
  "The bytes where the lines start that open on a fence, after the marks of
  an item or a quote too."
  (peg/compile ~(any (+ (* (+ (> -1 "\n") (not (> -1 1))) ($) (any (+ (set " \t>.)*+-") :d)) (+ "```" "~~~")) 1))))

(defn cut-at
  "The byte of TEXT where a line starts that nothing above it has a part in,
  as in the places markdown-llines settles on: at the margin, past a blank
  line, in no fence.  The first with LINES lines above it, or with UP the
  last with as many from it on; nil where there is none.  None is past a
  fence that stands in a list item or a quote."
  [text lines &opt up]
  (defn line-at [from] (string/slice text from (or (string/find "\n" text from) (length text))))
  (def places (peg/match cut-places text))
  (def out @[])
  (var fence nil)
  (var i 0)
  (each at [;(peg/match fence-lines text) math/inf]
    # The places up to the fence's line, in no fence.
    (while (<= (get places i math/inf) (min at (length text)))
      (unless fence (array/push out (places i)))
      (++ i))
    (when (< at math/inf)
      (def line (line-at at))
      # One that stands in an item or a quote never closes here.
      (if fence (when (fence-close? line fence) (set fence nil))
        (set fence (or (fence-open-info line) [0 math/inf])))))
  (var from (if up (length text) 0))
  (var n (if up 1 0))
  (find (fn [at]
          (+= n (length (string/find-all "\n" (string/slice text (min at from) (max at from)))))
          (set from at)
          (>= n lines))
        (if up (reverse! out) out)))

(defn heading-marker-end "[marker-end level] for an ATX heading, else nil." [line]
  (when-let [m (peg/match ~(* (<- (between 1 6 "#")) (+ " " -1) ($)) line)]
    [(m 1) (length (m 0))]))

(defn list-marker-end
  "[end task] of a list-marker prefix (task :done / :open / nil), else nil.
  The mark stands at most MOST columns in, 8 by default."
  [line &opt most]
  (default most 8)
  # A number with nothing after it yet (`60.' while its item streams in)
  # is an item already, so it does not draw as prose and then jump.
  (when-let [m (peg/match ~(* (between 0 ,most " ")
                             (+ (* (set "-*+") " ")
                                (* (between 1 9 :d) (set ".)") (+ " " (> 0 (* (any " ") -1)))))
                             (? (* "[" (<- (set " xX")) "] ")) ($)) line)]
    (if (= 2 (length m))
      [(m 1) (if (= (m 0) " ") :open :done)]
      [(m 0) nil])))

(defn blockquote-prefix-end
  "End of a blockquote prefix, else nil.  Its first mark stands at most MOST
  columns in, 3 by default."
  [line &opt most]
  (default most 3)
  (when-let [m (peg/match ~(* (between 0 ,most " ") (some (* ">" (? " "))) ($)) line)] (m 0)))

(defn- quote-depth "How many `>' marks LINE opens on." [line &opt most]
  (if-let [end (blockquote-prefix-end line most)] (count |(= $ 62) (string/slice line 0 end)) 0))

(defn- unquoted "LINE after its quote marks." [line &opt most] (string/slice line (or (blockquote-prefix-end line most) 0)))

(defn- strip-closing-hashes
  "A heading's text without its closing #s (and the spaces before them)."
  [t]
  (def r (string/trimr t " "))
  (var i (length r))
  (while (and (pos? i) (= 35 (in r (dec i)))) (-- i))
  (cond (= i (length r)) t
        (zero? i) ""
        (= 32 (in r (dec i))) (string/trimr (string/slice r 0 i) " ")
        t))

(defn- thematic-break? [line]
  (truthy? (peg/match ~(* (between 0 3 " ") (+ (* "-" (at-least 2 (* (any " ") "-")))
                                                 (* "*" (at-least 2 (* (any " ") "*")))
                                                 (* "_" (at-least 2 (* (any " ") "_"))))
                          (any " ") -1) line)))

# ---------------------------------------------------------------- inline spans

(defn- prefix-at? [text i p] (and (<= (+ i (length p)) (length text)) (= p (string/slice text i (+ i (length p))))))

(defn- source-file? "Whether TEXT ends as a source file's name does." [text]
  (peg/match ~(thru (* "." (+ "lisp" "asd" "py" "jsonc" "json" "md" "js" "ts" "sh" "txt" "toml" "yaml" "yml" "rs" "go" "zig" "c" "h" "html" "css" "janet") -1)) text))

(defn code-spans
  "The spans over the inline code run [START END): an id all quiet, a path's
  folders quiet under its last segment, a name bright but for its package and
  punctuation; each carrying the file it names."
  [text start end]
  (def body (string/slice text start end))
  (def n (length body))
  (def quiet (array/new-filled n false))
  (def tone
    (cond (peg/match ~(* (+ (between 7 40 (set "0123456789abcdef")) (at-least 3 :d)
                            (* (at-least 8 (set "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ")) (? (* "/" (some (set "0123456789abcdef")) (? "…")))))
                         -1) body)
          (do (for i 0 n (put quiet i true)) :inline-code)
          (and (not (some theme/blank-byte? body))
               (or (peg/match ~(+ (* (+ "~" ".." ".") "/") (* (any (if-not "/" 1)) (if-not "/" 1) "/")) body)
                   (source-file? body)))
          (let [last-i (if (string/has-suffix? "/" body) (dec n) n)
                cut (find-index |(= $ 47) (reverse (string/slice body 0 last-i)))]
            (when cut (for i 0 (- last-i cut) (put quiet i true)))
            (when (< last-i n) (put quiet last-i true))
            :code-path)
          (let [pkg (if-let [at (last (string/find-all "::" body))] (+ at 2)
                      (if (peg/match ~(* (range "az") (any (+ (range "az" "09") (set ".-"))) ":" (if-not (+ ":" :s) 1)) body)
                        (inc (string/find ":" body)) 0))]
            (for i 0 pkg (put quiet i true))
            (for i 0 n (when (string/check-set "*+{}," (string/from-bytes (in body i))) (put quiet i true)))
            :inline-code)))
  (def link (path-target-uri body true))
  (def spans @[])
  (for i 0 n
    (def piece (if (quiet i) :code-quiet tone))
    (def l (last spans))
    (if (and l (= piece (l :tone)))
      (put l :end (+ start i 1))
      (array/push spans (mspan (+ start i) (+ start i 1) :tone piece :link link))))
  spans)

(def- escapable
  "A backslash and the mark it makes text of, where that could be one."
  (peg/compile ~(* "\\" (+ (set "*_`[]#~<>") (* "$" :d) (* "&" (some (+ :w "#")) ";")))))

(defn- escaped-item?
  "Whether the backslash at AT keeps a line's start from being a list's:
  `1\\. x', `\\- x'."
  [text at]
  (var from at)
  (while (and (pos? from) (index-of (in text (dec from)) (string/bytes " 0123456789"))) (-- from))
  (and (or (zero? from) (= 10 (in text (dec from))))
       (= at (first (or (peg/match ~(* (any " ") (+ (* (between 1 9 :d) ($) "\\" (set ".)")) (* ($) "\\" (set "-+"))) " ") text from) [])))))

(def- own-backslashes
  "What makes a word a path or a pattern, whose backslashes are its own: one
  before what is no mark (C:\\Users, \\d+\\.\\d), one right after a folder's,
  a variable's or a quote's end (..\\_x, ${env:TEMP}\\_x, '\\*') or a leading
  ^, one in a quoted /pattern/ or s/pattern/, \\*.ts, or a bare .+ or [^ of a
  pattern."
  (peg/compile ~(thru (+ (* "\\" (if-not (set "*_`[]#~<>$&") 1))
                         (* (set ".~}):%\"'") "\\" (set "*_["))
                         (* (+ (! (> -1 1)) (> -1 (set "\"'(|/"))) "^\\")
                         (* (set "\"'") (? "s") "/" (thru "\\"))
                         (* "\\*." :w)
                         (* "." (+ "+" (* "*" (set "?)\\")))) "[^" "(?"))))

(def- formula
  "A \\(formula\\) or \\[formula\\] that closes, and holds what only a formula
  does: what stands in it is its own."
  (peg/compile (let [body (fn [close] ~(* (> 0 (* (any (if-not (+ ,close (set "\\^_={}")) 1)) (not ,close) (set "\\^_={}")))
                                          (thru ,close)))]
                 ~(* (+ (* `\(` ,(body `\)`)) (* `\[` ,(body `\]`))) ($)))))

(defn- run-end "The end of the run of the byte at POS in TEXT." [text pos]
  (var i pos)
  (while (= (get text i) (in text pos)) (++ i))
  i)

(defn- code-span
  "[start end after] of the code span opened by the backticks at POS: its
  text's bounds and the end of its closing run, one as long as the opening
  one.  One blank at each end of the text is its marks', so a backtick can
  stand there.  Nil when none closes it: the whole run is then text."
  [text pos]
  (def start (run-end text pos))
  (def n (- start pos))
  (var close (string/find "`" text start))
  (while (and close (not= n (- (run-end text close) close)))
    (set close (string/find "`" text (run-end text close))))
  (when close
    (def pad (if (and (theme/blank-byte? (in text start)) (theme/blank-byte? (in text (dec close)))
                      (not (all theme/blank-byte? (string/slice text start close)))) 1 0))
    [(+ start pad) (- close pad) (+ close n)]))

(defn- color-open
  "[end rgb] of a strict <span style=\"color:#rrggbb\"> opener at POS."
  [text pos]
  (when-let [m (peg/match ~(* "<span style=\"color:" (any " ") "#" (<- (6 :h)) "\">" ($)) text pos)]
    [(m 1) (tuple ;(map |(scan-number (string/slice (m 0) $ (+ $ 2)) 16) [0 2 4]))]))

(defn- link-tail
  "[destination end] of the `(destination \"title\")' at POS, or nil.  The
  destination is <...>, or a run without blanks whose parentheses pair up
  (32 deep at most, as CommonMark has it);
  one with blanks in it (a file's name) stands where no title follows."
  [text pos]
  (defn destination-end [from blanks]
    (var depth 0) (var i from) (var end nil)
    (while (and (nil? end) (<= depth 32) (< i (length text)))
      (def c (in text i))
      (cond (= c 92) (++ i)
            (= c 40) (++ depth)
            (= c 41) (if (zero? depth) (set end i) (-- depth))
            (or (= c 10) (and (not blanks) (theme/blank-byte? c))) (set end i))
      (++ i))
    (when (and end (zero? depth)) end))
  (defn closed [end]
    (when end
      (when-let [m (peg/match ~(* (? (* :s+ (+ (* `"` (any (+ (* "\\" 1) (if-not `"` 1))) `"`)
                                               (* "'" (any (+ (* "\\" 1) (if-not "'" 1))) "'")
                                               (* "(" (any (+ (* "\\" 1) (if-not (set "()") 1))) ")"))))
                                  :s* ")" ($)) text end)]
        (m 0))))
  (when (= 40 (get text pos))
    (def from ((peg/match ~(* :s* ($)) text (inc pos)) 0))
    (def angled (first (or (peg/match ~(* "<" (any (+ (* "\\" 1) (if-not (set "<>\n") 1))) ">" ($)) text from) [])))
    (some (fn [end] (when-let [after (closed end)] [(string/slice text from end) after]))
          [angled (destination-end from false) (destination-end from true)])))

(defn- code-call?
  "Whether the [WORDS](DESTINATION) after the byte BEFORE is code -- an index
  and a call, handlers[name](event) or [Symbol.iterator](), or a lambda,
  [this](int x) -- and no link: beside a name or a closing bracket, after what
  a lambda captures or with blanks in it, a destination is an address, a
  #place, a folder's or a file's."
  [before words destination]
  (def beside (or (word-byte? before) (index-of before [41 93])))
  (and (or beside (empty? destination) (= words "this") (index-of (in words 0) [38 61]) (some theme/blank-byte? destination))
       (not (or (peg/match ~(+ (set "#<") (thru "/") (* :a (any (+ :w (set "+.-"))) ":" (if-not (+ ":" :s) 1))) destination)
                (if beside (source-file? destination)
                  (peg/match ~(thru (* "." (between 1 5 :w) -1)) destination))))))

(def- entities
  "The named HTML entities drawn as their characters."
  {"lt" "<" "gt" ">" "amp" "&" "quot" "\"" "apos" "'" "nbsp" " "
   "lsquo" "‘" "rsquo" "’" "ldquo" "“" "rdquo" "”" "laquo" "«" "raquo" "»"
   "mdash" "—" "ndash" "–" "hellip" "…" "middot" "·" "bull" "•"
   "larr" "←" "rarr" "→" "uarr" "↑" "darr" "↓" "harr" "↔" "lArr" "⇐" "rArr" "⇒"
   "times" "×" "divide" "÷" "plusmn" "±" "minus" "−" "le" "≤" "ge" "≥" "ne" "≠" "asymp" "≈" "infin" "∞"
   "deg" "°" "copy" "©" "reg" "®" "trade" "™" "sect" "§" "para" "¶" "euro" "€" "pound" "£" "yen" "¥" "cent" "¢"})

(defn- entity-text
  "What the HTML entity NAME (`rarr', `#8594', `#x2192') is drawn as, nil
  for one unknown or with nothing to see: a control or a zero-width one."
  [name]
  (if-let [[cp] (peg/match ~(* "#" (+ (* (set "xX") (number (between 1 6 :h) 16)) (number (between 1 7 :d) 10)) -1) name)]
    (when (and (<= 32 cp 0x10FFFF) (not (<= 0xD800 cp 0xDFFF)))
      (def ch (width/encode cp))
      (cond (= cp 0xA0) " "
            (and (not (text/control-at ch 0)) (pos? ((text/char-width-at ch 0) 0))) ch))
    (entities name)))

(def- mark-rules
  "Where a run of * _ or ~ styles something, by what stands on each side of
  it; anywhere else it is drawn as written.  It opens at a word's edge
  outside with a word, a quote, a bracket or a mark inside, and closes with
  the mirror image: 2*x, *.js, V^*, count(*) and AWS_* are text.  Two or more
  may also stand inside a word (:inside), as in `**bold**text'."
  (let [rules ~{# A letter of a script with blanks between its words; a CJK
                # one, a dash or a sign (:wide) is an edge.
                :accented (+ (* (range "\xC3\xD4") (range "\x80\xBF")) "µ" "¹" "²" "³")
                :letter (+ :w "_" :accented)
                :blank (+ -1 :s "\u3000" "\u00A0")
                :wide (* (! (+ :blank :accented)) (range "\x80\xFF"))
                :letter-before (+ (> -1 (+ :w "_")) (> -2 :accented))
                :blank-before (+ (! (> -1 1)) (> -1 :s) (> -3 "\u3000") (> -2 "\u00A0"))
                :wide-before (* (> -1 (range "\x80\xFF")) (! (+ :letter-before :blank-before)))
                :edge-before (+ :blank-before :wide-before (> -1 (set "([{\"'-+*_~")) (> -3 "br>") (> -2 "/>"))
                :edge (+ :blank :wide (set ")]}\"'-+*_~") "<br" "\\\n" "¹" "²" "³" (* (set ".,;:!?") (! :letter)))
                # What cites a source right after its name: *Smith et al.*[1],
                # *Jones*[^2], *the guide*(2020); p[*i][j] and f(*a) cite none.
                :cited (+ (* "[^" (some (if-not (set "] \n") 1)) "]")
                          (* "[" (between 1 3 :d) (+ (set "],;-") "–"))
                          (* "(" (4 :d) (? (range "az")) (set "),;")))
                # A quote inside has words on its other side: "*" is a star.
                :quote (* (set "\"'") (! (+ :blank (set "\"',;:)]}"))) 1)
                :quote-before (> -2 (* (! (+ :blank (set "\"',([{"))) 1 (set "\"'")))
                # A star beside a _ is a file pattern's: *_test.go, AWS_*.
                :one (+ (* (! (> -1 "_")) "*" (! "_"))
                        (* (! (* (> -1 "*") (! (> -2 "**")))) "_" (! (* "*" (! "*")))))
                # What follows the first of *he*/*she*.
                :beside (* (set "/|") "*" (+ :letter :wide) (any (if-not (set "*\n") 1)) (! :blank-before) "*" (+ :edge :beside))
                # The f of f(x), alone between its stars.
                :symbol-before (+ (> -2 (* :edge-before "*" :a)) (> -3 (* :edge-before "*" :accented)))
                :one-opens (+ (* :edge-before :one (+ :letter :wide :quote (set "([`") (* (+ (set "{<$~") (* (some "-") " ")) :letter) "**" "~~") (constant :edge))
                              # The second of *he*/*she*, where the first closed.
                              (* (> -2 (* "*" (set "/|"))) "*" (+ :letter :wide) (constant :beside)))
                :one-closes (* (+ :letter-before :wide-before :quote-before (> -1 (set ")]}>.,:;!?%`")) (> -2 (+ "**" "~~")))
                               (+ (* :one (+ :edge :beside :cited))
                                  # f(x), and an ordinal's letter: the *n*th item.
                                  (* :symbol-before :one (+ "(" (* (+ "th" "st" "nd" "rd") (! :letter)))))
                               (constant :edge))
                :two (+ (between 2 3 "*") "~~")
                :under (between 2 3 "_")
                :lead (+ :quote (* (set ".!:") :letter) (* (between 1 3 "*") :lead) (if-not (+ :blank (set "\"').!:/*]},;?")) 1))
                # /help and /usr/bin, but no **/dist/** or **/a.js of file patterns.
                :rooted (* "/" (> 0 :letter) (to "**") (! (> -1 (+ :s (set "/,=!|")))))
                :two-opens (+ (* :edge-before (+ :two :under) (+ :lead :rooted) (constant :edge))
                              (* (! (+ :letter-before (> -1 (set ")]}")))) :two :lead (constant :edge))
                              (* (+ :letter-before (> -1 (set ")]}"))) :two :lead (constant :inside)))
                :trail (* (! :blank-before) (+ :quote-before (! (> -1 (set "([{\"'")))))
                :two-closes (* :trail
                               (+ (* (+ :two :under) (+ :edge :cited) (constant :edge))
                                  (* (! (* (+ :wide-before (> -1 (set "!=,:|"))) :two "/" (! "*"))) :two (! (+ :letter (set "([{"))) (constant :edge))
                                  # `**Note:**text'
                                  (* (+ :wide-before (> -1 (set ".:!?"))) :two :letter (constant :edge))
                                  (* :two (+ :letter (set "([{")) (constant :inside))))}]
    (tabseq [rule :in [:one-opens :one-closes :two-opens :two-closes]]
      rule (peg/compile (merge (table ;(kvs rules)) {:main rule})))))

(defn- flanks
  "[opens closes] for the emphasis run [POS END) of TEXT, each :edge, :inside
  a word or nil."
  [text pos end]
  (map |(first (or (peg/match (mark-rules $) text pos) []))
       (case (- end pos) 1 [:one-opens :one-closes] (if (< (- end pos) 4) [:two-opens :two-closes] []))))

(defn- unclosed
  "How many brackets of [FROM TO) of TEXT stay open, -1 when one closes that
  opened before it; the ) of a leading number or letter is none: `1) First',
  `B)', `iv)', but for a letter's in a call, free(*a)."
  [text from to]
  (var depth 0)
  (each b (string/slice text (first (or (peg/match ~(* (+ (between 1 3 :d) (* (! (+ (> -2 "(*") (> -3 "(**"))) (+ (between 1 4 (set "ivxIVX")) :a))) ")" ($)) text from) [from])) to)
    (cond (neg? depth) (break) (index-of b [40 91 123]) (++ depth) (index-of b [41 93 125]) (-- depth)))
  depth)

(defn- pairing
  "Whether the marks O and RUN around [FROM TO) of TEXT style it: not where
  one stands inside a word and the text has blanks, where a folder ends it and
  a file pattern may (`src/** or test/**', but not `**GET /users/**'), or
  where a bracket or a quote around one ends before the other, as in f(*a) and
  g(b*).  :next when an opener before O may still pair with RUN; O opens no
  more when what is wrong is its own."
  [text o run from to]
  (def body (string/slice text from to))
  (def depth (unclosed text from to))
  (def blanks (some theme/blank-byte? body))
  (defn quoted? [at beside]
    (def b (get text at))
    (and (index-of b [34 39]) (not (word-byte? (get text beside))) (string/find (string/from-bytes b) body)))
  (def after (+ (run :at) (run :len)))
  # Whether the next mark can only close: O is that one's then.
  (defn closer-next? []
    (when-let [at (string/find "**" text after)
               [opens closes] (flanks text at (run-end text at))]
      (and closes (not opens))))
  (cond (= :inside (o :opens) (run :closes)) :next
        (or (neg? depth) (and blanks (= :inside (o :opens))) (quoted? (dec (o :at)) (- (o :at) 2))) (do (put o :opens nil) :next)
        (not (or (pos? depth) (and blanks (= :inside (run :closes))) (quoted? after (inc after))
                 (and (string/has-suffix? "/" body)
                      (not (peg/match ~(* (! "/") (some (+ :w (set "/._:~-"))) -1) body))
                      (or (= 47 (get text (dec (o :at)))) (string/find "**" body) (closer-next?)))))))

(def- dunder
  "One name between two __, `__init__' or `__tests__': its own, not bold."
  (peg/compile ~(* "__" (some (if-not "__" (+ :w "_"))) "__" (! (+ :w "_")) ($))))

(defn- under
  "STYLE, an inner run's, with what OUTER, the style around it, adds: an
  outer link is where it goes, and an outer colour colours it unless it has
  one of its own."
  [style outer]
  (eachp [k v] outer
    (when (or (nil? (style k)) (= k :link) (and (= k :tone) (dictionary? v) (not (dictionary? (style k)))))
      (put style k v)))
  style)

(def- plain-run
  "The bytes up to the next one that may start a mark, a link or a path."
  (peg/compile ~(* (any (if-not (set "\\`<&![]*_~/.hH") 1)) ($))))

(defn inline-spans
  "Inline markdown spans from START: `code`, **strong**, __strong__, *em*,
  _em_, ***both***, ~~strike~~, escapes, [text](url) and <url> links, bare
  URLs, paths, and strict <span style=\"color:#RRGGBB\"> regions, over the
  lines TEXT holds.  A span's :shown is the text drawn in its place: an
  entity's character, or the line break of a <br>, which is :broken there."
  [text start]
  (def len (length text))
  # What is drawn or hidden as it stands, and the marks around styled runs:
  # an opening one has the :style it starts, a closing one :closes it.
  (def pieces @[])
  # The emphasis runs not paired yet, the first PAIRED of them openers no
  # closer so far takes, and the [ and colour regions still open.
  (def runs @[])
  (var paired 0)
  (def closed "Where a paired closing run ends." @{})
  (def opened @[])
  (var pos start)
  # Where the last backslash's word ends, and the word when its backslashes
  # are its own.
  (var word-end 0)
  (var own nil)
  (defn piece [from to & style] (when (< from to) (array/push pieces (mspan from to ;style))))
  (defn mark [from to style] (piece from to :hidden true :style style :closes (nil? style)))
  (defn pair-runs
    # Pair the emphasis runs met since the FROMth, as CommonMark does: each
    # closer with the nearest opener whose text it styles.  The openers left stay.
    [from]
    (var k (max from paired))
    (while (< k (length runs))
      (def run (runs k))
      (defn matches? [o]
        (and (o :opens) (or (not= :beside (o :opens)) (closed (dec (o :at))))
             (= (o :char) (run :char)) (or (= (o :len) (run :len)) (= 3 (o :size)) (= 3 (run :size)))))
      (var go (run :closes))
      (while (and go (pos? (run :len)))
        (var i k)
        (var fits :next)
        (while (= :next fits)
          (def o (get runs (-- i)))
          (set fits (cond (< i from) false (matches? o) (pairing text o run (+ (o :at) (o :len)) (run :at)) :next)))
        (if (not fits) (set go false)
          (let [o (runs i)
                n (min 2 (o :len) (run :len))]
            (-= (o :len) n)
            (def at (+ (o :at) (o :len)))
            (mark at (+ at n) (cond (= 126 (run :char)) {:strike true}
                                    (= n 2) {:tone :inline-strong :bold true :ground :chip}
                                    {:italic true}))
            (mark (run :at) (+ (run :at) n) nil)
            (+= (run :at) n)
            (-= (run :len) n)
            (put closed (run :at) true)
            (def left (if (zero? (o :len)) i (inc i)))
            (array/remove runs left (- k left))
            (set k left))))
      (if (and (run :opens) (pos? (run :len))) (++ k) (array/remove runs k))))
  (defn open [kind end & more]
    (array/push opened (struct :kind kind :from pos :to end :runs (length runs) ;more))
    (set pos end))
  (defn close
    # End the Ith open region with the mark up to END, STYLE over its text.
    [i end style]
    (def o (opened i))
    (pair-runs (o :runs))
    (array/remove runs (o :runs) (length runs))
    (set paired (min paired (length runs)))
    (mark (o :from) (o :to) style)
    (mark pos end nil)
    (array/remove opened i (length opened))
    (set pos end))
  (defn innermost [kind] (last (seq [[i o] :pairs opened :when (= kind (o :kind))] i)))
  (defn bare
    # FIND's end of the bare URL or path at POS, which ends before the mark
    # that closes the emphasis or the label it stands in.
    [find-end]
    (var stop nil)
    (unless (and (empty? runs) (empty? opened))
      (var i pos)
      (while (and (nil? stop) (< i len) (not (theme/blank-byte? (in text i))))
        (def c (in text i))
        (def end (if (index-of c [42 95 126]) (run-end text i) (inc i)))
        (when (or (and (= c 93) (innermost :label) (= 40 (get text end)))
                  (and (some |(and (= c ($ :char)) ($ :opens)) runs) (get (flanks text i end) 1)))
          (set stop i))
        (set i end)))
    (find-end (if stop (string/slice text 0 stop) text) pos start))
  (while (< (set pos (first (peg/match plain-run text pos))) len)
    (def ch (in text pos))
    (case ch
      92 (do
           (when (>= pos word-end)
             (var from pos)
             (while (and (pos? from) (not (theme/blank-byte? (in text (dec from))))) (-- from))
             # A drive's path goes on over a blank: C:\Program Files\_x.
             (def drive (and own (= from (inc word-end)) (peg/match ~(thru (* :a `:\`)) own)))
             (set word-end ((peg/match ~(* (any :S) ($)) text pos) 0))
             (def word (string/slice text from word-end))
             (set own (cond drive own (peg/match own-backslashes word) word)))
           (def mark? (peg/match escapable text pos))
           (cond (when-let [[end] (peg/match formula text pos)] (set pos end)) nil
                 (or (and mark? (not own)) (escaped-item? text pos)) (do (piece pos (inc pos) :hidden true) (+= pos 2))
                 # A backslash ending a line that has one after it is a line break's.
                 (and (= 10 (get text (inc pos))) (not own)) (do (piece pos (inc pos) :hidden true) (++ pos))
                 (+= pos (if (or mark? (= 92 (get text (inc pos)))) 2 1))))
      96 (if-let [[from to end] (code-span text pos)]
           (do (piece pos from :hidden true)
             (array/concat pieces (code-spans text from to))
             (piece to end :hidden true)
             (set pos end))
           (set pos (run-end text pos)))
      60 (let [[color-end rgb] (or (color-open text pos) [])
               region (and (prefix-at? text pos "</span>") (innermost :color))
               [link-end destination] (or (autolink text pos) [])
               br-end (first (or (peg/match ~(* "<" (set "bB") (set "rR") (any " ") (? "/") ">" (any " ") ($)) text pos) []))]
           (cond color-end (open :color color-end :style {:tone (theme/vstyle :fg rgb)})
                 region (close region (+ pos 7) ((opened region) :style))
                 link-end (do (piece pos (inc pos) :hidden true)
                            (piece (inc pos) (dec link-end) :tone :link :underline true :link (markdown-target-uri destination))
                            (piece (dec link-end) link-end :hidden true)
                            (set pos link-end))
                 # One that ends its line adds no other break to that line's.
                 br-end (do (if (index-of (get text br-end) [nil 10]) (piece pos br-end :hidden true) (piece pos br-end :shown "\n" :broken true))
                          (set pos br-end))
                 (++ pos)))
      38 (if-let [[name end] (peg/match ~(* "&" (<- (some (+ :w "#"))) ";" ($)) text pos)
                  shown (entity-text name)]
           (do (piece pos end :shown shown) (set pos end))
           (++ pos))
      33 (if (= 91 (get text (inc pos))) (open :label (+ pos 2) :image true) (++ pos))
      91 (open :label (inc pos))
      93 (let [i (innermost :label)
               bracket (and i (opened i))
               [destination end] (or (and bracket (not (bracket :dead)) (> pos (bracket :to)) (link-tail text (inc pos))) [])
               code (and end (not (bracket :image)) (code-call? (get text (dec (bracket :from))) (string/slice text (bracket :to) pos) destination))]
           (cond (and end (not code)) (let [uri (markdown-target-uri destination)]
                       (close i end (if uri {:tone :link :underline true :link uri} {}))
                       # No link stands in another one's label; an image may.
                       (unless (bracket :image)
                         (eachp [k o] opened
                           (when (and (= :label (o :kind)) (not (o :image))) (put opened k (merge o {:dead true}))))))
                 (do (when i (array/remove opened i)) (++ pos))))
      (let [end (run-end text pos)
            emphasis (or (= ch 42) (= ch 95) (and (= ch 126) (= 2 (- end pos))))
            url (and (peg/match ~(+ "http" "HTTP") text pos)
                     (bare bare-url-end))
            name (and (= ch 95) (first (or (peg/match dunder text pos) [])))
            path (and (not emphasis) (peg/match ~(* (? (+ "~" ".." ".")) "/") text pos) (bare bare-path-end))]
        (cond name (set pos name)
              emphasis (let [[opens closes] (flanks text pos end)]
                         (when (or opens closes)
                           (array/push runs @{:at pos :len (- end pos) :size (- end pos) :char ch :opens opens :closes closes})
                           # In a label they wait: a link's marks pair within it.
                           (when (empty? opened) (pair-runs 0) (set paired (length runs))))
                         # The folder a file pattern's star stands before is no path.
                         (set pos (if (or opens (not= 47 (get text end))) end (inc end))))
              url (let [link (string/replace-all "&amp;" "&" (string/slice text pos url))]
                    (each at [;(filter |(< $ url) (string/find-all "&amp;" text pos)) url]
                      (piece pos at :tone :link :underline true :link link)
                      (when (< at url) (piece at (+ at 5) :tone :link :underline true :link link :shown "&"))
                      (set pos (if (< at url) (+ at 5) url))))
              path (do (when-let [uri (path-target-uri (string/slice text pos path))] (piece pos path :link uri))
                     (set pos path))
              (++ pos)))))
  (pair-runs 0)
  # Each piece in the style of the marks around it, and the text between.
  (def spans @[])
  (def styles @[@{}])
  (var at start)
  (defn between [to]
    (when (and (< at to) (not (empty? (last styles))))
      (array/push spans (merge (last styles) {:start at :end to}))))
  (each p (sort-by |($ :start) pieces)
    (between (p :start))
    (set at (p :end))
    (def style (p :style))
    (cond (not (p :hidden)) (array/push spans (under p (last styles)))
          # A colour's mark names it, so its line is known for one.
          (let [tone (get style :tone)]
            (array/push spans (mspan (p :start) (p :end) :hidden true :tone (when (dictionary? tone) tone)))))
    (cond style (array/push styles (under (merge style) (last styles)))
          (p :closes) (array/pop styles)))
  (between len)
  spans)

(defn- inline
  "[text spans] of SOURCE's inline markdown, each :shown text in its place."
  [source]
  (def spans (inline-spans source 0))
  (if (some |($ :shown) spans)
    (let [out @""]
      (var from 0) (var moved 0)
      (each s spans
        (+= (s :start) moved)
        (when-let [shown (s :shown)]
          (buffer/push out (string/slice source from (- (s :start) moved)) shown)
          (set from (s :end))
          (+= moved (- (+ (s :start) (length shown)) (+ (s :end) moved)))
          (put s :shown nil))
        (+= (s :end) moved))
      (buffer/push out (string/slice source from))
      [(string out) spans])
    [source spans]))

(defn- spans-within
  "The parts of SPANS in [FROM TO), as spans of that slice."
  [spans from to]
  (seq [s :in spans :when (and (< (s :start) to) (> (s :end) from))]
    (merge s {:start (- (max from (s :start)) from) :end (- (min to (s :end)) from)})))

(defn- broken-lines
  "TEXT and its SPANS as [text spans] for each of its lines."
  [text spans]
  (var from 0)
  (seq [line :in (string/split "\n" text)]
    (def at from)
    (set from (+ at (length line) 1))
    [line (spans-within spans at (dec from))]))

(defn token-spans "Styled spans for syntax TOKENS." [tokens]
  (seq [[s e kind] :in tokens :let [tone (syntax/token-tone kind)] :when tone] (mspan s e :tone tone)))

(defn command-token-spans "Syntax spans for an executable command." [command]
  (token-spans (syntax/tokenize-shell command)))

(defn compact-inline-text
  "[text spans] with the hidden markers removed."
  [text spans]
  (def hidden (filter |($ :hidden) spans))
  (defn shift [off] (- off (sum (map |(max 0 (- (min off ($ :end)) ($ :start))) hidden))))
  (def out @"")
  (var from 0)
  (each s hidden (buffer/push out (string/slice text from (s :start))) (set from (s :end)))
  (buffer/push out (string/slice text from))
  [(string out) (seq [s :in spans :when (not (s :hidden))] (merge s {:start (shift (s :start)) :end (shift (s :end))}))])

# ----------------------------------------------------------------------- tables

(defn table-row-cells
  "One | row's trimmed cells, outer pipes stripped; \\| and pipes in code
  spans stay in their cell."
  [line]
  (def text (string/trim line " "))
  (def cells @[@[]])
  (var closed false)
  (var at 0)
  (while (< at (length text))
    (def c (in text at))
    (def end (cond (= c 92) (min (length text) (+ at 2))
                   (= c 96) (get (code-span text at) 2 (run-end text at))
                   (= c 124) (inc at)
                   ((peg/match ~(* (some (if-not (set "\\`|") 1)) ($)) text at) 0)))
    (if (set closed (= c 124)) (array/push cells @[]) (array/push (last cells) (string/slice text at end)))
    (set at end))
  (when closed (array/pop cells))
  (when (and (pos? (length text)) (= (in text 0) 124)) (array/remove cells 0))
  (if (empty? cells) @[""]
    (map |(string/trim (string/replace-all "\\|" "|" (string/join $ "")) " ") cells)))

(defn table-cell "CELL as [text spans], hidden markers removed, a line break for each <br>." [cell]
  (compact-inline-text ;(inline cell)))

(def min-table-key-value-width 8)

(def min-table-record-value-width
  "Narrowest value column a record keeps beside its labels: under it most
  words of a value would break mid-word, so each label stands above its
  value instead." 14)

(def min-table-grid-column-width
  "Narrowest a column of long cells wraps them in before the table becomes
  records: a cell that fits two rows of fewer columns may wrap that
  narrow." 12)

(defn- recall
  "What MAKE made for KEY in the reading before, or makes now.  MEMO: :was
  what that one asked for, :now what this one does, so that what no reading
  asks for any more goes."
  [memo key make]
  (def now (memo :now))
  (or (now key) (set (now key) (or ((memo :was) key) (make)))))

(defn table-memo
  "What a reading of a text's tables keeps for the next, its :now: each
  row's cells, the rows a cell wraps in at a width, a row as it is laid
  out.  WAS, what the reading before kept."
  [&opt was]
  @{:was (or was @{}) :now @{}})

(defn- remembered-wraps [memo]
  (fn [cell w]
    (util/pause)
    (recall memo [:wraps w cell] |(table/wrapped-rows cell w))))

(defn- two-row-width
  "Fewest columns, from FROM (CELL's longest word) up to CAP, that CELL
  wraps in at most two rows (WRAPS, how many it takes)."
  [cell from cap wraps]
  (var w from)
  (while (and (< w cap) (> (wraps cell w) 2)) (++ w))
  (min w cap))

(defn table-column-floors
  "Each column's floor over ALL-ROWS: its longest word (`longest-word-width':
  CJK prose breaks between any two characters), so no word breaks inside
  a column, and at least min-table-grid-column-width -- less where every
  cell then fits two rows (`Light' `lunch'), so a table of short phrases
  wraps them rather than turning to records.  In CONTENT-WIDTH a word's
  floor is held to a third of it: a word that long (a URL) breaks inside
  its column, after its / . - or _, rather than squeezing the prose beside
  it."
  [all-rows columns &opt content-width wraps]
  (default wraps table/wrapped-rows)
  (def word-cap (if content-width (max min-table-grid-column-width (math/floor (/ content-width 3))) math/inf))
  (seq [i :range [0 columns]]
    (var floor 0)
    (each row all-rows
      (def cell (get row i ""))
      (def word (text/longest-word-width cell))
      (set floor (max floor (min word-cap word)))
      # Only a cell the floor so far leaves over two rows can raise it.
      (when (and (< floor min-table-grid-column-width) (pos? word) (> (wraps cell floor) 2))
        (set floor (max floor (two-row-width cell word min-table-grid-column-width wraps)))))
    floor))

(defn table-column-widths
  "Each column's width over ALL-ROWS, the widest of its cells (ui/table's
  fitted columns): COLUMNS of them, as many as the longest row by default.
  ROOM, the columns the cells have, is shared when they do not all fit:
  each column keeps its floor (FLOORS) and they split the rest in
  proportion to how much more each would take."
  [all-rows &opt columns room floors wraps]
  (def n (or columns (max 0 ;(map length all-rows))))
  (table/widths (seq [i :range [0 n]] {:min (get floors i 0)}) all-rows (or room math/inf)
                :gap 0 :fair true :wraps wraps))

(defn table-separator? "Whether LINE is a table's separator row." [line]
  (and (string/find "|" line) (string/find "-" line)
       (truthy? (peg/match ~(* (any " ") (set "|:-") (some (set "|:- ")) -1) line))
       (let [t (string/trim line " ")] (and (>= (length t) 3) (string/check-set "|:- " t)))))

(defn settled-line-count
  "How many of a still-arriving message's LINES are drawn yet."
  [lines]
  (def n (length lines))
  (defn pipe? [l] (truthy? (peg/match ~(* (between 0 3 " ") "|") (unquoted l))))
  (var run n)
  (while (and (pos? run) (pipe? (lines (dec run)))) (-- run))
  (def separator (find-index |(table-separator? (unquoted $)) (array/slice lines (max 0 (dec run)))))
  (def separator (and separator (+ separator (max 0 (dec run)))))
  (cond (= run n) n
        (nil? separator) run
        (= separator (dec n)) n
        (dec n)))

(defn table-alignments [separator-line]
  (map |(cond (and (string/has-prefix? ":" $) (string/has-suffix? ":" $) (> (length $) 1)) :center
              (string/has-suffix? ":" $) :right
              :left)
       (table-row-cells separator-line)))

(defn- table-cell-rows
  "CELL ([text spans]), each of its lines wrapped at WIDTH: one [text
  spans at] per row, trimmed at both ends, a word wider than the column
  broken inside it, AT the byte of the cell's text it starts on."
  [[text spans] width]
  (def rows @[])
  (var from 0)
  (each [line line-spans] (broken-lines text spans)
    (each [a0 b] (text/break-fragments line width width :soft true)
      (def raw (string/slice line a0 b))
      (def a (+ a0 (- (length raw) (length (string/triml raw " ")))))
      (def t (string/trim raw " "))
      (array/push rows [t (spans-within line-spans a (+ a (length t))) (+ from a)]))
    (+= from (length line) 1))
  rows)

(defn- cell-piece
  "What a copy reads of a table row's cell on one of the rows it wraps in
  (layout's plain-facts :cells): [FROM TO BYTE LENGTH TEXT AT], the columns
  FROM..TO its column of the table takes, the BYTE of the row its words
  there start on and their LENGTH, the cell's whole TEXT and where in it
  they are.  PIECE is `table-cell-rows'', or nil under its last."
  [from width byte piece text]
  [from (+ from width) byte (length (get piece 0 "")) text (get piece 2 (length text))])

(defn- cell-line-rows
  "ROWS of cells ([text spans]) as rows of plain text, a row for each line
  of a cell a <br> breaks: what a column's width is measured over."
  [rows]
  (mapcat (fn [cells]
            (def lines (map |(string/split "\n" (first $)) cells))
            (seq [k :range [0 (max 1 ;(map length lines))]] (map |(get $ k "") lines)))
          rows))

(defn markdown-table-llines
  "An aligned table behind │ separators, the header bold on a band, its
  cells wrapped in their columns when the widest do not fit CONTENT-WIDTH; a
  table whose columns cannot all keep their floors (table-column-floors)
  becomes one key/value record per row.  A row of more cells than the header
  has (a | its writer left bare) keeps them all, the last column holding
  what is over with its | between.  MEMO, a table-memo: what of it stood in
  the text read before is not worked out again."
  [header-line separator-line row-lines &named content-width memo]
  (default memo (table-memo))
  (def rows-in (remembered-wraps memo))
  (def header (map table-cell (table-row-cells header-line)))
  (def most (length header))
  (defn row-cells [line]
    (def cells (table-row-cells line))
    (while (and (> (length cells) most) (empty? (last cells))) (array/pop cells))
    (if (> (length cells) most)
      [;(array/slice cells 0 (dec most)) (string/join (array/slice cells (dec most)) " | ")]
      cells))
  (def rows (seq [line :in row-lines]
              (util/pause)
              (recall memo [:cells most line] |(map table-cell (row-cells line)))))
  (def labels (map |(string/replace-all "\n" " " (first $)) header))
  (def values (cell-line-rows rows))
  (def grid [;(cell-line-rows [header]) ;values])
  (def natural (table-column-widths grid (length header)))
  # The room the cells have: the width less a ` │ ' between each two
  # columns, as the row draws them -- the rule between rows spans it all.
  (def room (and content-width (- content-width (* 3 (max 0 (dec (length natural)))))))
  # A table whose columns cannot all keep their floors becomes records.
  # A floor's long word (a URL) is held to a third of the width, so such a
  # word wraps in its column rather than squeezing the prose beside it to
  # min-table-grid-column-width, or turning the table into records.
  (def floors (table-column-floors grid (length header) content-width rows-in))
  (def records (and room (> (sum floors) room)))
  (def widths (if (and room (not records)) (table-column-widths grid (length header) room floors rows-in) natural))
  # Each row as its lines in this layout, two rows alike each their own.
  (defn laid [layout lay]
    (def alike @{})
    (seq [[ri cells] :pairs rows :let [line (row-lines ri) nth (get alike line 0)]]
      (util/pause)
      (put alike line (inc nth))
      (recall memo [:laid layout line nth] |(lay cells))))
  (if records
    # The labels' column is held to a third of the width, yet never under
    # the longest word of a label: a longer label wraps in it at its
    # words, bold on each of its rows, and the values keep the rest.
    # Where the longest label and the longest value fit side by side,
    # the labels keep their whole width: no label wraps for nothing.
    # Where that would leave the values under min-table-record-value-width
    # and under the longest value (a narrow window), each label stands on a row of its own and its
    # value under it, two columns in: neither a label nor a value's words
    # are split into a column too narrow for them.
    (let [longest-word (max 0 ;(map text/longest-word-width labels))
          longest-label (max 0 ;(map theme/text-display-width labels))
          longest-value (max 0 ;(map theme/text-display-width (mapcat identity values)))
          label-width (if (<= (+ longest-label 3 longest-value) content-width)
                        longest-label
                        (min longest-label
                             (max min-table-key-value-width longest-word (math/floor (/ content-width 3)))))
          stacked (> (+ label-width 3) (- content-width (min longest-value min-table-record-value-width)))
          value-indent (if stacked 3 (+ label-width 3))
          value-width (max 1 (- content-width value-indent))
          layout [header-line content-width label-width stacked]]
      # A record reads from its first row, the `#' field's: every row
      # after it follows it, so a window cut at its top never opens
      # mid-record, on a field that reads as the record before's.
      (var record-opened false)
      (defn record-lline [lead [value value-spans] &opt cells]
        (def follows record-opened)
        (set record-opened true)
        (def pad (max 0 (- value-indent (theme/text-display-width lead))))
        (def at (+ (length lead) pad))
        # Laid in columns as a grid is: the time stands on a row of
        # its own above, never cutting the first value row short.  The
        # value keeps its cell's links, bold and code as the grid does.
        (lline :text (string/trimr (string lead (if (empty? value) "" (string (string/repeat " " pad) value))) " ")
               :hang value-indent :grid true :follows follows :cells cells
               :spans (array/concat @[(mspan 0 1 :source "")]
                                    (if (pos? (length lead)) [(mspan 1 (length lead) :bold true)] [])
                                    (map |(shifted-span $ at) (or value-spans [])))))
      (defn record-llines [cells]
        (def out @[])
        (set record-opened false)
        (eachp [i lbl] labels
          (def label-rows (map |(string " " $) (text/wrap lbl (max 1 (if stacked (dec content-width) (- value-indent 3))))))
          # A word wider than the value column (a URL) breaks inside it,
          # after its last / . - or _ where it can.  A blank between two
          # words that each fill the column is a fragment of its own: it
          # is no row.
          (def values (filter |(not (empty? (first $)))
                              (table-cell-rows (get cells i ["" @[]]) value-width)))
          (def cell-text (get-in cells [i 0] ""))
          (defn value-piece [k byte] (cell-piece value-indent value-width byte (get values k) cell-text))
          (if stacked
            (do (each l label-rows (array/push out (record-lline l ["" @[]])))
              (eachp [k v] values
                (array/push out (record-lline "" v (when (next values 0) [(pos? k) [(value-piece k value-indent)]])))))
            (let [tall (max (length label-rows) (length values))]
              (var read 0)
              (for k 0 tall
                (def lead (get label-rows k ""))
                (def word (string/triml lead))
                (def at (or (and (not (empty? word)) (string/find word lbl read)) read))
                (set read (+ at (length word)))
                (array/push out (record-lline lead (get values k ["" @[]])
                                              (when (> tall 1)
                                                [(pos? k) [(cell-piece 0 (- value-indent 2) (min 1 (length lead)) [word nil at] lbl)
                                                           (value-piece k (+ (length lead) (- value-indent (theme/text-display-width lead))))]])))))))
        out)
      (def out @[])
      (each lines (laid layout record-llines)
        (unless (empty? out) (array/push out (lline :tone :markdown-line :rule true :follows true)))
        (array/concat out lines))
      out)
    (let [alignments (table-alignments separator-line)
          wraps (or (not (deep= widths natural)) (> (length values) (length rows)))
          out @[]]
      (def columns (map |{:align $} alignments))
      # TEXTS, the cells' whole texts where the row wraps: TAIL under its
      # first line (plain-facts :cells).
      (defn grid-lline [cells texts tail & style]
        # The row as ui/table lays it, its segments back into the line's
        # text and spans.
        (def out @"")
        (def spans @[])
        (def pieces @[])
        (var column 0)
        (each s (table/row-segs (map (fn [[t sp at]] [@{:text t :spans sp :piece [t sp at]}]) cells) widths columns
                                :sep @{:text " │ " :tone :markdown-line})
          (when-let [piece (and texts (s :piece)) i (length pieces)]
            (array/push pieces (cell-piece column (widths i) (length out) piece (texts i)))
            (+= column (widths i) 3))
          (when (s :tone) (array/push spans (mspan (length out) (+ (length out) (length (s :text))) :tone (s :tone))))
          (each sp (or (s :spans) []) (array/push spans (shifted-span sp (length out))))
          (buffer/push out (s :text)))
        # The last column's padding is no text of the table's.
        (array/push spans (mspan (length (string/trimr out " ")) (length out) :source ""))
        (lline :text (string out) :spans spans :grid true :cells (when texts [tail pieces]) ;style))
      # A table row as its llines: each cell wrapped in its column, the row
      # as tall as its tallest cell.  A body row's first is HEADED: it
      # reads under the header.
      (defn grid-llines [cells headed & style]
        (def wrapped (seq [[i w] :pairs widths] (table-cell-rows (get cells i ["" @[]]) w)))
        (def tall (max 1 ;(map length wrapped)))
        (def texts (when (> tall 1) (seq [i :range [0 (length widths)]] (get-in cells [i 0] ""))))
        (seq [k :range [0 tall]]
          (grid-lline (map |(get $ k ["" @[]]) wrapped) texts (pos? k) :follows (pos? k) :headed (and headed (zero? k)) ;style)))
      (each head (grid-llines header false :tone :heading :bold true)
        (put head :ground [:heading-band 3 (+ 3 (theme/text-display-width (head :text))) nil])
        (array/push out head))
      # Rows that wrap are told apart by a rule between them, and from
      # the header by one under it: without colour the header's band has
      # no fill, and only the rule keeps it from reading as the first
      # row's top.
      (each lines (laid [header-line separator-line content-width ;widths] |(grid-llines $ true))
        (when wraps (array/push out (lline :tone :markdown-line :rule true :follows true)))
        (array/concat out lines))
      out)))

# ------------------------------------------------------------------- the parse

(defn lead-spans
  "SPANS with the strong run paragraph LINE opens on made its lead, and the
  width of the lead's band (nil when none, or when the run goes on past
  LINE): two columns past its words, as a heading's, but never onto what
  follows them on the line."
  [line spans]
  (if (and (prefix-at? line 0 "**") (not (prefix-at? line 0 "***"))
           (some |(and ($ :hidden) (pos? ($ :start)) (prefix-at? line ($ :start) "**")) spans))
    (do (var width 0) (var at 0)
      (each s spans
        (when (and (= (s :start) at) (or (s :hidden) (= (s :tone) :inline-strong)) (>= width 0))
          (unless (s :hidden)
            (put s :tone :heading) (put s :ground nil)
            (+= width (theme/text-display-width (string/slice line (s :start) (s :end)))))
          (set at (s :end))))
      [spans (and (pos? width) (+ width (cond (>= at (length line)) 2 (= 32 (in line at)) 1 0)))])
    [spans nil]))

(defn- one-column-table?
  "Whether LINE over SEPARATOR heads a table of one column: only between
  outer pipes, so prose with a lone | in it is none."
  [line separator]
  (all |(let [t (string/trim $ " ")] (and (> (length t) 2) (string/has-prefix? "|" t) (string/has-suffix? "|" t)))
       [line separator]))

(defn- led-table-lline
  "L, a line of a table laid out in ROOM columns, after LEAD: the bars of
  the quote and the indent of the list item it stands in.  QUOTED, its text
  is as quiet as the quote's."
  [l lead quoted room]
  (def wide (theme/text-display-width lead))
  # A rule's line is drawn from the margin: past a lead it is a row of text.
  (def words (if (l :rule) (string/repeat "─" (or room min-table-key-value-width)) (l :text)))
  (merge-into l {:text (string lead words) :rule false
                 :tone (if (and quoted (= :foreground (l :tone))) :muted (l :tone))
                 :spans @[;(bar-spans lead) ;(map |(shifted-span $ (length lead)) (l :spans))]
                 :cells (when-let [[tail pieces] (l :cells)]
                          [tail (map (fn [[from to byte & more]] [(+ from wide) (+ to wide) (+ byte (length lead)) ;more]) pieces)])
                 :hang (+ wide (l :hang)) :hang-mark (seg :text lead :tone :markdown-bar)
                 :ground (when-let [[tone from to edge] (l :ground)] [tone (+ from wide) (+ to wide) edge])}))

(defn markdown-llines
  "TEXT's logical lines as the transcript draws an assistant or reasoning
  body.  SHADOW draws it under a shadow (a thought); WIDTH lets a table fall
  back to records; ARRIVING holds back a table's unsettled rows.  SETTLED, a
  table, is given the last place no later text can change what stands above
  and what follows reads the same on its own: :lines the lines of TEXT and
  :llines the logical lines above it.  MEMO, markdown-table-llines'."
  [text &named shadow width arriving settled memo]
  (var fence nil)
  # What the open fence's lines leave open for the next (tokenize-line).
  (var fence-open nil)
  # The quote depth the open fence stands in: its lines lose that many
  # `>' marks, and its slab stands after that many quote bars.
  (var fence-depth 0)
  # The content columns of the list items lines stand in, the innermost
  # last: a line indented to one is that item's (a fence there its code),
  # and closes those further in.  A quote has its own items; one that
  # stands in an item keeps the columns around it, OUTER-COLS.
  (var item-cols [])
  (var item-depth 0)
  (var outer-cols [])
  (var slab-ended false)
  (def lines (if (and (bytes? text) (pos? (length text))) (string/split "\n" text) @[]))
  (def line-count (if arriving (settled-line-count lines) (length lines)))
  (var index 0)
  (def result @[])
  (def content-width (and width (max 1 (- width ((theme/body-gutter :prose) 2) theme/transcript-right-padding))))
  (defn emit [& args] (array/push result (lline ;args)))
  # What stands before a line's words takes at most half the row.
  (def half (math/floor (/ (or content-width math/int32-max) 2)))
  # An item's column as blanks, beside the TAKEN columns.
  (defn indent-to [col &opt taken] (string/repeat " " (max 0 (min (or col 0) (- half (or taken 0))))))
  # The bars of a quote DEPTH deep, at the column of the item it stands in.
  (defn bars-of [depth]
    (def shown (min depth (max 1 (div half 2))))
    (if (zero? depth) "" (string (indent-to (last outer-cols) (* 2 shown)) (string/repeat "▌ " shown))))
  (defn lead-in [blanks taken]
    # [drawn spans] of the BLANKS a line opens on beside the TAKEN columns:
    # one at least, a copy taking them all.
    (def drawn (if (empty? blanks) "" (string " " (indent-to (dec (length blanks)) (inc taken)))))
    [drawn (if (= drawn blanks) [] [(mspan 0 (length drawn) :source blanks)])])
  (defn led [line lead taken]
    # [source head marks] of LINE, which opens on LEAD blanks: they are its
    # source's own unless they are cut.
    (def [head marks] (lead-in (string/slice line 0 lead) taken))
    (if (empty? marks) [line "" []] [(string/slice line lead) head marks]))
  (defn slab [& args]
    # In a quote the gutter's bar is the outer quote's: any inner ones and
    # the slab's own bar lead the text, and the slab's ground starts there.
    (def l (lline :role :code :gutter-tone :markdown-bar ;args))
    (def bars (bars-of fence-depth))
    (def wide (theme/text-display-width bars))
    # A wrapped code line goes on under its own first word, so its nesting
    # still reads (unless the indent would take over half the row), and
    # never breaks in or right after its indent: a row of blanks alone.
    (def lead (do (var i 0) (while (and (< i (length (l :text))) (= 32 (in (l :text) i))) (++ i)) i))
    (def own (if (<= lead (- (div (or content-width (* 2 theme/max-markdown-hang)) 2) wide)) lead 0))
    (when (pos? fence-depth)
      (put l :spans @[;(bar-spans bars) ;(map |(shifted-span $ (length bars)) (l :spans))])
      (put l :text (string bars (l :text))))
    (array/push result (merge-into l {:ground [:slab (+ 3 wide) :edge nil] :hang (+ 2 wide own)
                                      :glued (when (pos? (+ lead fence-depth))
                                               (tabseq [i :range [0 (+ (length bars) lead)] :when (= 32 (in (l :text) i))] i true))
                                      :hang-mark @[(seg :text (string bars "▌") :tone :markdown-bar) (seg :text "↦" :tone :muted)]})))
  (defn gap []
    (def l (last result))
    (when (and l (or (l :rule) (not= :prose (l :role)) (not (all theme/blank-byte? (l :text)))))
      (array/push result (lline :text ""))))
  # The open paragraph's lines, whose inline marks pair across them: each
  # {:line its lline, :head :marks what stands before its SOURCE and that
  # one's spans, :tabs the source's, :bars its quote's, :index the line after it, :plain}.
  (def paragraph @[])
  (defn blank-line? [i] (or (>= i line-count) (all theme/blank-byte? (lines i))))
  (defn settle []
    (def [text spans] (inline (string (string/join (map |($ :source) paragraph) "\n")
                                      (if (or (empty? paragraph) (blank-line? ((last paragraph) :index))) "" "\n"))))
    (var from 0)
    # The first of SPANS that ends in the line or after it.
    (var at 0)
    (defn draw [l head marks plain broken &opt tabs]
      # The next line of TEXT as L, HEAD and MARKS before it; where a <br>
      # broke it the rest goes on in an lline of its own, BROKEN's fields.
      (def to (or (string/find "\n" text from) (length text)))
      # A line's indent takes no style: a bold run's ground starts at its words.
      (def shown (string/slice text from to))
      (def words (- to (length (string/triml shown " "))))
      (while (and (< at (length spans)) (<= ((spans at) :end) from)) (++ at))
      (def below (do (var i at) (while (and (< i (length spans)) (< ((spans i) :start) to)) (++ i)) i))
      (def rest (when (and (= to (get-in spans [below :start])) (get-in spans [below :broken])) (merge l {:broken true})))
      (put l :text (string head shown))
      (put l :spans (array/concat @[;marks] (map |(shifted-span $ (+ (length head) (- words from))) (spans-within (array/slice spans at below) words to))
                                 (filter |(<= ($ :end) (length (l :text))) (or tabs []))))
      (when-let [_ (and plain (not shadow)) lead ((lead-spans (l :text) (l :spans)) 1)]
        (merge-into l {:role :heading :hang 2 :gutter-tone :subheading :ground [:heading-band 1 (+ 3 lead) 36]}))
      (set from (inc to))
      (when rest
        (array/insert result (inc (index-of l result)) rest)
        (draw rest ;broken plain broken)))
    (each {:line l :source source :head head :marks marks :tabs tabs :bars bars :plain plain} paragraph
      # What a <br> breaks off stands under the line's words, past its bars.
      (def under (+ (theme/text-display-width head) (- (theme/text-display-width bars)) (- (length source) (length (string/triml source " ")))))
      (draw l head marks plain
            [(string bars (string/repeat " " under)) (filter |(<= ($ :end) (length bars)) marks)]
            tabs))
    (array/clear paragraph))
  (defn settles [at]
    # The open paragraph is drawn first: a <br> in it adds llines.
    (settle)
    (when settled (put settled :lines at) (put settled :llines (length result))))
  (defn prose [source &named head marks bars starts plain fields]
    # Emit a line of prose: SOURCE after HEAD, in the open paragraph unless
    # it STARTS one.
    (default head "")
    (default bars "")
    (def before (last paragraph))
    (unless (and before (not starts) (= bars (before :bars)) (= index (inc (before :index)))) (settle))
    (def l (lline :text (string head source) ;(kvs (or fields {}))))
    (array/push result l)
    (array/push paragraph {:line l :source source :head head :marks (or marks []) :bars bars
                           :tabs (map |(shifted-span $ (length head)) (source-tabs (get lines (dec index) "") source)) :index index :plain plain}))
  (defn heading [source level]
    (def banded (and (< level 3) (not shadow)))
    (each [text spans] (broken-lines ;(inline source))
      (emit :text text :tone (if banded :heading :subheading) :bold (< level 4) :underline (= level 1)
            :role (if banded :heading :prose) :gutter-tone :subheading
            :hang (if banded 2 0) :hang-mark (when banded (seg :text "▌" :tone :subheading))
            :ground (and banded [(if (= level 1) :title-band :heading-band) 1 :text 36])
            :spans spans)))
  (defn list-item [line [end task] taken]
    # [source head marks fields] of LINE's list item, END and TASK its
    # list-marker-end, beside the TAKEN columns: its mark drawn, its hang.
    (def nested (do (var i 0) (while (and (< i (length line)) (= 32 (in line i))) (++ i)) i))
    (def source (string/slice line end))
    (def mark (string/slice line nested end))
    (def [indented cut] (lead-in (string/slice line 0 nested) (+ taken (if task 2 (length mark)))))
    (def indent (length indented))
    (def hang (min (+ indent (length mark)) theme/max-markdown-hang))
    (cond
      task
      (let [done (= task :done)
            head (string indented (if done "▣" "□") " ")]
        [source head [;cut (mspan indent (+ indent (length "▣")) :tone (if done :markdown-line :list-mark) :bold (not done))
                      (mspan indent (+ indent (length "▣")) :source (string/trim mark))]
         {:dim done :hang (min (theme/text-display-width head) theme/max-markdown-hang)}])
      (<= 48 (in mark 0) 57)
      [source (string indented mark)
       [;cut (mspan indent (+ indent (or (string/find " " mark) (length mark))) :tone :list-mark)]
       {:role [:ordinal 0] :hang hang}]
      (let [bullet (if (< nested 2) "•" "◦")]
        [source (string indented bullet (string/slice mark 1))
         [;cut (mspan indent (+ indent (length bullet)) :tone :list-mark)
          (mspan indent (+ indent (length bullet)) :source (string/slice mark 0 1))]
         {:hang hang}])))
  (while (< index line-count)
    (util/pause)
    # Tabs are widened to 4-column stops before a line's shape is read, as
    # its indent is counted in blanks (a quoted fence's, past its marks).
    (def whole (if (pos? fence-depth) (lines index) (text/expand-tabs (lines index) 4)))
    (++ index)
    # In an open item a quote may stand up to 3 columns past its words.
    (def quote-most (+ 3 (or (last (if (zero? item-depth) item-cols outer-cols)) 0)))
    # A quoted line's BODY stands after the quote's marks, and its lists
    # and fences are read there.  An open fence has the marks of its own
    # quote only: any other `>' is its code.
    (def depth (quote-depth whole quote-most))
    (def body (if (and (pos? depth) (or (not fence) (= depth fence-depth)))
                (unquoted whole quote-most)
                whole))
    (defn row-at [i]
      # The Ith line past its quote marks, nil for one of another quote.
      (when (< i line-count)
        (def line (text/expand-tabs (lines i) 4))
        (when (= depth (quote-depth line quote-most)) (unquoted line quote-most))))
    (defn table-row-at [i] (when-let [row (row-at i)] (when (string/find "|" row) row)))
    (when (and slab-ended (not (all theme/blank-byte? body))) (gap))
    (set slab-ended false)
    (defn lead-of [line] (do (var i 0) (while (and (< i (length line)) (= 32 (in line i))) (++ i)) i))
    (def line-lead (lead-of body))
    (unless (or fence (= depth item-depth))
      (when (zero? item-depth) (set outer-cols (filter |(<= $ (lead-of whole)) item-cols)))
      (set item-cols (if (zero? depth) outer-cols []))
      (set item-depth depth))
    # In an open item another may stand up to 3 columns past its words,
    # however deep they are.
    (def item (unless fence (list-marker-end body (max 8 (+ 3 (or (last item-cols) 0))))))
    (unless (or fence (all theme/blank-byte? body))
      (set item-cols
           (if-let [[end task] item]
             # A line may also stand under a task's box, or four blanks in
             # under a long number (`100. x'): it is the item's there too.
             (distinct [;(if (zero? line-lead) [] (filter |(< $ end) item-cols))
                        (min (if task (- end 4) end) (+ line-lead 4)) end])
             (filter |(<= $ line-lead) item-cols))))
    (def item-col (last item-cols))
    # Four columns past where the words stand, after a blank line, is code.
    (def code-col (+ 4 (or item-col 0)))
    (def code (and (not fence) (not item) (>= line-lead code-col) (not (all theme/blank-byte? body))
                   (or (= index 1) (all theme/blank-byte? (unquoted (lines (- index 2)) quote-most)))
                   (not (list-marker-end body line-lead))))
    # A fence after an item's mark (`1. ```bash') or indented to the open
    # item's column (`1. x' then `    ```bash') opens there: its marks may
    # stand up to 3 columns past that column.
    (defn item-fence []
      (when-let [f (and item-col (or item (>= line-lead item-col)) (fence-open-info (string/slice body item-col)))]
        [;f item-col]))
    # [marker-end level start] of a heading: the line's own, or after an
    # item's mark, or at the item's column, its # up to 3 blanks in.
    (def heading-mark
      (when (and (not fence) (string/find "#" body))
        (def from (if item (item 0) (or item-col 0)))
        (when-let [[start] (and (< from (length body)) (peg/match ~(* (between 0 3 " ") (> 0 "#") ($)) body from))
                   [end level] (heading-marker-end (string/slice body start))]
          [(+ start end) level from])))
    (defn marked-line [body]
      # A list item's line, a quote's, or an item's in a quote: its marks
      # and hang, a quote's bars before them.  A heading there has no band,
      # which would start at the margin, left of the marks.
      (def bars (bars-of depth))
      (def wide (theme/text-display-width bars))
      (def [end _ from] (or heading-mark []))
      (def [source head marks fields] (cond item (list-item body item wide)
                                              end [body ;(lead-in (string/slice body 0 from) wide) {}]
                                              [;(led body line-lead wide) {}]))
      (def fields (if end (merge {:hang (min (length head) theme/max-markdown-hang)} fields {:tone :subheading :bold true}) fields))
      (prose (if end (strip-closing-hashes (string/slice body end)) source) :head (string bars head) :bars bars
             :starts (or item end (all theme/blank-byte? body))
             :marks [;(if (pos? depth) (bar-spans bars) []) ;(map |(shifted-span $ (length bars)) marks)]
             :fields (if (zero? depth) fields
                       (merge {:tone :muted} fields
                              {:role :prose :hang (max wide (min (+ wide (get fields :hang 0)) theme/max-markdown-hang))
                               :hang-mark (seg :text bars :tone :markdown-bar)})))
      # The line under a heading is no part of its text.
      (when end (settle)))
    (defn closes? []
      (def col (get fence 4 0))
      (or (fence-close? body fence)
          (and (pos? col) (>= line-lead col) (fence-close? (string/slice body col) fence))))
    (def separator (when (and (not fence) (string/find "|" body)) (table-row-at index)))
    (if (and separator (table-separator? separator)
             (or (>= (length (table-row-cells body)) 2) (one-column-table? body separator)))
      (let [rows (do (def r @[]) (var i (inc index))
                   (while (when-let [row (table-row-at i)] (array/push r row)) (util/pause) (++ i)) r)
            # Under an item it stands at the item's column, as its words do.
            lead (string (bars-of depth) (if (and item-col (>= line-lead item-col)) (indent-to item-col (theme/text-display-width (bars-of depth))) ""))
            room (and content-width (max 1 (- content-width (theme/text-display-width lead))))
            table (markdown-table-llines body separator rows :content-width room :memo memo)]
        (+= index (inc (length rows)))
        (array/concat result (if (empty? lead) table (map |(led-table-lline (merge $) lead (pos? depth) room) table)))
        # Like a fence, a table ends its block: what follows it, a list or
        # a quote, stands a row apart rather than reading as its last row.
        (set slab-ended true))
      (cond
        # The quote a fence stands in ends: so does the fence, and the line
        # is read again outside it.
        (and fence (pos? fence-depth) (not= depth fence-depth))
        (do (slab :text "") (set fence nil) (set fence-depth 0) (set slab-ended true) (-- index))
        (and fence (not (closes?)))
        (let [[_ _ language indent col] fence
              # A list item's code stands at the item's column, as its words do.
              line (if (and col (>= line-lead col)) (string/slice body col) body)
              # Code is tab-indented as an editor shows it: 4-column stops.
              raw (if (pos? fence-depth) line (lines (dec index)))
              line (text/expand-tabs line 4)
              tabs (source-tabs raw line)
              lead (do (var i 0) (while (and (< i (length line)) (= 32 (in line i))) (++ i)) i)
              mark (string/slice line (min indent lead))]
          (if (index-of (string/ascii-lower language) ["diff" "patch"])
            (slab :text line :tone (cond (some |(string/has-prefix? $ mark) ["@@" "+++" "---"]) :muted
                                         (string/has-prefix? "+" mark) :diff-added
                                         (string/has-prefix? "-" mark) :diff-removed
                                         :foreground)
                  :spans tabs)
            (slab :text line :spans [;(token-spans (syntax/tokenize-line line language fence-open)) ;tabs])))
        fence (do (slab :text "") (set fence nil) (set fence-depth 0) (set slab-ended true))
        (set fence (or (fence-open-info body) (item-fence)))
        (let [[_ _ language indent] fence]
          (set fence-depth depth)
          (set fence-open @{})
          (if item (marked-line (string/slice body 0 item-col)) (gap))
          (slab :text (if (pos? (length language)) (string (string/repeat " " indent) language) "") :tone :muted))
        code
        # Up to the last line indented as far, the blank ones between with it.
        (do
          (gap)
          (set fence-depth depth)
          (slab :text "" :tone :muted)
          (var line body)
          (var blanks 0)
          (var i index)
          (while line
            (if (all theme/blank-byte? line) (++ blanks)
              (do (repeat blanks (slab :text ""))
                (let [code (string/slice line code-col)]
                  (slab :text code :spans [;(token-spans (syntax/tokenize-line code "")) ;(source-tabs (lines (dec i)) code)]))
                (set blanks 0)
                (set index i)))
            (set line (row-at i))
            (unless (or (nil? line) (all theme/blank-byte? line) (>= (lead-of line) code-col)) (set line nil))
            (++ i))
          (slab :text "")
          (set fence-depth 0)
          (set slab-ended true))
        (thematic-break? whole) (emit :text whole :tone :markdown-line :rule true)
        (and heading-mark (zero? depth) (nil? item-col))
        (let [[marker-end level] heading-mark]
          (heading (strip-closing-hashes (string/slice whole marker-end)) level))
        (or item (pos? depth) heading-mark)
        (do
          # A bullet at the margin, its line whole (a | still to come could
          # make it a row of the table above).
          (when (and item (zero? depth) (< index line-count) (index-of (in body 0) [42 43 45])) (settles (dec index)))
          (marked-line body))
        (all theme/blank-byte? whole)
        (do (emit :text whole)
          # What starts at the margin after a blank line is no part of what
          # stands above it.
          (when (and (< index line-count) (peg/match ~(if-not :s 1) (lines index))) (settles index)))
        # A line of its own over a row of = is a title.
        (and (nil? item-col) (< index line-count) (peg/match ~(* (between 0 3 " ") (some "=") (any " ") -1) (lines index))
             (not= index (inc (get (last paragraph) :index -1))))
        (do (heading (string/trim whole " ") 1) (++ index))
        # A paragraph of an open list item wraps under its own start.
        (let [[source head marks] (led whole line-lead 0)]
          (prose source :head head :marks marks :plain true
                 :fields {:hang (if (and item-col (>= line-lead item-col)) (min line-lead half theme/max-markdown-hang) 0)})))))
  (settle)
  (each l result
    (when (some |(dictionary? ($ :tone)) (l :spans))
      (def [t s] (compact-inline-text (l :text) (l :spans)))
      (put l :text t) (put l :spans s)))
  (when shadow
    (each l result
      (put l :shadow true)
      (each s (l :spans)
        (when (= (s :tone) :inline-strong) (put s :tone :thought-strong) (put s :ground nil)))))
  # A list's numbers stand right-aligned on their widest.
  (var run @[])
  (each l [;result nil]
    (if (and l (indexed? (l :role)) (= :ordinal ((l :role) 0)))
      (let [t (l :text)
            indent (do (var i 0) (while (and (< i (length t)) (= 32 (in t i))) (++ i)) i)]
        # What a <br> broke off a numbered line stands as that line does.
        (array/push run (if (l :broken) [l ;(slice (last run) 1)]
                          [l indent (- (or (string/find " " t indent) (length t)) indent)])))
      (do (each [numbered indent w] run
            (put numbered :role [:ordinal (- (max ;(map |(if (= ($ 1) indent) ($ 2) 0) run)) w)]))
        (set run @[]))))
  result)
