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
(import ../../util)
(import ../../paths)
(import ../../ui/table)
(import ../../ui/text)

(defn mspan
  "A styled span over [START END) of a logical line."
  [start end & kvs]
  (def t @{:start start :end end})
  (each [k v] (partition 2 kvs) (when (not (nil? v)) (put t k v)))
  t)

(defn shifted-span "A copy of SPAN moved OFFSET bytes along its line." [span offset]
  (merge span {:start (+ offset (span :start)) :end (+ offset (span :end))}))

(defn lline
  "One logical line ready for layout: text, base style, spans, gutter role,
  hang (and its mark), ground, aside, fill, shadow, rule, grid, image,
  follows, headed (layout's plain-facts)."
  [& kvs]
  (def t @{:text "" :tone :foreground :spans @[] :role :prose :hang 0})
  (each [k v] (partition 2 kvs) (unless (nil? v) (put t k v)))
  t)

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

(defn percent-encode
  "TEXT's octets as a URI path: unreserved bytes and / : @ as themselves."
  [text]
  (def out @"")
  (each b text
    (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (index-of b [45 46 95 126 47 58 64]))
      (buffer/push-byte out b)
      (buffer/push out (string/format "%%%02X" b))))
  (string out))

(defn percent-decode "TEXT with its %XX escapes decoded." [text]
  (peg/replace-all ~(* "%" (<- (2 :h))) (fn [_ h] (string/from-bytes (scan-number h 16))) text))

(defn file-uri
  "PATH as a file: URI, PLACE riding as the fragment."
  [path &opt place]
  (when-let [abs (absolute-path path)]
    (def slashed (string/replace-all "\\" "/" abs))
    (string "file://" (percent-encode (if (string/has-prefix? "/" slashed) slashed (string "/" slashed)))
            (if (and place (pos? (length place))) (string "#" (percent-encode place)) ""))))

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

(defn openable-target? "Whether a click on URI opens a page or a file." [uri]
  (or (web-url? uri) (and (bytes? uri) (string/has-prefix? "file://" uri))))

(defn- alpha? [b] (and b (or (<= 65 b 90) (<= 97 b 122))))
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
  address in its brackets (END past the >); nil at any other <."
  [text pos]
  (when-let [m (peg/match ~{:main (* "<" (<- (+ :url (* :mailto :mail) :mail)) ">" ($))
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
  "[marker-byte run-length language indent] when LINE opens a fence."
  [line]
  (when-let [m (peg/match ~(* (<- (between 0 3 " ")) (<- (+ (between 3 1000 "`") (between 3 1000 "~"))) (<- (any 1))) line)]
    (def [spaces run info] m)
    (def info (string/trim info))
    (def info (if-let [x (peg/match ~(* (+ (* "{" (any (if-not "." 1)) ".") ".") (<- (any 1))) info)] (x 0) info))
    (def lang ((peg/match ~(<- (any (if-not (set " \t\r\n\f,}[]") 1))) info) 0))
    [(in run 0) (length run) lang (length spaces)]))

(defn fence-close? "Same marker, a run at least as long, blank rest." [line fence]
  (when-let [m (peg/match ~(* (between 0 3 " ") (<- (+ (some "`") (some "~"))) (any " ") -1) line)]
    (and (= (in (m 0) 0) (fence 0)) (>= (length (m 0)) (fence 1)))))

(defn heading-marker-end "[marker-end level] for an ATX heading, else nil." [line]
  (when-let [m (peg/match ~(* (<- (between 1 6 "#")) (+ " " -1) ($)) line)]
    [(m 1) (length (m 0))]))

(defn list-marker-end
  "[end task] of a list-marker prefix (task :done / :open / nil), else nil."
  [line]
  # A number with nothing after it yet (`60.' while its item streams in)
  # is an item already, so it does not draw as prose and then jump.
  (when-let [m (peg/match ~(* (between 0 8 " ")
                             (+ (* (set "-*+") " ")
                                (* (between 1 9 :d) (set ".)") (+ " " (> 0 (* (any " ") -1)))))
                             (? (* "[" (<- (set " xX")) "] ")) ($)) line)]
    (if (= 2 (length m))
      [(m 1) (if (= (m 0) " ") :open :done)]
      [(m 0) nil])))

(defn blockquote-prefix-end "End of a blockquote prefix, else nil." [line]
  (when-let [m (peg/match ~(* (between 0 3 " ") (some (* ">" (? " "))) ($)) line)] (m 0)))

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
                   (peg/match ~(* (thru (* "." (+ "lisp" "asd" "py" "jsonc" "json" "md" "js" "ts" "sh" "txt" "toml" "yaml" "yml" "rs" "go" "zig" "c" "h" "html" "css" "janet") -1))) body)))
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

(defn- escape? [text at end]
  (and (< (inc at) end) (= (in text at) 92)
       (string/check-set "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~" (string/from-bytes (in text (inc at))))))

(defn- code-span-close
  "Where the backtick closing a code span opened at POS sits, or nil when
  no span opens there."
  [text pos]
  (when (= (in text pos) 96)
    (when-let [close (string/find "`" text (inc pos))]
      (when (> close (inc pos)) close))))

(defn- marker-close
  "Where MARKER next stands in TEXT from FROM, outside code spans and
  backslash escapes, or nil: a code span binds tighter than emphasis."
  [marker text from]
  (def len (length text))
  (var i from) (var found nil)
  (while (and (< i len) (nil? found))
    (if-let [close (code-span-close text i)]
      (set i (inc close))
      (cond (escape? text i len) (+= i 2)
            (prefix-at? text i marker) (set found i)
            (++ i))))
  found)

(defn- color-open
  "[end rgb] of a strict <span style=\"color:#rrggbb\"> opener at POS."
  [text pos]
  (when-let [m (peg/match ~(* "<span style=\"color:" (any " ") "#" (<- (6 :h)) "\">" ($)) text pos)]
    [(m 1) (tuple ;(map |(scan-number (string/slice (m 0) $ (+ $ 2)) 16) [0 2 4]))]))

(defn- color-run
  "[body-start body-end end rgb] of a complete single-line color region."
  [text pos]
  (when-let [[body-start rgb] (color-open text pos)]
    (var depth 1) (var i body-start) (var result nil) (var dead false)
    (while (and (< i (length text)) (nil? result) (not dead))
      (cond (= (in text i) 92) (+= i 2)
            (code-span-close text i) (set i (inc (code-span-close text i)))
            (prefix-at? text i "</span>")
            (do (-- depth) (if (zero? depth) (set result [body-start i (+ i 7) rgb]) (+= i 7)))
            (color-open text i)
            (do (++ depth) (if (> depth 16) (set dead true) (set i ((color-open text i) 0))))
            (++ i)))
    result))

(defn inline-spans
  "Inline markdown spans from START: `code`, **strong**, *em*, _em_,
  ***both***, ~~strike~~, escapes, [text](url) and <url> links, bare URLs,
  paths, and strict <span style=\"color:#RRGGBB\"> regions."
  [text start &opt color-depth]
  (default color-depth 0)
  (def spans @[])
  (var pos start)
  (def len (length text))
  (defn apply-style [s style]
    (each [k v] (partition 2 style) (when (and (not (nil? v)) (or (= k :link) (nil? (s k)))) (put s k v))) s)
  (defn lay [inner base end style adopt]
    (var at 0)
    (each span inner
      (when (< at (span :start)) (array/push spans (mspan (+ base at) (+ base (span :start)) ;style)))
      (def moved (shifted-span span base))
      (unless (moved :hidden) (adopt moved))
      (array/push spans moved)
      (set at (span :end)))
    (when (< (+ base at) end) (array/push spans (mspan (+ base at) end ;style))))
  (defn paired [open-len close-pos close-len & style]
    (array/push spans (mspan pos (+ pos open-len) :hidden true))
    (var piece (+ pos open-len))
    (if (< color-depth 16)
      (lay (inline-spans (string/slice text piece close-pos) 0 (inc color-depth)) piece close-pos style
           |(apply-style $ style))
      (do
        (var at piece)
        (while (< at close-pos)
          (if (escape? text at close-pos)
            (do (when (< piece at) (array/push spans (mspan piece at ;style)))
              (array/push spans (mspan at (inc at) :hidden true))
              (set piece (+ at 2))
              (+= at 2))
            (++ at)))
        (when (< piece close-pos) (array/push spans (mspan piece close-pos ;style)))))
    (array/push spans (mspan close-pos (+ close-pos close-len) :hidden true))
    (set pos (+ close-pos close-len)))
  (defn fenced [marker & style]
    (def at (marker-close marker text (+ pos (length marker))))
    (if (and at (> at (+ pos (length marker))))
      (paired (length marker) at (length marker) ;style)
      (++ pos)))
  (while (< pos len)
    (def ch (in text pos))
    (def crun (and (< color-depth 16) (= ch 60) (color-run text pos)))
    (cond
      (escape? text pos len) (do (array/push spans (mspan pos (inc pos) :hidden true)) (+= pos 2))
      crun
      (let [[bs be end rgb] crun
            tone (theme/vstyle :fg rgb)]
        (array/push spans (mspan pos bs :hidden true :tone tone))
        (lay (inline-spans (string/slice text bs be) 0 (inc color-depth)) bs be [:tone tone]
             |(unless (dictionary? ($ :tone)) (put $ :tone tone)))
        (array/push spans (mspan be end :hidden true))
        (set pos end))
      (and (= ch 60) (autolink text pos))
      (let [[end destination] (autolink text pos)]
        (array/push spans (mspan pos (inc pos) :hidden true))
        (array/push spans (mspan (inc pos) (dec end) :tone :link :underline true :link (markdown-target-uri destination)))
        (array/push spans (mspan (dec end) end :hidden true))
        (set pos end))
      (= ch 96)
      (let [close (code-span-close text pos)]
        (if close
          (do (array/push spans (mspan pos (inc pos) :hidden true))
            (array/concat spans (code-spans text (inc pos) close))
            (array/push spans (mspan close (inc close) :hidden true))
            (set pos (inc close)))
          (++ pos)))
      (and (prefix-at? text pos "***") (marker-close "***" text (+ pos 3)))
      (fenced "***" :tone :inline-strong :bold true :italic true :ground :chip)
      (prefix-at? text pos "**") (fenced "**" :tone :inline-strong :bold true :ground :chip)
      (= ch 42) (fenced "*" :italic true)
      (prefix-at? text pos "~~") (fenced "~~" :strike true)
      (and (= ch 95) (or (= pos start) (not (alnum? (in text (dec pos))))))
      (let [close (marker-close "_" text (inc pos))]
        (if (and close (> close (inc pos)) (or (= (inc close) len) (not (alnum? (in text (inc close))))))
          (paired 1 close 1 :italic true)
          (++ pos)))
      (= ch 91)
      (if-let [m (peg/match ~(* "[" (some (if-not "]" 1)) "]" "(" ($) (any (if-not ")" 1)) ")" ($)) text pos)]
        (let [[url-start end] m
              close (- url-start 2)]
          (when (and (> pos start) (= 33 (in text (dec pos))))
            (array/push spans (mspan (dec pos) pos :hidden true)))
          (paired 1 close (- end close) :tone :link :underline true
                  :link (markdown-target-uri (string/slice text url-start (dec end)))))
        (++ pos))
      (let [end (and (or (= ch 104) (= ch 72)) (bare-url-end text pos start))
            path-end (and (not end) (string/check-set "/~." (string/from-bytes ch)) (bare-path-end text pos start))]
        (cond end (do (array/push spans (mspan pos end :tone :link :underline true :link (string/slice text pos end)))
                    (set pos end))
              path-end (do (when-let [uri (path-target-uri (string/slice text pos path-end))]
                             (array/push spans (mspan pos path-end :link uri)))
                         (set pos path-end))
              (++ pos)))))
  spans)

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
  (def tokens (peg/match ~(any (+ (<- (* "\\" 1)) (<- (* "`" (any (if-not "`" 1)) "`")) (<- (some (if-not (set "\\`|") 1))) (<- 1))) text))
  (def cells @[@[]])
  (var closed false)
  (each tok tokens
    (if (set closed (= tok "|")) (array/push cells @[]) (array/push (last cells) tok)))
  (when closed (array/pop cells))
  (when (and (pos? (length text)) (= (in text 0) 124)) (array/remove cells 0))
  (if (empty? cells) @[""]
    (map |(string/trim (string/replace-all "\\|" "|" (string/join $ "")) " ") cells)))

(defn table-cell "CELL as [text spans], hidden markers removed." [cell]
  (compact-inline-text cell (inline-spans cell 0)))

(def min-table-key-value-width 8)

(def min-table-record-value-width
  "Narrowest value column a record keeps beside its labels: under it most
  words of a value would break mid-word, so each label stands above its
  value instead." 14)

(def min-table-grid-column-width
  "Narrowest a column of long cells wraps them in before the table becomes
  records: a cell that fits two rows of fewer columns may wrap that
  narrow." 12)

(defn- two-row-width
  "Fewest columns, from CELL's longest word up to CAP, that CELL wraps in
  at most two rows."
  [cell cap]
  (var w (text/longest-word-width cell))
  (while (and (< w cap) (> (length (text/break-fragments cell w w :soft true)) 2)) (++ w))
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
  [all-rows columns &opt content-width]
  (def word-cap (if content-width (max min-table-grid-column-width (math/floor (/ content-width 3))) math/inf))
  (seq [i :range [0 columns]]
    (def cells (map |(get $ i "") all-rows))
    (max 0 ;(map |(max (two-row-width $ min-table-grid-column-width)
                       (min word-cap (text/longest-word-width $)))
                 cells))))

(defn table-column-widths
  "Each column's width over ALL-ROWS, the widest of its cells (ui/table's
  fitted columns): COLUMNS of them, as many as the longest row by default.
  ROOM, the columns the cells have, is shared when they do not all fit:
  each column keeps its floor (FLOORS) and they split the rest in
  proportion to how much more each would take."
  [all-rows &opt columns room floors]
  (def n (or columns (max 0 ;(map length all-rows))))
  (table/widths (seq [i :range [0 n]] {:min (get floors i 0)}) all-rows (or room math/inf)
                :gap 0 :fair true))

(defn table-separator? "Whether LINE is a table's separator row." [line]
  (and (string/find "|" line) (string/find "-" line)
       (truthy? (peg/match ~(* (any " ") (set "|:-") (some (set "|:- ")) -1) line))
       (let [t (string/trim line " ")] (and (>= (length t) 3) (string/check-set "|:- " t)))))

(defn settled-line-count
  "How many of a still-arriving message's LINES are drawn yet."
  [lines]
  (def n (length lines))
  (defn pipe? [l] (truthy? (peg/match ~(* (between 0 3 " ") "|") l)))
  (var run n)
  (while (and (pos? run) (pipe? (lines (dec run)))) (-- run))
  (def separator (find-index table-separator? (array/slice lines (max 0 (dec run)))))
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
  "CELL ([text spans]) wrapped at WIDTH: one [text spans] per row, trimmed
  at both ends, a word wider than the column broken inside it."
  [[text spans] width]
  (seq [[a0 b] :in (text/break-fragments text width width :soft true)
        :let [raw (string/slice text a0 b)
              a (+ a0 (- (length raw) (length (string/triml raw " "))))
              t (string/trim raw " ") e (+ a (length t))]]
    [t (seq [sp :in spans :when (and (< (sp :start) e) (> (sp :end) a))]
         (merge sp {:start (- (max a (sp :start)) a) :end (- (min e (sp :end)) a)}))]))

(defn markdown-table-llines
  "An aligned table behind │ separators, the header bold on a band, its
  cells wrapped in their columns when the widest do not fit CONTENT-WIDTH; a
  table whose columns cannot all keep their floors (table-column-floors)
  becomes one key/value record per row."
  [header-line separator-line row-lines &named content-width]
  (def header (map table-cell (table-row-cells header-line)))
  (def rows (map |(map table-cell (table-row-cells $)) row-lines))
  (def grid (map |(map first $) [header ;rows]))
  (def natural (table-column-widths grid (length header)))
  # The room the cells have: the width less a ` │ ' between each two
  # columns, as the row draws them -- the rule between rows spans it all.
  (def room (and content-width (- content-width (* 3 (max 0 (dec (length natural)))))))
  # A table whose columns cannot all keep their floors becomes records.
  # A floor's long word (a URL) is held to a third of the width, so such a
  # word wraps in its column rather than squeezing the prose beside it to
  # min-table-grid-column-width, or turning the table into records.
  (def floors (table-column-floors grid (length header) content-width))
  (def widths (if room (table-column-widths grid (length header) room floors) natural))
  (if (and room (> (sum floors) room))
    # The labels' column is held to a third of the width, yet never under
    # the longest word of a label: a longer label wraps in it at its
    # words, bold on each of its rows, and the values keep the rest.
    # Where the longest label and the longest value fit side by side,
    # the labels keep their whole width: no label wraps for nothing.
    # Where that would leave the values under min-table-record-value-width
    # and under the longest value (a narrow window), each label stands on a row of its own and its
    # value under it, two columns in: neither a label nor a value's words
    # are split into a column too narrow for them.
    (let [longest-word (max 0 ;(map text/longest-word-width (grid 0)))
          longest-label (max 0 ;(map theme/text-display-width (grid 0)))
          longest-value (max 0 ;(map theme/text-display-width (mapcat identity (array/slice grid 1))))
          label-width (if (<= (+ longest-label 3 longest-value) content-width)
                        longest-label
                        (min longest-label
                             (max min-table-key-value-width longest-word (math/floor (/ content-width 3)))))
          stacked (> (+ label-width 3) (- content-width (min longest-value min-table-record-value-width)))
          value-indent (if stacked 3 (+ label-width 3))
          value-width (max 1 (- content-width value-indent))
          out @[]]
      # A record reads from its first row, the `#' field's: every row
      # after it follows it, so a window cut at its top never opens
      # mid-record, on a field that reads as the record before's.
      (var record-opened false)
      (defn record-lline [lead [value value-spans]]
        (def follows record-opened)
        (set record-opened true)
        (def pad (max 0 (- value-indent (theme/text-display-width lead))))
        (def at (+ (length lead) pad))
        # Laid in columns as a grid is: the time stands on a row of
        # its own above, never cutting the first value row short.  The
        # value keeps its cell's links, bold and code as the grid does.
        (lline :text (string/trimr (string lead (if (empty? value) "" (string (string/repeat " " pad) value))) " ")
               :hang value-indent :grid true :follows follows
               :spans (array/concat (if (pos? (length lead)) @[(mspan 1 (length lead) :bold true)] @[])
                                    (map |(shifted-span $ at) (or value-spans [])))))
      (eachp [ri cells] rows
        (unless (zero? ri) (array/push out (lline :tone :markdown-line :rule true :follows true)))
        (set record-opened false)
        (eachp [i lbl] (grid 0)
          (def labels (map |(string " " $) (text/wrap lbl (max 1 (if stacked (dec content-width) (- value-indent 3))))))
          # A word wider than the value column (a URL) breaks inside it,
          # after its last / . - or _ where it can.  A blank between two
          # words that each fill the column is a fragment of its own: it
          # is no row.
          (def values (filter |(not (empty? (first $)))
                              (table-cell-rows (get cells i ["" @[]]) value-width)))
          (if stacked
            (do (each l labels (array/push out (record-lline l ["" @[]])))
              (each v values (array/push out (record-lline "" v))))
            (for k 0 (max (length labels) (length values))
              (array/push out (record-lline (get labels k "") (get values k ["" @[]])))))))
      out)
    (let [alignments (table-alignments separator-line)
          wraps (not (deep= widths natural))
          out @[]]
      (def columns (map |{:align $} alignments))
      (defn grid-lline [cells & style]
        # The row as ui/table lays it, its segments back into the line's
        # text and spans.
        (def out @"")
        (def spans @[])
        (each s (table/row-segs (map (fn [[t sp]] [@{:text t :spans sp}]) cells) widths columns
                                :sep @{:text " │ " :tone :markdown-line})
          (when (s :tone) (array/push spans (mspan (length out) (+ (length out) (length (s :text))) :tone (s :tone))))
          (each sp (or (s :spans) []) (array/push spans (shifted-span sp (length out))))
          (buffer/push out (s :text)))
        (lline :text (string out) :spans spans :grid true ;style))
      # A table row as its llines: each cell wrapped in its column, the row
      # as tall as its tallest cell.  A body row's first is HEADED: it
      # reads under the header.
      (defn grid-llines [cells headed & style]
        (def wrapped (seq [[i w] :pairs widths] (table-cell-rows (get cells i ["" @[]]) w)))
        (seq [k :range [0 (max 1 ;(map length wrapped))]]
          (grid-lline (map |(get $ k ["" @[]]) wrapped) :follows (pos? k) :headed (and headed (zero? k)) ;style)))
      (each head (grid-llines header false :tone :heading :bold true)
        (put head :ground [:heading-band 3 (+ 3 (theme/text-display-width (head :text))) nil])
        (array/push out head))
      # Rows that wrap are told apart by a rule between them, and from
      # the header by one under it: without colour the header's band has
      # no fill, and only the rule keeps it from reading as the first
      # row's top.
      (eachp [ri cells] rows
        (when wraps (array/push out (lline :tone :markdown-line :rule true :follows true)))
        (array/concat out (grid-llines cells true)))
      out)))

# ------------------------------------------------------------------- the parse

(defn lead-spans
  "SPANS with the strong run paragraph LINE opens on made its lead, and the
  lead's width (nil when none)."
  [line spans]
  (if (and (prefix-at? line 0 "**") (not (prefix-at? line 0 "***")))
    (do (var width 0) (var at 0)
      (each s spans
        (when (and (= (s :start) at) (or (s :hidden) (= (s :tone) :inline-strong)) (>= width 0))
          (unless (s :hidden)
            (put s :tone :heading) (put s :ground nil)
            (+= width (theme/text-display-width (string/slice line (s :start) (s :end)))))
          (set at (s :end))))
      [spans (and (pos? width) width)])
    [spans nil]))

(defn markdown-llines
  "TEXT's logical lines as the transcript draws an assistant or reasoning
  body.  SHADOW draws it under a shadow (a thought); WIDTH lets a table fall
  back to records; ARRIVING holds back a table's unsettled rows."
  [text &named shadow width arriving]
  (var fence nil)
  # The quote depth the open fence stands in: its lines lose that many
  # `>' marks, and its slab stands after that many quote bars.
  (var fence-depth 0)
  # The content column of the list item lines stand in, nil out of one: a
  # line indented to it is the item's (a fence there its code), until a
  # line indented less that is no item of its own.
  (var item-col nil)
  (var slab-ended false)
  (def lines (if (and (bytes? text) (pos? (length text))) (string/split "\n" text) @[]))
  (def line-count (if arriving (settled-line-count lines) (length lines)))
  (var index 0)
  (def result @[])
  (def content-width (and width (max 1 (- width ((theme/body-gutter :prose) 2) theme/transcript-right-padding))))
  (defn emit [& args] (array/push result (lline ;args)))
  (defn slab [& args]
    # In a quote the gutter's bar is the outer quote's: any inner ones and
    # the slab's own bar lead the text, and the slab's ground starts there.
    (def l (lline :role :code :gutter-tone :markdown-bar ;args))
    (def bars (string/repeat "▌ " fence-depth))
    # A wrapped code line goes on under its own first word, so its nesting
    # still reads (unless the indent would take over half the row), and
    # never breaks in or right after its indent: a row of blanks alone.
    (def lead (do (var i 0) (while (and (< i (length (l :text))) (= 32 (in (l :text) i))) (++ i)) i))
    (def own (if (<= lead (math/floor (/ (or content-width (* 2 theme/max-markdown-hang)) 2))) lead 0))
    (when (pos? fence-depth)
      (put l :spans @[(mspan 0 (length bars) :tone :markdown-bar) ;(map |(shifted-span $ (length bars)) (l :spans))])
      (put l :text (string bars (l :text))))
    (array/push result (merge-into l {:ground [:slab (+ 3 (* 2 fence-depth)) :edge nil] :hang (+ 2 (* 2 fence-depth) own)
                                      :glued (when (pos? (+ lead fence-depth))
                                               (tabseq [i :range [0 (+ (length bars) lead)] :when (= 32 (in (l :text) i))] i true))
                                      :hang-mark @[(seg :text (string bars "▌") :tone :markdown-bar) (seg :text "↦" :tone :muted)]})))
  (defn gap []
    (def l (last result))
    (when (and l (or (l :rule) (not= :prose (l :role)) (not (all theme/blank-byte? (l :text)))))
      (array/push result (lline :text ""))))
  (defn prose [t start]
    (def spans (inline-spans t start))
    (def at (dec (length t)))
    (if (and (>= at start) (< index line-count)
             (not (all theme/blank-byte? (lines index)))
             (do (var bs 0) (var i at) (while (and (>= i 0) (= 92 (in t i))) (++ bs) (-- i)) (odd? bs))
             (not (some |(> ($ :end) at) spans)))
      (array/push spans (mspan at (inc at) :hidden true))
      spans))
  (defn list-item [line]
    # LINE's list item as lline fields: its mark drawn, its hang, its spans.
    (def [end task] (list-marker-end line))
    (def indent (do (var i 0) (while (and (< i (length line)) (= 32 (in line i))) (++ i)) i))
    (cond
      task
      (let [done (= task :done)
            head (string (string/repeat " " indent) (if done "▣" "□") " ")
            t (string head (string/slice line end))]
        @{:text t :dim done :hang (min (theme/text-display-width head) theme/max-markdown-hang)
          :spans @[(mspan indent (+ indent (length "▣")) :tone (if done :markdown-line :list-mark) :bold (not done))
                   ;(prose t (length head))]})
      (<= 48 (in line indent) 57)
      @{:text line :role [:ordinal 0] :hang (min end theme/max-markdown-hang)
        :spans @[(mspan indent (or (string/find " " line indent) (length line)) :tone :list-mark) ;(prose line end)]}
      (let [bullet (if (< indent 2) "•" "◦")
            t (string (string/slice line 0 indent) bullet (string/slice line (inc indent)))
            shift (- (length bullet) 1)]
        @{:text t :hang (min end theme/max-markdown-hang)
          :spans @[(mspan indent (+ indent (length bullet)) :tone :list-mark) ;(prose t (+ end shift))]})))
  (defn quote-depth [line] (if-let [end (blockquote-prefix-end line)] (count |(= $ 62) (string/slice line 0 end)) 0))
  (while (< index line-count)
    (def whole (lines index))
    (when (and slab-ended (not (all theme/blank-byte? whole))) (gap))
    (set slab-ended false)
    (++ index)
    # A fence in a quote reads its lines without the quote's marks; one
    # opening there remembers how deep it stands.
    (def depth (quote-depth whole))
    (def quoted-rest (when (pos? depth) (string/slice whole (blockquote-prefix-end whole))))
    (def opens-quoted (and (not fence) quoted-rest (fence-open-info quoted-rest)))
    (def line (if (or opens-quoted (and fence (pos? fence-depth) (= depth fence-depth))) quoted-rest whole))
    (def line-lead (do (var i 0) (while (and (< i (length line)) (= 32 (in line i))) (++ i)) i))
    (unless (or fence (all theme/blank-byte? line))
      (if-let [[end] (list-marker-end line)]
        (set item-col end)
        (when (and item-col (< line-lead item-col)) (set item-col nil))))
    # A fence indented to the open item's column (`1. x' then `    ```bash')
    # opens there: its marks may stand up to 3 columns past that column.
    (defn item-fence [line]
      (when-let [f (and item-col (>= line-lead item-col) (fence-open-info (string/slice line item-col)))]
        [;f item-col]))
    (defn closes? [line]
      (def col (get fence 4 0))
      (or (fence-close? line fence)
          (and (pos? col) (>= line-lead col) (fence-close? (string/slice line col) fence))))
    (if (and (not fence) (string/find "|" line) (< index line-count)
             (table-separator? (lines index)) (>= (length (table-row-cells line)) 2))
      (let [separator (lines index)
            rows (do (def r @[]) (var i (inc index))
                   (while (and (< i line-count) (string/find "|" (lines i))) (array/push r (lines i)) (++ i)) r)]
        (+= index (inc (length rows)))
        (array/concat result (markdown-table-llines line separator rows :content-width content-width))
        # Like a fence, a table ends its block: what follows it, a list or
        # a quote, stands a row apart rather than reading as its last row.
        (set slab-ended true))
      (cond
        # The quote a fence stands in ends: so does the fence, and the line
        # is read again outside it.
        (and fence (pos? fence-depth) (not= depth fence-depth))
        (do (slab :text "") (set fence nil) (set fence-depth 0) (set slab-ended true) (-- index))
        (and fence (not (closes? line)))
        (let [[_ _ language indent col] fence
              # A list item's code stands at the item's column, as its words do.
              line (if (and col (>= line-lead col)) (string/slice line col) line)
              # Code is tab-indented as an editor shows it: 4-column stops.
              line (text/expand-tabs line 4)
              lead (do (var i 0) (while (and (< i (length line)) (= 32 (in line i))) (++ i)) i)
              mark (string/slice line (min indent lead))]
          (if (index-of (string/ascii-lower language) ["diff" "patch"])
            (slab :text line :tone (cond (some |(string/has-prefix? $ mark) ["@@" "+++" "---"]) :muted
                                         (string/has-prefix? "+" mark) :diff-added
                                         (string/has-prefix? "-" mark) :diff-removed
                                         :foreground))
            (slab :text line :spans (token-spans (syntax/tokenize-line line language)))))
        fence (do (slab :text "") (set fence nil) (set fence-depth 0) (set slab-ended true))
        (set fence (or (fence-open-info line) (item-fence line)))
        (let [[_ _ language indent] fence]
          (set fence-depth (if opens-quoted depth 0))
          (gap)
          (slab :text (if (pos? (length language)) (string (string/repeat " " indent) language) "") :tone :muted))
        (thematic-break? line) (emit :text line :tone :markdown-line :rule true)
        (heading-marker-end line)
        (let [[marker-end level] (heading-marker-end line)
              text (strip-closing-hashes (string/slice line marker-end))
              banded (and (< level 3) (not shadow))]
          (emit :text text :tone (if banded :heading :subheading) :bold (< level 4) :underline (= level 1)
                :role (if banded :heading :prose) :gutter-tone :subheading
                :hang (if banded 2 0) :hang-mark (when banded (seg :text "▌" :tone :subheading))
                :ground (and banded [(if (= level 1) :title-band :heading-band) 1 :text 36])
                :spans (inline-spans text 0)))
        (list-marker-end line) (emit ;(kvs (list-item line)))
        (blockquote-prefix-end line)
        (let [end (blockquote-prefix-end line)
              n (count |(= $ 62) (string/slice line 0 end))
              bars (string/repeat "▌ " n)
              rest (string/slice line end)
              # A list in a quote is a list: its mark and hang, the bars
              # before them.
              item (if (list-marker-end rest) (list-item rest) @{:text rest :hang 0 :spans (prose rest 0)})]
          (put item :role nil)
          (emit ;(kvs item) :text (string bars (item :text)) :tone :muted
                :hang (min (+ (* 2 n) (item :hang)) theme/max-markdown-hang)
                :hang-mark (seg :text bars :tone :markdown-bar)
                :spans @[(mspan 0 (length bars) :tone :markdown-bar)
                         ;(map |(shifted-span $ (length bars)) (item :spans))]))
        (let [[spans lead] (if shadow [(prose line 0) nil] (lead-spans line (prose line 0)))]
          (cond
            lead (emit :text line :role :heading :hang 2 :gutter-tone :subheading
                       :ground [:heading-band 1 (+ 3 lead 2) 36] :spans spans)
            # A paragraph of an open list item wraps under its own start.
            (and item-col (>= line-lead item-col))
            (emit :text line :spans spans :hang (min line-lead theme/max-markdown-hang))
            (emit :text line :spans spans))))))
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
        (array/push run [l indent (- (or (string/find " " t indent) (length t)) indent)]))
      (do (each [numbered indent w] run
            (put numbered :role [:ordinal (- (max ;(map |(if (= ($ 1) indent) ($ 2) 0) run)) w)]))
        (set run @[]))))
  result)
