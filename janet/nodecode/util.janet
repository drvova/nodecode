# util.janet -- small, dependency-free helpers every module leans on.
#
# SPDX-License-Identifier: MIT

(import ./sys)
(import ./slot)

(def windows? (= :windows (os/which)))

(def default-grammar
  "Janet's default PEG grammar (:d :s :w ...), as the root environment binds it."
  default-peg-grammar)

(defmacro with-default-grammar
  "Run BODY with the default PEG grammar bound: a fiber net/accept-loop or
  net/server starts for a connection has no dynamic bindings, and a pattern
  naming :d or :s compiled there fails with `unknown rule'."
  [& body]
  ~(with-dyns [:peg-grammar (quote ,default-grammar)] ,;body))

(var self-argv
  "The argv that starts this program again -- the binary, or janet and
  main.janet -- once main has set it (client/self-argv's twin, for what
  cannot import the client: a cell writing a script that calls back)."
  nil)

(defn building?
  "Whether this code is being loaded to build the executable (jpm sets
  :build-dir in the root environment while it does), not run from source.
  What only the built image needs packed for it is packed then."
  []
  (truthy? (dyn :build-dir)))
(def sep (if windows? "\\" "/"))

# ------------------------------------------------------------------ strings

(defn trim [s] (string/trim (string s)))

(defn blank? [s] (or (nil? s) (= "" (string/trim (string s)))))

(def quote-pairs
  "The quotes a typed word may stand in, each opening with its close."
  [["\"" "\""] ["'" "'"] ["“" "”"] ["‘" "’"]])

(defn unquoted
  "S trimmed, less one pair of matching quotes round the whole of it
  (\"…\", '…', “…” or ‘…’), as a shell reads a quoted word: `\"\"' is empty."
  [s]
  (def s (string/trim (string s)))
  (or (some (fn [[open close]]
              (when (and (>= (length s) (+ (length open) (length close)))
                         (string/has-prefix? open s) (string/has-suffix? close s))
                (string/slice s (length open) (- (length s) (length close)))))
            quote-pairs)
      s))

(defn clip-utf8
  "TEXT cut to at most N bytes, never inside a character; with TAIL, its
  last N bytes rather than its first."
  [text n &opt tail]
  (if (<= (length text) n) text
    (if tail
      (do (var start (- (length text) n))
        # A continuation byte opens no character: start past it.
        (while (and (< start (length text)) (= 0x80 (band (text start) 0xC0))) (++ start))
        (string/slice text start))
      (do (var end n)
        (while (and (pos? end) (= 0x80 (band (text end) 0xC0))) (-- end))
        (string/slice text 0 end)))))

(defn char-count
  "How many characters (codepoints) TEXT holds: its UTF-8 sequences, not
  its bytes."
  [text]
  (count |(not= 0x80 (band $ 0xC0)) text))

(defn truncate
  "S cut to at most N bytes, never inside a character, marking the cut."
  [s n]
  (def s (string s))
  (if (<= (length s) n) s
    (let [kept (clip-utf8 s n)]
      (string kept "\n[... " (- (char-count s) (char-count kept)) " more characters cut]"))))

(defn char-offset
  "The byte offset N characters past byte offset START (0) of TEXT, or its
  length when TEXT ends first."
  [text n &opt start]
  (def size (length text))
  (var i (or start 0))
  (var left n)
  (while (and (< i size) (pos? left))
    (++ i)
    (while (and (< i size) (= 0x80 (band (text i) 0xC0))) (++ i))
    (-- left))
  i)

(defn char-slice
  "TEXT from character START to character END (its end)."
  [text start &opt end]
  (def from (char-offset text start))
  (string/slice text from (if end (char-offset text (- end start) from) (length text))))

(defn clip-chars
  "TEXT's first N characters (codepoints): never a character cut in two,
  whose stray byte would reach the store and every screen showing it."
  [text n]
  (var seen 0)
  (var cut nil)
  (for i 0 (length text)
    # A continuation byte goes with the character it continues.
    (unless (= 0x80 (band (text i) 0xC0))
      (when (= seen n) (set cut i) (break))
      (++ seen)))
  (if cut (string/slice text 0 cut) text))

(defn clip-ellipsis
  "TEXT whole when it has at most CAP characters (codepoints), else cut to
  fit CAP with its ELLIPSIS (…), never inside a character."
  [text cap &opt ellipsis]
  (def mark (or ellipsis "…"))
  (if (<= (char-count text) cap)
    text
    (string (clip-chars text (max 0 (- cap (char-count mark)))) mark)))

(defn one-line
  "VALUE (nil as empty) on one line: every run of white space one space,
  trimmed.  With CAP, a line past CAP characters is cut to fit CAP with its
  ELLIPSIS (…), never inside a character."
  [value &named cap ellipsis]
  (def text (cond (bytes? value) (string value) (nil? value) "" (string value)))
  (def line (string/join (filter |(not (empty? $)) (peg/match ~(any (+ (<- (some (if-not :s 1))) :s)) text)) " "))
  (if cap (clip-ellipsis line cap ellipsis) line))

(def- wide-spaces
  "The Unicode spaces text copied from a page or a chat carries where a
  space is meant: no-break, en to hair, narrow no-break, ideographic."
  ["\u00a0" "\u1680" "\u2000" "\u2001" "\u2002" "\u2003" "\u2004" "\u2005" "\u2006"
   "\u2007" "\u2008" "\u2009" "\u200a" "\u202f" "\u205f" "\u3000"])

(def- unseen "The zero-width space and the byte order mark, which show nothing." ["\u200b" "\ufeff"])

(defn plain-spaced
  "TEXT (nil as empty) with each wide space a plain one and what shows
  nothing left out: the words as they are read on the screen."
  [text]
  (string (peg/replace-all ~(+ ,;unseen) "" (peg/replace-all ~(+ ,;wide-spaces) " " (or text "")))))

(defn and-list
  "XS as `a', `a and b', `a, b and c'."
  [xs]
  (case (length xs)
    0 ""
    1 (string (xs 0))
    (string (string/join (map string (slice xs 0 -2)) ", ") " and " (last xs))))

(defn paragraphs
  "TEXT's paragraphs, each on one line: hard-wrapped source text (a prompt)
  split at its blank lines, a single line break read as a space."
  [text]
  (filter |(not (empty? $))
          (map one-line (string/split "\n\n" (peg/replace-all ~(* "\n" (any (set " \t\r")) "\n") "\n\n"
                                                              (string/replace-all "\r" "" (or text "")))))))

(defn clip-words
  "TEXT on one line in at most MOST characters, cut after its last word that
  fits; a first word longer than that is cut by characters: [line cut],
  CUT nil when TEXT fits, :word when cut at a word break, :chars when cut
  inside a word."
  [text most]
  (def line (one-line text))
  # Byte offsets where each character starts.
  (def starts (seq [i :range [0 (length line)] :unless (= 0x80 (band (line i) 0xC0))] i))
  (if (<= (length starts) most)
    [line nil]
    (let [end (starts most)
          space (last (string/find-all " " (string/slice line 0 (inc end))))]
      [(string/trimr (string/slice line 0 (or space end))) (if space :word :chars)])))

(def- utf8-char
  "One well-formed UTF-8 character as RFC 3629 has it: no overlong form, no
  surrogate, nothing past U+10FFFF."
  (let [more '(range "\x80\xbf")]
    ~(+ (range "\x00\x7f") (* (range "\xc2\xdf") ,more) (* (range "\xe1\xec" "\xee\xef") ,more ,more)
        (* "\xe0" (range "\xa0\xbf") ,more) (* "\xed" (range "\x80\x9f") ,more)
        (* (range "\xf1\xf3") ,more ,more ,more)
        (* "\xf0" (range "\x90\xbf") ,more ,more) (* "\xf4" (range "\x80\x8f") ,more ,more))))

(def- utf8-peg (peg/compile ~(* (any ,utf8-char) -1)))

(defn utf8? "Whether BYTES are well-formed UTF-8." [bytes]
  (not (nil? (peg/match utf8-peg bytes))))

(defn plain-text? "Whether a file's BYTES are text: UTF-8, and no NUL in them." [bytes]
  (and (not (string/find "\0" bytes)) (utf8? bytes)))

# A character cut short is one mark, not one for each of its bytes.
(def- utf8-mend
  (peg/compile ~(% (any (+ (<- (some ,utf8-char))
                           (* (range "\x80\xff") (between 0 2 (if-not ,utf8-char (range "\x80\xbf")))
                              (constant "\xef\xbf\xbd")))))))

(defn valid-utf8
  "TEXT itself when it is well-formed UTF-8, else with U+FFFD for each
  broken character: a byte of an older encoding, one a cut left half of."
  [text]
  (if (utf8? text) text (first (peg/match utf8-mend text))))

(defn size-text
  "BYTES as a reader sizes a file by eye: B, whole KB, then MB, GB or TB to
  one place, a whole one without its .0 (256 MB, 1.5 MB)."
  [bytes]
  (def bytes (or bytes 0))
  (def kb (math/round (/ bytes 1024)))
  (if (< bytes 1024) (string bytes " B")
    (if (< kb 1024) (string kb " KB")
      (do (var size (/ bytes 1024 1024))
        (var unit "MB")
        (each u ["GB" "TB"]
          (when (>= size 1023.95) (set size (/ size 1024)) (set unit u)))
        (string (string/replace ".0" "" (string/format "%.1f" size)) " " unit)))))

(defn plural-word
  "WORD for N of them: branch, branches; file, files."
  [n word]
  (cond (= n 1) word
        (some |(string/has-suffix? $ word) ["s" "x" "ch" "sh"]) (string word "es")
        (string word "s")))

(defn plural "N and WORD for that many: 1 file, 3 branches." [n word]
  (string n " " (plural-word n word)))

(defn text-of-blocks
  "The text of content BLOCKS (nil as none) of KIND (\"text\"; \"thinking\"
  for reasoning), joined by SEPARATOR (none)."
  [blocks &opt separator kind]
  (default kind "text")
  (string/join (seq [b :in (or blocks []) :when (and (dictionary? b) (= kind (get b "type")))] (or (b "text") ""))
               (or separator "")))

(defn without-text-header
  "RESULT, a tool's answer to the model, without the size line an eval's
  printed output opens with (`[text: 3 lines, 95 characters]', exec's
  TEXT-BLOCK): the model reads it, a person reading the output need not."
  [result]
  (def result (string result))
  (def nl (string/find "\n" result))
  (if (and nl (string/has-prefix? "[text: " result) (= (chr "]") (get result (dec nl))))
    (string/slice result (inc nl))
    result))

(defn first-line [s]
  (def s (string s))
  (if-let [i (string/find "\n" s)] (string/slice s 0 i) s))

(defn grouped
  "N, floored, as a count grouped by thousands: 41,188 (-1,234 below zero)."
  [n]
  (def s (string/format "%d" (math/floor n)))
  (def neg (string/has-prefix? "-" s))
  (def digits (if neg (string/slice s 1) s))
  (def out @"")
  (eachp [i ch] digits
    (when (and (pos? i) (zero? (% (- (length digits) i) 3))) (buffer/push out ","))
    (buffer/push-byte out ch))
  (string (if neg "-" "") out))

(defn patch-verb "What PATCH, a file's diff, did to it: Created, Deleted or Edited." [patch]
  (def patch (string (or patch "")))
  (cond (or (string/find "new file mode" patch) (string/find "--- /dev/null" patch)) "Created"
        (or (string/find "deleted file mode" patch) (string/find "+++ /dev/null" patch)) "Deleted"
        "Edited"))

(defn words "The words of TEXT: what single spaces part, the empty left out." [text]
  (filter |(not (empty? $)) (string/split " " text)))

(defn session-id-start
  "The start of a session's id that TEXT (in lower case) spells, with or
  without its `s-', as s-xxxx: four characters at least, a shorter one being
  too likely a slip; else nil."
  [text]
  (def bare (if (string/has-prefix? "s-" text) (string/slice text 2) text))
  (when (and (>= (length bare) 4) (peg/match ~(* (some (+ :w (set "-_"))) -1) bare)) (string "s-" bare)))

(defn session-rank
  "How well a session answers the search QUERY: 0 named so or with that id,
  1 its name or its id begun by it, 2 holding it whole in the name or in
  TEXT (its folder, what was asked in it), 3 with each of its words in the
  name; nil not at all.  All in lower case; ID nil to go by the name alone.
  The one rule of the sessions list, /resume NAME and the gateway's search."
  [query id name text]
  (def start (and id (session-id-start query)))
  (cond (or (= query name) (and id (or (= query id) (= start id)))) 0
        (or (string/has-prefix? query name) (and start (string/has-prefix? start id))) 1
        (or (string/find query name) (string/find query text)) 2
        (all |(string/find $ name) (words query)) 3))

(defn capitalized
  "S (any value, nil as empty) with its first letter up and the rest as it
  is: how a refusal or a summary opens a sentence."
  [s]
  (def s (string (or s "")))
  (if (empty? s) s (string (string/ascii-upper (string/slice s 0 1)) (string/slice s 1))))

(defn unstopped
  "S with one closing full stop dropped, an ellipsis (`..') kept: how a
  status or a refusal closes, as the TUI's own do."
  [s]
  (def s (string (or s "")))
  (if (and (string/has-suffix? "." s) (not (string/has-suffix? ".." s))) (string/slice s 0 -2) s))

(defn lines [s] (string/split "\n" (string s)))

(defn count-occurrences [haystack needle]
  (if (empty? needle) 0 (length (string/find-all needle haystack))))

(defn hex [bytes]
  (def out @"")
  (each b bytes (buffer/push out (string/format "%02x" b)))
  (string out))

(def- b64-chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defn base64-encode [bytes]
  (def out (buffer/new (* 4 (math/ceil (/ (length bytes) 3)))))
  (def n (length bytes))
  (var i 0)
  (while (< i n)
    (def b0 (get bytes i))
    (def b1 (if (< (+ i 1) n) (get bytes (+ i 1)) 0))
    (def b2 (if (< (+ i 2) n) (get bytes (+ i 2)) 0))
    (def v (bor (blshift b0 16) (blshift b1 8) b2))
    (buffer/push-byte out (get b64-chars (band (brshift v 18) 63)))
    (buffer/push-byte out (get b64-chars (band (brshift v 12) 63)))
    (buffer/push-byte out (if (< (+ i 1) n) (get b64-chars (band (brshift v 6) 63)) 61))
    (buffer/push-byte out (if (< (+ i 2) n) (get b64-chars (band v 63)) 61))
    (+= i 3))
  (string out))

(def- b64-index
  (let [t (array/new-filled 256 -1)]
    (eachp [i c] b64-chars (put t c i))
    (put t (chr "-") 62)
    (put t (chr "_") 63)
    t))

(defn base64-decode [s]
  (def out @"")
  (var acc 0)
  (var bits 0)
  (each c s
    (def v (get b64-index c))
    (when (>= v 0)
      (set acc (band (bor (blshift acc 6) v) 0xFFFFFF))
      (+= bits 6)
      (when (>= bits 8)
        (-= bits 8)
        (buffer/push-byte out (band (brshift acc bits) 0xFF)))))
  out)

(defn utf8-encode "The code point CP as UTF-8 bytes, a string." [cp]
  (cond
    (< cp 0x80) (string/from-bytes cp)
    (< cp 0x800) (string/from-bytes (bor 0xC0 (brshift cp 6)) (bor 0x80 (band cp 0x3F)))
    (< cp 0x10000) (string/from-bytes (bor 0xE0 (brshift cp 12)) (bor 0x80 (band (brshift cp 6) 0x3F))
                                      (bor 0x80 (band cp 0x3F)))
    (string/from-bytes (bor 0xF0 (brshift cp 18)) (bor 0x80 (band (brshift cp 12) 0x3F))
                       (bor 0x80 (band (brshift cp 6) 0x3F)) (bor 0x80 (band cp 0x3F)))))

(defn tree-order
  "ITEMS, each with the id (ID item) and that of the one it hangs from,
  (PARENT item), in tree order: a child follows its parent, one lane deeper,
  and stands on its own where its parent is not among them.  Returns
  [[item depth lanes child?]...]."
  [items id parent]
  (def ids (tabseq [x :in items] (id x) true))
  (def children @{})
  (def out @[])
  (each x items
    (def p (parent x))
    (when (ids p) (put children p (array/push (get children p @[]) x))))
  (defn emit [x depth lanes child]
    (array/push out [x depth lanes child])
    (def kids (get children (id x) []))
    (eachp [i k] kids
      (emit k (inc depth) [;lanes (< (inc i) (length kids))] true)))
  (each x items (unless (ids (parent x)) (emit x 0 [] false)))
  out)

(defn percent-encode
  "TEXT percent-encoded as a URI spells it: the unreserved bytes (letters,
  digits, - . _ ~) and those of KEPT as themselves, every other as %XX."
  [text &opt kept]
  (def out @"")
  (each c (string text)
    (if (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (index-of c [45 46 95 126]) (and kept (index-of c kept)))
      (buffer/push-byte out c)
      (buffer/push out (string/format "%%%02X" c))))
  (string out))

(defn percent-decode
  "TEXT with each %XX escape read back as its byte, a % that opens none kept
  as it is; with FORM, `+' read as a space too (a query's form encoding)."
  [text &opt form]
  (def out @"")
  (var i 0)
  (def n (length text))
  (while (< i n)
    (def c (text i))
    (def v (when (and (= c (chr "%")) (<= (+ i 3) n))
             (scan-number (string/slice text (inc i) (+ i 3)) 16)))
    (if v
      (do (buffer/push-byte out v) (+= i 3))
      (do (buffer/push-byte out (if (and form (= c (chr "+"))) 32 c)) (++ i))))
  (string out))

(defn query-pairs
  "QUERY (what follows a URL's ?, nil as none) as [[name value] ...],
  decoded, in order; a name with no = has the value \"\"."
  [query]
  (seq [part :in (string/split "&" (or query "")) :when (not (empty? part))
        :let [eq (string/find "=" part)]]
    [(percent-decode (if eq (string/slice part 0 eq) part) true)
     (if eq (percent-decode (string/slice part (inc eq)) true) "")]))

(defn query-table
  "QUERY as a table of its names, the first of a repeated name winning."
  [query]
  (def out @{})
  (each [k v] (query-pairs query) (unless (out k) (put out k v)))
  out)

(defn sha256-hex [s] (hex (sys/sha256 (string s))))

(defn uuid-text "The first 32 HEX digits in a UUID's 8-4-4-4-12 layout." [h]
  (string (string/slice h 0 8) "-" (string/slice h 8 12) "-" (string/slice h 12 16) "-"
          (string/slice h 16 20) "-" (string/slice h 20 32)))

(defn seeded-uuid "The leading 128 bits of SEED's SHA-256 in a UUID's layout." [seed]
  (uuid-text (sha256-hex seed)))

# ---------------------------------------------------------------------- ids

(def- id-alphabet "0123456789ABCDEFGHJKMNPQRSTVWXYZ")

(defn random-id
  "A short, readable, unguessable id: PREFIX followed by N base-32 characters."
  [prefix &opt n]
  (default n 8)
  (def bytes (sys/random-bytes n))
  (def out (buffer prefix))
  (each b bytes (buffer/push-byte out (get id-alphabet (band b 31))))
  (string out))

(defn token [&opt n] (hex (sys/random-bytes (or n 24))))

# --------------------------------------------------------------------- time

(defn now-ms [] (math/floor (* 1000 (os/clock :realtime))))

(defn duration-text
  "SECONDS as the shortest honest reading: 45s, 13m, 2h 13m, 3d 4h -- or,
  under COARSE, its largest unit alone: 2h, 3d."
  [seconds &named coarse]
  (def s (max 0 (math/round seconds)))
  (def d (div s 86400)) (def h (div (% s 86400) 3600)) (def m (div (% s 3600) 60))
  (cond (pos? d) (string d "d" (if coarse "" (string " " h "h")))
        (pos? h) (string h "h" (if coarse "" (string " " m "m")))
        (pos? m) (string m "m") (string s "s")))

(defn elapsed-text
  "MS as an elapse: `N.Ns' under a minute, `Nm SSs' under an hour, `Nh MMm'
  beyond (upstream's format-turn-elapsed)."
  [ms]
  (def s (math/floor (/ ms 1000)))
  (cond (< s 60) (string/format "%d.%ds" s (math/floor (/ (% ms 1000) 100)))
        (< s 3600) (string/format "%dm %02ds" (math/floor (/ s 60)) (% s 60))
        (string/format "%dh %02dm" (math/floor (/ s 3600)) (math/floor (/ (% s 3600) 60)))))

(def month-names ["Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"])

(defn iso-second
  "EPOCH, in seconds, as a UTC timestamp in ISO 8601 with no fraction."
  [epoch]
  (def d (os/date epoch))
  (string/format "%04d-%02d-%02dT%02d:%02d:%02dZ" (d :year) (inc (d :month)) (inc (d :month-day))
                 (d :hours) (d :minutes) (d :seconds)))

(defn iso-time
  "UTC timestamp in ISO 8601 with milliseconds."
  [&opt ms]
  (default ms (now-ms))
  (def d (os/date (math/floor (/ ms 1000))))
  (string/format "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
                 (d :year) (inc (d :month)) (inc (d :month-day))
                 (d :hours) (d :minutes) (d :seconds) (% (math/floor ms) 1000)))

(defn monotonic [] (os/clock :monotonic))

# Work too long for a loop that also reads keys is a fiber run a slice at a
# time: the work calls `pause` between its steps, `run-slice` resumes it.

(var- slice-end nil)

(defn pause
  "Between two steps of long work: hand back to `run-slice` once its slice
  is used up.  Nothing where no slice runs."
  []
  (when (and slice-end (>= (os/clock :monotonic) slice-end)) (yield)))

(var- breath-end 0)

(defn breathe
  "Between two steps of long work done in the gateway: let the other fibers
  run once this one has had the loop for a moment."
  []
  (when (>= (os/clock :monotonic) breath-end)
    (ev/sleep 0)
    (set breath-end (+ 0.02 (os/clock :monotonic)))))

(defn go-stoppable
  "Run F in a fiber of its own that stop-fiber ends without a word: the event
  loop prints any other error a fiber ends with, its stack too."
  [f]
  (ev/go (fn [] (try (f) ([e fib] (unless (= e :stopped) (propagate e fib)))))))

(defn stop-fiber "End FIBER, a go-stoppable one." [fiber]
  (try (ev/cancel fiber :stopped) ([_] nil)))

(defn run-slice
  "Resume WORK, a fiber (flags :yei) that calls `pause`, for about SECONDS.
  Whether it is through, an error it raised included (its status says)."
  [work seconds]
  (set slice-end (+ (os/clock :monotonic) seconds))
  (defer (set slice-end nil) (resume work))
  (not= :pending (fiber/status work)))

# -------------------------------------------------------------------- paths

(defn path-join [& parts]
  (def parts (filter |(not (blank? $)) parts))
  (var out (string (first parts)))
  (each p (slice parts 1)
    (set out (if (or (string/has-suffix? "/" out) (string/has-suffix? "\\" out))
               (string out p) (string out "/" p))))
  out)

(defn- last-separator
  "The index of P's last separator: `/', else `\\'; on Windows whichever
  comes last, as a path there mixes the two once joined."
  [p]
  (def slash (last (string/find-all "/" p)))
  (def back (last (string/find-all "\\" p)))
  (if (and windows? slash back) (max slash back) (or slash back)))

(defn dirname [p]
  (def p (string p))
  (def i (last-separator p))
  (cond (nil? i) "." (zero? i) "/" (string/slice p 0 i)))

(defn basename [p]
  (def p (string p))
  (def i (last-separator p))
  (if i (string/slice p (inc i)) p))

(defn absolute? [p]
  (def p (string p))
  (or (string/has-prefix? "/" p)
      (and windows?
           (or (and (> (length p) 2) (= (chr ":") (get p 1)))
               # A share (\\server\share) or a device path (\\?\C:\...).
               (string/has-prefix? "\\\\" p) (string/has-prefix? "//" p)))))

# ---------------------------------------------------------- per-user folders
#
# POSIX reads HOME and the XDG roots.  Windows keeps its own per-user
# folders (SHGetKnownFolderPath: the profile, LocalAppData, RoamingAppData);
# the environment names them too (USERPROFILE, LOCALAPPDATA, APPDATA), and
# an environment that names one wins -- a throwaway home is one
# (launch/throwaway-environment) -- with the known folder behind it.

(defn- env-value [name] (let [v (os/getenv name)] (when (and v (not= "" (string/trim v))) v)))

(defn- known-folder [which] (when windows? (try (sys/known-folder which) ([_] nil))))

(defn home-dir
  "The operator's home: HOME; on Windows, without one, USERPROFILE, else the
  profile folder (FOLDERID_Profile); else `.'."
  []
  (or (env-value "HOME")
      (when windows? (or (env-value "USERPROFILE") (known-folder :profile)))
      "."))

(defn local-app-data
  "Windows: the per-user folder for this machine's data (LOCALAPPDATA,
  else FOLDERID_LocalAppData); nil elsewhere."
  []
  (when windows? (or (env-value "LOCALAPPDATA") (known-folder :local-app-data))))

(defn roaming-app-data
  "Windows: the per-user folder that roams with the account (APPDATA, else
  FOLDERID_RoamingAppData); nil elsewhere."
  []
  (when windows? (or (env-value "APPDATA") (known-folder :roaming-app-data))))

(defn cache-root
  "Where caches go: XDG_CACHE_HOME, on Windows the local app-data folder,
  else ~/.cache."
  []
  (or (env-value "XDG_CACHE_HOME") (local-app-data) (string (home-dir) "/.cache")))

(defn expand-home
  "P with a leading `~/' (on Windows `~\\' too) or a bare `~' read against
  the operator's home (home-dir)."
  [p]
  (def p (string p))
  (if (or (= p "~") (string/has-prefix? "~/" p) (and windows? (string/has-prefix? "~\\" p)))
    (string (string/trimr (home-dir) "/\\") (string/slice p 1))
    p))

(defn resolve-path
  "P made absolute against BASE (default the working directory)."
  [p &opt base]
  (def p (expand-home p))
  (if (absolute? p) p (path-join (or base (os/cwd)) p)))

(def path-separators
  "The characters that separate a native path's steps: `/', and on Windows
  `\\' too (lib/os.lisp +path-separators+)."
  (if windows? "/\\" "/"))

(defn path-separator?
  "Whether the byte C separates a native path's steps."
  [c]
  (truthy? (and c (string/find (string/from-bytes c) path-separators))))

(defn folded-path
  "P with its `.' steps dropped and each `..' folding the step before it,
  read from the words alone (no link followed): `work/../x' as `x', so the
  path said back is the file written.  Each step keeps the separator typed
  before it."
  [p]
  (def steps @[])
  (var sep "")
  (var name @"")
  (defn step [] (when (pos? (length name)) (array/push steps [sep (string name)])) (set name @""))
  (each c (string p)
    (if (path-separator? c)
      (do (step) (set sep (string/from-bytes c)))
      (buffer/push-byte name c)))
  (step)
  (def out @[])
  (each [s n] steps
    (case n
      "." nil
      ".." (when (pos? (length out)) (array/pop out))
      (array/push out [s n])))
  (string ;(map |(string ;$) out)))

(defn path-key
  "P as a path compares: itself on POSIX; on Windows, whose file systems
  ignore case and take either separator, lowercased (ASCII) with every `/'
  a `\\'.  Its length is P's, so a slice of one is a slice of the other."
  [p]
  (def p (string p))
  (if windows? (string/replace-all "/" "\\" (string/ascii-lower p)) p))

(defn same-path?
  "Whether A and B name one path as the platform compares paths (path-key),
  a trailing separator aside."
  [a b]
  (and a b (= (string/trimr (path-key a) "/\\") (string/trimr (path-key b) "/\\"))))

(defn path-within?
  "Whether the native PATH is DIRECTORY or lies beneath it, both with no
  trailing separator but a root's (`/', `C:\\'), which keeps its own
  (lib/os.lisp path-within-p): on Windows a step ends at `\\' or `/', and
  letters compare without case (path-key)."
  [path directory]
  (def path (path-key path))
  (def directory (path-key directory))
  (or (= path directory)
      (and (< (length directory) (length path))
           (string/has-prefix? directory path)
           (or (path-separator? (get path (length directory)))
               (and (pos? (length directory)) (path-separator? (last directory)))))))

(defn relative-path
  "The absolute PATH written from the absolute folder BASE: a `../' for
  each step of BASE past where the two part, then the rest of PATH, its
  trailing separator kept (`../../agents/x/').  Worked out from the words
  alone: neither is read."
  [path base]
  (defn steps [p] (filter |(not (empty? $)) (string/split "/" (string/replace-all "\\" "/" (path-key p)))))
  (def shown (filter |(not (empty? $)) (string/split "/" (if windows? (string/replace-all "\\" "/" path) path))))
  (def a (steps path))
  (def b (steps base))
  (var common 0)
  (while (and (< common (length a)) (< common (length b)) (= (a common) (b common))) (++ common))
  (def out (string/join [;(seq [_ :range [common (length b)]] "..") ;(array/slice shown common)] "/"))
  (string (if (empty? out) "." out) (if (path-separator? (last path)) "/" "")))

(defn home-abbreviated
  "PATH with the operator's home (home-dir) written `~', the inverse of
  expand-home: the home itself `~', a path beneath it `~/...' (on Windows
  found whatever its case and slashes, the rest written with `/'); a home
  of `.' (none known) abbreviates nothing."
  [path]
  (def path (string path))
  (def home (string/trimr (home-dir) "/\\"))
  (cond (or (empty? home) (= home ".")) path
        (same-path? path home) "~"
        (path-within? path home)
        (let [rest (string/slice path (length home))]
          (string "~" (if windows? (string/replace-all "\\" "/" rest) rest)))
        path))

(defn path-as-typed
  "The absolute PATH said back to whoever typed TYPED to name it: from the
  folder BASE (default the working directory) when TYPED was relative
  (`../x/' gives ../x/file), else with ~ for the home, as home-abbreviated
  writes it."
  [path typed &opt base]
  (def typed (string/trim (or typed "")))
  (if (and (not (empty? typed)) (not (absolute? (expand-home typed))))
    (relative-path path (or base (os/cwd)))
    (home-abbreviated path)))

(defn real-path
  "P with every link on the way to it followed, or nil when nothing is there
  (lib/os.lisp real-path).  On Windows the file's own handle says where it
  lies (GetFinalPathNameByHandle): a junction -- the installer's `current'
  -- is followed, which os/realpath there would leave as it is."
  [p]
  (if windows?
    (try (sys/final-path p) ([_] nil))
    (try (os/realpath p) ([_] nil))))

# ------------------------------------------------------------------- links
#
# Janet's os/symlink and os/readlink refuse on Windows, and its os/lstat
# there follows every link.  These are the links each platform makes
# without a privilege: on POSIX a symbolic link; on Windows a junction for
# a folder (what install.ps1 makes; no privilege needed) and, for a file, a
# symbolic link where Windows grants one unprivileged (Developer Mode),
# else none -- the caller copies.

(defn link?
  "Whether P is itself a link: on POSIX a symbolic link, on Windows a
  junction or symbolic link (its reparse point names a target)."
  [p]
  (if windows?
    (truthy? (try (sys/link-target p) ([_] nil)))
    (= :link (os/lstat p :mode))))

(defn read-link
  "What the link at P names, or nil when P is no link."
  [p]
  (if windows?
    (try (sys/link-target p) ([_] nil))
    (when (= :link (os/lstat p :mode)) (os/readlink p))))

(defn link-folder
  "A link at LINK to the folder TARGET (os/symlink's order): a symbolic
  link on POSIX; on Windows a junction (TARGET made absolute), else -- a
  share, which no junction may name -- a symbolic link where Windows grants
  one.  => LINK; raises when no link could be made."
  [target link]
  (if windows?
    (do
      (def junction (try (do (sys/junction-create link target) true) ([e] e)))
      (unless (= true junction)
        (unless (try (sys/symlink-create link target true) ([_] nil))
          (error (string "no link to the folder " target " at " link ": " junction)))))
    (os/symlink target link))
  link)

(defn link-file
  "A symbolic link at LINK to the file TARGET (os/symlink's order) => LINK;
  nil on Windows when it grants no unprivileged link (Developer Mode off):
  the caller copies instead."
  [target link]
  (if windows?
    (when (sys/symlink-create link target) link)
    (do (os/symlink target link) link)))

(defn file-identity
  "The identity of what P names, links followed -- equal for two names of
  one file -- or nil when nothing is there.  On POSIX st_dev and st_ino; on
  Windows the volume serial and file index (os/stat's inode is 0 there)."
  [p]
  (if windows?
    (try (sys/file-id p) ([_] nil))
    (when-let [st (os/stat p)] (string (st :dev) ":" (st :inode)))))

(defn folder-gate
  "A function saying whether a walk that follows links enters the folder it
  is given: never a link into a folder the walk has been in, so links that
  point at each other end."
  []
  (def been @{})
  (fn [folder]
    (def p (if (> (length folder) 1) (string/trimr folder "/") folder))
    (def id (or (file-identity p) p))
    (def again (been id))
    (put been id true)
    (not (and again (link? p)))))

(defn temp-dir
  "The folder temporary files go in: TMPDIR, else on Windows the user's own
  (GetTempPathW: TMP, TEMP, else AppData\\Local\\Temp), else /tmp."
  []
  (def v (os/getenv "TMPDIR"))
  (cond (not (blank? v)) v
        windows? (or (try (sys/temp-path) ([_] nil))
                     (some |(let [v (os/getenv $)] (when (not (blank? v)) v)) ["TEMP" "TMP"])
                     "C:\\Windows\\Temp")
        "/tmp"))

(defn owner-only!
  "P made its owner's alone, as MODE (8r600 for a file, 8r700 for a folder)
  makes it on POSIX: chmod there, byte for byte; on Windows a protected DACL
  admitting this process's user alone (sys/owner-only), a folder's inherited
  by what is made in it.  A Windows file system that keeps no access lists
  (FAT, a share) leaves P as it was.  => P."
  [p mode]
  (if windows?
    (try (sys/owner-only (string p) (= :directory (os/stat p :mode))) ([_] nil))
    (os/chmod p mode))
  p)

(defn- mode-of
  "P's kind, as os/stat says.  Windows' stat finds no directory named with
  a separator after it (`dir/'), which POSIX's does: there the separators
  are trimmed first, but a drive's root's (`C:/')."
  [p]
  (os/stat (if (and windows? (bytes? p) (> (length p) 1) (index-of (last p) [47 92]))
             (let [t (string/trimr p "/\\")] (if (or (empty? t) (string/has-suffix? ":" t)) p t))
             p)
           :mode))

(defn file-length
  "The length of the file at P as an open handle reads it, or nil when it
  cannot be opened.  On Windows the directory entry stat reads lags a file
  that some process still has open for writing (a log being appended), so
  a log is measured this way."
  [p]
  (try (with [f (file/open p :rb)] (file/seek f :end) (file/tell f)) ([_] nil)))

(defn exists? [p] (not (nil? (mode-of p))))
(defn file? [p] (= :file (mode-of p)))
(defn dir? [p] (= :directory (mode-of p)))

(defn folder-refusal
  "Why no session can work in PATH (resolved), or nil (upstream's
  missing-session-folder)."
  [path]
  (case (os/stat path :mode)
    :directory nil
    nil (string "there is no folder at " path)
    (string path " is a file, not a folder")))

(defn mkdirp [p]
  (def p (string p))
  (unless (or (blank? p) (dir? p))
    (def parent (dirname p))
    (unless (= parent p) (mkdirp parent))
    (unless (dir? p) (os/mkdir p)))
  p)

(defn spawn-detached
  "Start COMMAND apart from this process -- its own, outliving it, reaped by
  the system -- with its output appended to LOG.  On Windows one
  CreateProcess with DETACHED_PROCESS (upstream's spawn-detached): no
  console, stdin NUL, both outputs the log."
  [command log]
  (mkdirp (dirname log))
  (if windows?
    (sys/spawn-detached (map string command) log)
    (os/execute ["/bin/sh" "-c" "\"$@\" </dev/null >>\"$0\" 2>&1 &" log ;command] :p)))

(defn slurp-or [p &opt dflt]
  (if (file? p) (string (slurp p)) dflt))

(def rename-patience-seconds
  "How long a rename over a file asks again while Windows refuses it because
  another process has that file open (`rename-over`)."
  2)

(defn rename-over
  "Rename FROM over TO, TO replaced if it exists: rename(2), and on Windows
  MoveFileEx with replacement (sys/replace-file), asked again for up to
  `rename-patience-seconds` while another process has TO open -- Windows
  refuses with access denied (5) or a sharing violation (32) for as long as
  a reader holds it, where POSIX replaces it under the reader."
  [from to]
  (if windows?
    (do
      (def deadline (+ (os/clock :monotonic) rename-patience-seconds))
      (var err (sys/replace-file from to))
      (while (and err (index-of err [5 32]) (< (os/clock :monotonic) deadline))
        (ev/sleep 0.005)
        (set err (sys/replace-file from to)))
      (when err (errorf "cannot replace %s with %s: Windows error %d" to from err)))
    (os/rename from to))
  to)

(defn child-log
  "PATH open for a child's output to be added to.  At its end already: a
  handle Windows passes on writes where it stands, not at the end as one
  opened to append does, and each child would write over the last one's."
  [path]
  (def f (file/open path :ab))
  (file/seek f :end 0)
  f)

(defn write-atomic
  "Write TEXT to P through a temporary file and a rename, so a reader never
  sees half a file; one that fails leaves none behind.  MODE (8r600, a
  secret's) is the file's before it holds a byte (owner-only!)."
  [p text &opt mode]
  (mkdirp (dirname p))
  (def tmp (string p ".tmp-" (os/getpid) "-" (token 4)))
  (try (do (when mode (spit tmp "") (owner-only! tmp mode))
         (spit tmp text) (rename-over tmp p))
    ([e f] (try (os/rm tmp) ([_] nil)) (propagate e f)))
  p)

(defn rm-rf
  "P and everything under it, gone; a link inside is removed as a link,
  never followed.  On Windows, where Janet's lstat follows a junction (the
  installer's `current'), a junction or symbolic link to a folder is told by
  its reparse point and removed as itself, and a read-only file (git's
  packs) loses that mark first, as `rmdir /s /q' takes it (upstream's
  remove-tree there)."
  [p]
  (case (os/lstat p :mode)
    :directory (if (and windows? (sys/link-target p))
                 (os/rmdir p)
                 (do (each e (os/dir p) (rm-rf (path-join p e))) (os/rmdir p)))
    nil nil
    (if windows?
      (try (os/rm p) ([_] (os/chmod p 8r666) (os/rm p)))
      (os/rm p))))

(defn list-dir [p] (if (dir? p) (sort (os/dir p)) @[]))

(defn walk-files
  "Every regular file under ROOT, as paths relative to ROOT, sorted; dot
  entries skipped, links followed (folder-gate)."
  [root]
  (def out @[])
  (def enter? (folder-gate))
  (defn walk [rel]
    (def abs (if (= rel "") root (path-join root rel)))
    (each e (if (enter? abs) (list-dir abs) [])
      (unless (string/has-prefix? "." e)
        (def r (if (= rel "") e (string rel "/" e)))
        (case (os/stat (path-join root r) :mode)
          :directory (walk r)
          :file (array/push out r)))))
  (walk "")
  out)

# -------------------------------------------------------------- processes

(defn windows-floor
  "ENV, a child's whole environment, with what every Windows process needs
  added where ENV leaves it out: SystemRoot and windir (without SystemRoot
  Winsock cannot start, \"the requested service provider could not be
  loaded\").  Elsewhere ENV as it is."
  [env]
  (if (and windows? env)
    (let [have (tabseq [k :keys env :when (string? k)] (string/ascii-upper k) true)
          out (table ;(kvs env))]
      (each k ["SystemRoot" "windir"]
        (when-let [v (os/getenv k)]
          (unless (have (string/ascii-upper k)) (put out k v))))
      out)
    env))

(defn run
  "Run ARGV to completion. Returns {:code :out :err}. Never raises on a
  nonzero exit.  STARTED is called with the process once it runs, so another
  fiber can end it (kill-tree)."
  [argv &named cwd env input started]
  (def opts @{:out :pipe :err :pipe})
  (when input (put opts :in :pipe))
  (when cwd (put opts :cd cwd))
  (when env (merge-into opts (windows-floor env)))
  (def proc (os/spawn argv (if env :pe :p) opts))
  (when started (started proc))
  (when input
    (ev/write (proc :in) input)
    (ev/close (proc :in)))
  (def out @"")
  (def err @"")
  (ev/gather
    (ev/read (proc :out) :all out)
    (ev/read (proc :err) :all err))
  (def code (os/proc-wait proc))
  (os/proc-close proc)
  {:code code :out (string out) :err (string err)})

(defn- children-of [pid]
  (def r (try (run ["pgrep" "-P" (string pid)]) ([_] {:code 1 :out ""})))
  (if (zero? (r :code))
    (filter identity (map scan-number (string/split "\n" (string/trim (r :out)))))
    @[]))

(defn enroll
  "Windows: put the child PROC (an os/spawn process) in a job object of its
  own, so `kill-tree` reaches everything it starts -- Windows keeps no
  process group, and a shell's grandchild names a parent that has exited.
  Elsewhere nothing.  Never raises: a child not enrolled is ended through
  a walk of the process table instead (sys/pid-kill-tree).  Answers PROC."
  [proc]
  (when windows?
    (when-let [pid (get proc :pid)] (try (sys/job-enroll pid) ([_] nil))))
  proc)

(defn release
  "Windows: let go of the reaped child PROC's job, leaving what still runs in
  it running (a daemon a child leaves behind on purpose lives on)."
  [proc]
  (when windows?
    (when-let [pid (get proc :pid)] (try (sys/job-release pid) ([_] nil)))))

(defn pid-live?
  "Whether process PID exists (sys/pid-live?): on Windows a query handle
  that reports it still active (or refuses access), on POSIX kill(PID, 0)."
  [pid]
  (and (int? pid) (pos? pid)
       (truthy? (try (sys/pid-live? pid) ([_] false)))))

(defn kill-tree
  "Kill PROC (an os/spawn process) and every process it started: a shell's
  children outlive a kill of the shell alone.  On Windows the job object
  `enroll` put it in is ended, else the process table is walked from it
  (sys/pid-kill-tree: a Toolhelp snapshot, TerminateProcess); on POSIX its
  descendants, as pgrep -P finds them, each take SIGKILL (kill(2)), or with
  GENTLE SIGTERM, on which a program that cleans up behind itself does (git
  takes its lock files and a half-made clone with it)."
  [proc &opt gentle]
  (def pid (get proc :pid))
  (if windows?
    (when pid
      (unless (try (sys/job-kill pid) ([_] false))
        (try (sys/pid-kill-tree pid) ([_] nil)))
      (release proc))
    (when pid
      (def all @[])
      (defn walk [p] (each c (children-of p) (array/push all c) (walk c)))
      (walk pid)
      (each c (reverse all) (try (sys/pid-signal c (if gentle 15 9)) ([_] nil)))))
  (try (if (and gentle (not windows?)) (os/proc-kill proc false :term) (os/proc-kill proc)) ([_] nil)))

(defn run-in-place
  "Run ARGV -- a program found on PATH, or a path -- in this process's place:
  the exec, and on Windows, which has no exec, ARGV started as this
  process's successor (sys/start-successor: this process's standard handles
  and console) and this process gone, saying so, its exit code 0, as an exec
  would have ended it (upstream's run-in-place and make-way-for).  ENV, when
  given, is the whole environment the program gets.  Returns only the
  refusal, as text."
  [argv &opt env]
  (if windows?
    (do
      (when env (eachp [k v] env (os/setenv k v)))
      (flush) (eflush)
      (def [ok pid] (try [true (sys/start-successor (map string argv))] ([e] [false e])))
      (if ok
        (do (print (first argv) " runs in this process's place as process " pid)
          (flush)
          (os/exit 0))
        (string "start " (first argv) ": " pid)))
    (let [[ok e] (try [true (if env (os/posix-exec argv :e env) (os/posix-exec argv :p))] ([e] [false e]))]
      (string e))))

(defn- executable-names
  "On Windows the extensions a command named with none is looked for under,
  each PATHEXT one in turn (npx is npx.cmd); elsewhere the name alone."
  [prog]
  (if windows?
    (let [exts (filter |(not (empty? $)) (string/split ";" (or (os/getenv "PATHEXT") ".COM;.EXE;.BAT;.CMD")))
          dot (last (string/find-all "." prog))]
      (if (and dot (find |(= (string/ascii-lower $) (string/ascii-lower (string/slice prog dot))) exts))
        [""]
        exts))
    [""]))

(defn which [prog]
  (def path (or (os/getenv "PATH") ""))
  (def exts (executable-names prog))
  (var found nil)
  (each d (string/split (if windows? ";" ":") path)
    (unless found
      (each e exts
        (def p (path-join d (string prog e)))
        (when (and (not found) (file? p)) (set found p)))))
  found)

(defn windows-shell
  "The sh.exe a Windows organism runs command strings through (upstream's
  windows-shell-candidate): on PATH, beside the git on PATH (cmd\\git.exe by
  bin\\sh.exe), or in Git for Windows' two homes; nil when none."
  []
  (defn under [root & relative]
    (when root (some |(let [p (path-join root $)] (when (file? p) p)) relative)))
  (or (which "sh.exe")
      (when-let [git (which "git.exe")]
        (under (dirname (dirname git)) "bin/sh.exe" "usr/bin/sh.exe"))
      (some |(let [root (os/getenv $)]
               (when (not (blank? root)) (under root "Git/bin/sh.exe" "Programs/Git/bin/sh.exe")))
            ["ProgramFiles" "LOCALAPPDATA"])))

(defn shell-word
  "WORD as one POSIX shell word: as it is when nothing in it is special,
  else single-quoted, a quote inside it closed, escaped and reopened."
  [word]
  (if (and (pos? (length word))
           (all |(or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (string/check-set "-_./:=@%+," (string/from-bytes $)))
                word))
    word
    (string "'" (string/replace-all "'" "'\\''" word) "'")))

(defn shell-argv
  "The argv running command string CMD through the shell: sh -c CMD (sh -lc
  under LOGIN: a login shell reads the operator's profile, where a
  credential helper's PATH lives), on Windows through Git for Windows'
  sh.exe (windows-shell), as upstream's shell-argv.  An argv (an indexed
  CMD) is itself, every element a string."
  [cmd &named login]
  (if (indexed? cmd) (map string cmd)
    (let [sh (if windows?
               (or (windows-shell)
                   (error "no shell to run a command through: install Git for Windows (winget install Git.Git); its sh.exe is the shell"))
               "sh")]
      [sh (if login "-lc" "-c") (string cmd)])))

# ------------------------------------------------------------------- tables

(defn get-path [x path] (reduce (fn [acc k] (when acc (get acc k))) x path))

(defn deep-merge
  "Merge B into a copy of A, recursing through tables and structs."
  [a b]
  (def out (if (dictionary? a) (table/clone (if (struct? a) (struct/to-table a) a)) @{}))
  (eachp [k v] (or b {})
    (def old (get out k))
    (put out k (if (and (dictionary? old) (dictionary? v)) (deep-merge old v) v)))
  out)

(defn distinct-by [f xs]
  (def seen @{})
  (def out @[])
  (each x xs
    (def k (f x))
    (unless (seen k) (put seen k true) (array/push out x)))
  out)

(defn levenshtein [a b]
  (def la (length a))
  (def lb (length b))
  (var prev (range (inc lb)))
  (for i 1 (inc la)
    (def cur @[i])
    (for j 1 (inc lb)
      (array/push cur (min (inc (get prev j)) (inc (get cur (dec j)))
                           (+ (get prev (dec j)) (if (= (get a (dec i)) (get b (dec j))) 0 1)))))
    (set prev cur))
  (get prev lb))

(defn did-you-mean [word candidates]
  (var best nil)
  (var score 3)
  (each c candidates
    (def d (levenshtein word c))
    (when (< d score) (set best c) (set score d)))
  best)

# ------------------------------------------------------------ connecting

# Janet through 1.43.1 mishandles a collection that runs while net/connect
# is pending: the connect callback takes the collector's mark event for
# "writable", schedules the fiber in the middle of the collection (the task
# queue can be reallocated under the marker, so live values go unmarked
# and are freed) and resumes it as connected before it is.  The build
# patches the runtime (patches/janet-net-connect-gc-mark.patch); this guard
# keeps a stock runtime safe too: no collection starts while a connect is
# pending.  Allocation meanwhile is bounded by the raised interval.
(var- connecting 0)
(var- saved-interval nil)

(defn write-lock
  "A function running a thunk with one stream's writes to itself: two fibers
  writing a stream at once lose a write, and on Windows the first of them
  is never woken again."
  []
  (def token (ev/chan 1))
  (ev/give token true)
  (fn [thunk]
    (ev/take token)
    (defer (ev/give token true) (thunk))))

(defn line-reader
  "A function answering STREAM's next line, read through BUF, or nil at its
  end."
  [stream buf]
  (fn []
    (var line nil)
    (var eof false)
    (while (and (nil? line) (not eof))
      (if-let [i (string/find "\n" buf)]
        (do (set line (string (buffer/slice buf 0 i)))
          (def rest (buffer/slice buf (inc i)))
          (buffer/clear buf) (buffer/push buf rest))
        (unless (net/read stream 65536 buf) (set eof true))))
    line))

(defn connect
  "net/connect, with collection held off until the connection is made."
  [host port &opt kind]
  (when (zero? connecting)
    (set saved-interval (gcinterval))
    (gcsetinterval (* 1024 1024 1024)))
  (++ connecting)
  (defer (do (-- connecting)
           (when (zero? connecting) (gcsetinterval saved-interval)))
    (net/connect host port kind)))

(defn- on-thread
  "What `off-loop's thread runs: F over ARGS, its answer or its refusal
  given on CH."
  [[ch f args]]
  # A word nobody has taken yet is dropped, never waited on.
  (defn said [word] (when (< (ev/count ch) 8) (ev/give ch [:said word])))
  (ev/give ch (with-dyns [:off-loop/said said] (try [:done (f ;args)] ([e] [:failed (string e)])))))

(defn off-loop
  "F over ARGS on an OS thread of its own: its answer, or its refusal raised
  here, while this process's event loop goes on.  The thread works on copies
  of F, of all F reaches and of ARGS, so F is a function that changes
  nothing here; what it passes `off-loop-said' is given to SAID here."
  [f args &opt said]
  (def ch (ev/thread-chan 16))
  (ev/thread on-thread [ch f args] :n)
  (var out nil)
  (while (nil? out)
    (def [kind value] (ev/take ch))
    (if (= kind :said) (when said (said value)) (set out [kind value])))
  (if (= :failed (out 0)) (error (out 1)) (out 1)))

(defn off-loop-said
  "Under `off-loop', tell the caller's loop WORD, how far the work is."
  [word]
  (when-let [f (dyn :off-loop/said)] (f word)))

# Archives (.tar.gz, .zip), read and written in this process: archive.janet,
# which only a release's lay-out and a profile's export and import reach,
# rides a slot.
(def- archive-slot
  (slot/declare "./archive" ['read-archive 'extract 'unpack 'pack 'making 'sweep 'copy-tree]))

(defn archive
  "archive.janet's SYM (`read-archive`, `extract`, `unpack`, `pack`,
  `making`, `sweep`, `copy-tree`), the module unpacked the first time."
  [sym]
  (slot/resolve archive-slot sym))

(defn copy-tree
  "Copy FROM to TO as `cp -a' does, in this process (archive.janet's
  copy-tree, which says how).  => TO."
  [from to]
  ((archive 'copy-tree) from to))

(def http-reasons
  "The names of the HTTP statuses, by number."
  {101 "Switching Protocols" 200 "OK" 204 "No Content" 302 "Found" 304 "Not Modified"
   400 "Bad Request" 401 "Unauthorized" 402 "Payment Required" 403 "Forbidden" 404 "Not Found"
   405 "Method Not Allowed" 408 "Request Timeout" 409 "Conflict" 413 "Payload Too Large"
   415 "Unsupported Media Type" 422 "Unprocessable Content" 429 "Too Many Requests"
   500 "Internal Server Error" 502 "Bad Gateway" 503 "Service Unavailable" 504 "Gateway Timeout"})

(defn xml-escaped "TEXT as XML or HTML character data." [text]
  (->> (string text)
       (string/replace-all "&" "&amp;") (string/replace-all "<" "&lt;")
       (string/replace-all ">" "&gt;") (string/replace-all "\"" "&quot;")))

(defn xml-unescaped
  "TEXT with xml-escaped's references read back, and a character's by its
  number (&#8212;) unless it is a control's."
  [text]
  (->> (string text)
       (peg/replace-all '(* "&#" (+ (* (set "xX") (number :h+ 16)) (number :d+)) ";")
                        (fn [ref cp] (if (or (<= 32 cp 126) (<= 0xA0 cp 0xD7FF) (<= 0xE000 cp 0x10FFFF)) (utf8-encode cp) ref)))
       string
       (string/replace-all "&lt;" "<") (string/replace-all "&gt;" ">")
       (string/replace-all "&quot;" "\"") (string/replace-all "&amp;" "&")))

(defn iso-epoch
  "The epoch second an ISO-8601 UTC stamp names, or nil."
  [iso]
  (when-let [m (and (string? iso) (peg/match ~(* (<- (4 :d)) "-" (<- (2 :d)) "-" (<- (2 :d))
                                                 "T" (<- (2 :d)) ":" (<- (2 :d)) (? (* ":" (<- (2 :d))))) iso))]
    (def [y mo d h mi s] (map scan-number m))
    (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds (or s 0)} false)))
