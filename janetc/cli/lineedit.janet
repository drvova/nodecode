# The editing core of the janet CLI's line editor, after Janet's src/mainclient/shell.c. It is
# pure: an editor state (a table) is fed one input byte at a time and reports what the terminal
# driver in janet.janet has to do, so test/lineedit.janet can drive it with key sequences and
# no terminal. The driver owns raw mode, reading bytes and writing render's output.

(def line-max "shell.c's JANET_LINE_MAX: a line holds at most line-max - 1 bytes." 1024)
(def history-max "shell.c's JANET_HISTORY_MAX." 100)
(def match-max "shell.c's JANET_MATCH_MAX." 256)

(defn new-history [] @[])

(defn new-state
  "A state for one line read. Pushes the empty current line onto history (shell.c's
  addhistory); the history array is shared across reads."
  [history]
  (array/insert history 0 "")
  (when (> (length history) history-max) (array/pop history))
  @{:buf "" :pos 0 :history history :hi 0 :esc nil})

(defn- space? [c] (or (= c 32) (and (>= c 9) (<= c 13))))

(defn symbol-char?
  "is_symbol_char_gen in shell.c."
  [c]
  (and c
       (or (>= c 0x80)
           (and (>= c (chr "a")) (<= c (chr "z")))
           (and (>= c (chr "A")) (<= c (chr "Z")))
           (and (>= c (chr "0")) (<= c (chr "9")))
           (truthy? (string/find (string/from-bytes c) "!$%&*+-./:<?=>@^_")))))

(defn- insert [st c]
  (def {:buf buf :pos pos} st)
  (when (< (length buf) (- line-max 1))
    (put st :buf (string (string/slice buf 0 pos) (string/from-bytes c) (string/slice buf pos)))
    (put st :pos (+ pos 1))))

(defn- delete-range [st from to]
  (def buf (st :buf))
  (put st :buf (string (string/slice buf 0 from) (string/slice buf to))))

(defn- kleft [st] (when (> (st :pos) 0) (put st :pos (- (st :pos) 1))))
(defn- kright [st] (when (< (st :pos) (length (st :buf))) (put st :pos (+ (st :pos) 1))))
(defn- word-left [st]
  (def buf (st :buf))
  (var p (st :pos))
  (while (and (> p 0) (space? (buf (- p 1)))) (-- p))
  (while (and (> p 0) (not (space? (buf (- p 1))))) (-- p))
  p)
(defn- word-right [st]
  (def buf (st :buf))
  (def n (length buf))
  (var p (st :pos))
  (while (and (< p n) (space? (buf p))) (++ p))
  (while (and (< p n) (not (space? (buf p)))) (++ p))
  p)
(defn- kleftw [st] (put st :pos (word-left st)))
(defn- krightw [st] (put st :pos (word-right st)))
(defn- kbackspace [st]
  (when (> (st :pos) 0)
    (delete-range st (- (st :pos) 1) (st :pos))
    (put st :pos (- (st :pos) 1))))
(defn- kdelete [st]
  (when (< (st :pos) (length (st :buf))) (delete-range st (st :pos) (+ (st :pos) 1))))
(defn- kbackspacew [st]
  (def p (word-left st))
  (delete-range st p (st :pos))
  (put st :pos p))
(defn- kdeletew [st] (delete-range st (st :pos) (word-right st)))

(defn- historymove
  "shell.c's historymove: the current text is kept in its history slot while browsing."
  [st delta]
  (def h (st :history))
  (when (> (length h) 1)
    (put h (st :hi) (st :buf))
    (put st :hi (max 0 (min (- (length h) 1) (+ (st :hi) delta))))
    (def line (h (st :hi)))
    (put st :buf (if (> (length line) (- line-max 1)) (string/slice line 0 (- line-max 1)) line))
    (put st :pos (length (st :buf)))))

(defn finish
  "shell.c's replacehistory, after enter: an empty line or a repeat of the previous entry
  is dropped from history, any other line replaces the current slot."
  [st]
  (def h (st :history))
  (def buf (st :buf))
  (if (or (= buf "") (and (> (length h) 1) (= buf (h 1))))
    (array/remove h 0)
    (put h 0 buf)))

(defn abandon
  "After a line ends without enter (end of input, ctrl-c, ctrl-q): its empty history slot
  is dropped. (shell.c leaves it, so an empty entry shows up when browsing.)"
  [st]
  (array/remove (st :history) 0))

(defn- escape
  "Feeds one byte of an escape sequence (after ESC); esc holds the bytes read so far."
  [st esc c]
  (put st :esc nil)
  (def n (length esc))
  (cond
    (= n 0)
    (case c
      (chr "[") (put st :esc @[c])
      (chr "O") (put st :esc @[c])
      (chr "d") (kdeletew st)
      (chr "b") (kleftw st)
      (chr "f") (krightw st)
      (chr ",") (historymove st history-max)
      (chr ".") (historymove st (- history-max))
      127 (kbackspacew st))
    (= (esc 0) (chr "O"))
    (case c
      (chr "H") (put st :pos 0)
      (chr "F") (put st :pos (length (st :buf))))
    (= n 1)
    (if (and (>= c (chr "0")) (<= c (chr "9")))
      (put st :esc @[;esc c])
      (case c
        (chr "A") (historymove st 1)
        (chr "B") (historymove st -1)
        (chr "C") (kright st)
        (chr "D") (kleft st)
        (chr "H") (put st :pos 0)
        (chr "F") (put st :pos (length (st :buf)))))
    (= n 2)
    (cond
      (= c (chr "~"))
      (case (esc 1)
        (chr "1") (put st :pos 0)
        (chr "3") (kdelete st)
        (chr "4") (put st :pos (length (st :buf))))
      (= c (chr ";")) (put st :esc @[;esc c]))
    (= n 3) (put st :esc @[;esc c])
    (= n 4)
    (when (= (esc 3) (chr "5"))
      (case c
        (chr "C") (krightw st)
        (chr "D") (kleftw st))))
  nil)

(defn- dispatch [st c]
  (if-let [esc (st :esc)]
    (escape st esc c)
    (case c
      1 (do (put st :pos 0) nil)
      2 (kleft st)
      3 :interrupt
      17 :cancel
      4 (if (= (st :buf) "") :eof (kdelete st))
      5 (do (put st :pos (length (st :buf))) nil)
      6 (kright st)
      7 :doc
      127 (kbackspace st)
      8 (kbackspace st)
      9 :complete
      11 (do (put st :buf (string/slice (st :buf) 0 (st :pos))) nil)
      12 :clear
      13 :done
      14 (historymove st -1)
      16 (historymove st 1)
      21 (do (put st :buf (string/slice (st :buf) (st :pos))) (put st :pos 0) nil)
      23 (kbackspacew st)
      26 :stop
      27 (do (put st :esc @[]) nil)
      (do (when (>= c 0x20) (insert st c)) nil))))

(defn feed
  "Feeds one input byte to the editor. Returns nil to keep reading (the line may need
  redrawing), or what the driver must do: :done (enter), :eof (ctrl-d on an empty line),
  :cancel (ctrl-q), :interrupt (ctrl-c), :stop (ctrl-z), :clear (ctrl-l, clear the screen),
  :complete (tab) or :doc (ctrl-g)."
  [st c]
  (def r (dispatch st c))
  (if (keyword? r) r nil))

(defn feed-all
  "Feeds the bytes of keys in order and returns the first action other than nil, or nil.
  Bytes after that action are ignored."
  [st keys]
  (var result nil)
  (each c keys
    (unless result (set result (feed st c))))
  result)

(defn symprefix
  "shell.c's get_symprefix: the symbol characters just before the cursor."
  [st]
  (def buf (st :buf))
  (var i (st :pos))
  (while (and (> i 0) (symbol-char? (buf (- i 1)))) (-- i))
  (string/slice buf i (st :pos)))

(def- specials ["break" "def" "do" "fn" "if" "quasiquote" "quote" "set" "splice" "unquote" "var"])

(defn find-matches
  "The symbols of env and its prototypes, and the special forms, that start with prefix:
  sorted, without repeats, at most match-max of them (shell.c's find_matches and
  check_specials), with the symbols of extra (janetc's builtins, which its root-env does
  not hold)."
  [prefix env &opt extra]
  (def seen @{})
  (var e env)
  (while e
    (eachk k e
      (when (and (symbol? k) (string/has-prefix? prefix k)) (put seen (string k) true)))
    (set e (table/getproto e)))
  (each s (or extra []) (when (string/has-prefix? prefix s) (put seen (string s) true)))
  (each s specials (when (string/has-prefix? prefix s) (put seen s true)))
  (def all (sort (keys seen)))
  (if (> (length all) match-max) (array/slice all 0 match-max) all))

(defn- common-prefix [ms]
  (if (empty? ms) ""
    (do
      (var n (length (ms 0)))
      (each m ms
        (var i 0)
        (while (and (< i n) (< i (length m)) (= (m i) ((ms 0) i))) (++ i))
        (set n i))
      (string/slice (ms 0) 0 n))))

(defn complete
  "Tab, as shell.c's kshowcomp: moves to the end of the symbol under the cursor and inserts
  the longest common prefix of its completions. Returns the completions to list below the
  line, or nil when there is nothing to list: fewer than two, or the prefix grew and no list
  is showing (showing is true while an earlier list is on screen). Without env, inserts two
  spaces."
  [st env &opt showing extra]
  (if (nil? env)
    (do (insert st 32) (insert st 32) nil)
    (do
      (def buf (st :buf))
      (while (symbol-char? (get buf (st :pos))) (put st :pos (+ (st :pos) 1)))
      (def prefix (symprefix st))
      (unless (= prefix "")
        (def ms (find-matches prefix env extra))
        (def lcp (common-prefix ms))
        (for i (length prefix) (length lcp) (insert st (lcp i)))
        (when (and (or showing (= (length prefix) (length lcp))) (>= (length ms) 2))
          ms)))))

(defn format-matches
  "The completion list as kshowcomp prints it: rows of columns maxlen + 4 wide, each row
  after a newline. Returns the text and its number of rows."
  [ms cols]
  (def width (+ 4 (max ;(map length ms))))
  (def per-row (max 1 (div cols width)))
  (def b @"")
  (var rows 0)
  (eachp [i m] ms
    (when (= 0 (% i per-row)) (buffer/push b "\n") (++ rows))
    (buffer/push b m (string/repeat " " (- width (length m)))))
  [(string b) rows])

(defn- plen [prompt cols]
  (var p (length prompt))
  (while (and (> p 0) (> (+ p 16) cols)) (-- p))
  p)

(defn render
  "shell.c's refresh: the bytes that redraw prompt and line on a cols-wide terminal, with
  the prompt truncated and the line scrolled so the cursor stays on screen."
  [prompt st cols]
  (def p (plen prompt cols))
  (var buf (st :buf))
  (var pos (st :pos))
  (while (>= (+ p pos) cols)
    (set buf (string/slice buf 1))
    (-- pos))
  (when (> (+ p (length buf)) cols) (set buf (string/slice buf 0 (- cols p))))
  (string "\r" (string/slice prompt 0 p) buf "\e[0K\r"
          (if (> (+ pos p) 0) (string "\e[" (+ pos p) "C") "")))

(defn editing-supported?
  "shell.c's checktermsupport: TERM unset or not one of linenoise's unsupported terminals."
  [term]
  (not (index-of term ["cons25" "dumb" "emacs"])))
