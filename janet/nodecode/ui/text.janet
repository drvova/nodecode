# text.janet -- text as a terminal paints it: display width, cuts, pads,
# word wrap, and styled segments.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  Text is UTF-8
# bytes; every offset here is a byte offset standing on a codepoint
# boundary.  Width is term/width's table, the one the cell painter lays a
# row out by, so text is never measured wider or narrower than it paints.
# A control codepoint is shown as its Control Picture (one column), so a
# stray byte can never move the cursor.
#
#   (display-text s)          s, controls pictured
#   (char-width-at s i)       [columns bytes] of the character at byte i
#   (display-width s)         columns s paints
#   (expand-tabs s stop tabs) s with its tabs widened to STOP-column stops
#   (take-prefix s n)         the longest prefix of s fitting n columns
#   (clip s n)                s in n columns, an … at the cut
#   (clip-at-word s n)        s in n columns, cut back to a word's start
#   (clip-tail s n &opt w)    s's last n columns, an … leading at the cut
#                             (w: forward to a word's start)
#   (clip-path p n)           a path in n columns: its head, an …, whole
#                             trailing folders
#   (pad s n &opt align)      s padded with spaces to n columns
#   (spaces n)                n spaces
#   (break-fragments s w cw)  [start end] byte ranges of a greedy word wrap
#   (wrap s w)                s's wrapped lines, trailing blanks trimmed
#   (cap-lines lines most w)  at most MOST lines, the last marked … when cut
#   (strip-escapes s)         s without its SGR / OSC escape sequences
#   (put-at-column s c g)     painted s with column c's character g
#   (settled-length s)        bytes of s that end on a whole grapheme so far
#
# A segment is a table with a :text and whatever style keys its renderer
# reads; these functions keep those keys as they are:
#
#   (segs-text segs) (segs-width segs) (clip-segs segs w &named mark)
#   (wrap-segs segs w)        rows of segments, a greedy word wrap

(import ../term/width)

# ------------------------------------------------------------ controls

(defn control-at
  "The byte length of the control codepoint at I of TEXT, or nil: C0 minus
  tab, DEL, and C1 (U+0080-U+009F, two bytes)."
  [text i]
  (def b (in text i))
  (cond (and (< b 32) (not= b 9)) 1
        (= b 127) 1
        (and (= b 0xC2) (< (inc i) (length text)) (<= 0x80 (in text (inc i)) 0x9F)) 2))

(defn display-text
  "TEXT with every control codepoint replaced by its Control Picture: U+2400+
  code for C0, U+2421 for DEL, U+2426 for C1."
  [text]
  (var any false)
  (loop [i :range [0 (length text)] :until any]
    (when (control-at text i) (set any true)))
  (if (not any)
    text
    (let [out @""]
      (var i 0)
      (while (< i (length text))
        (def n (control-at text i))
        (def b (in text i))
        (cond (nil? n) (do (buffer/push-byte out b) (++ i))
              (= n 2) (do (buffer/push out "␦") (+= i 2))
              (= b 127) (do (buffer/push out "␡") (++ i))
              (do (buffer/push out (width/encode (+ 0x2400 b))) (++ i))))
      (string out))))

(defn clipboard-text
  "TEXT as a copy holds it: tabs and newlines as they are (a CR, or CR LF, a
  newline), every other control its picture, as on the screen -- pasted at a
  shell, an ESC [201~ would end the paste and run the lines after it."
  [text]
  (def lines (string/split "\n" (string/replace-all "\r" "\n" (string/replace-all "\r\n" "\n" text))))
  (string/join (map display-text lines) "\n"))

# ------------------------------------------------------------ measure

(defn char-width-at
  "[columns bytes] of the character at byte I of TEXT, as painted: a control
  codepoint is 1 column, its picture; a flag, an emoji sequence or a letter
  with its accents one glyph (term/width glyph-at)."
  [text i]
  # Plain ASCII, most of any text, is its own byte and column: before a byte
  # under 0xCC no mark rides on it.
  (if (and (<= 32 (in text i) 126) (< (get text (inc i) 0) 0xCC))
    [1 1]
    (if-let [n (control-at text i)]
      [1 n]
      (width/glyph-at text i))))

(def- ascii-end "Where the printable ASCII from here on ends." (peg/compile ~(* (any (range " ~")) ($))))

(defn display-width
  "Columns TEXT occupies as painted."
  [text]
  (var w 0) (var i 0)
  (def n (length text))
  (while (< i n)
    (if (<= 32 (in text i) 126)
      (let [[end] (peg/match ascii-end text i)] (+= w (- end i)) (set i end))
      (let [[c len] (char-width-at text i)] (+= w c) (+= i len))))
  w)

(def code-tab-stop "The columns between the tab stops of code in a prompt." 4)

(defn- tab-columns "Columns a tab takes at column COL, to the next multiple of STOP." [col stop]
  (- stop (% col stop)))

(defn expand-tabs
  "TEXT with each tab widened with spaces to the next multiple of STOP
  columns, counted from the start of its line, as a terminal shows it.
  Each tab's blanks are added to TABS, an array, as [start end] bytes."
  [text stop &opt tabs]
  (if (not (string/find "\t" text))
    text
    (let [out @""]
      (var col 0) (var i 0)
      (while (< i (length text))
        (def b (in text i))
        (cond (= b 9) (let [n (tab-columns col stop) at (length out)]
                        (buffer/push out (string/repeat " " n)) (+= col n) (++ i)
                        (when tabs (array/push tabs [at (+ at n)])))
              (= b 10) (do (buffer/push-byte out b) (set col 0) (++ i))
              (let [[c len] (char-width-at text i)]
                (buffer/push out (string/slice text i (+ i len))) (+= col c) (+= i len))))
      (string out))))

(defn longest-word-width
  "Columns of the widest run TEXT has no break in: its words, parted at
  blanks, a wide (CJK) character a word of its own -- such a sentence
  breaks between any two."
  [text]
  (var most 0) (var run 0) (var i 0)
  (def n (length text))
  (while (< i n)
    (def [c len] (char-width-at text i))
    (cond (= 32 (in text i)) (set run 0)
          (> c 1) (do (set run 0) (set most (max most c)))
          (do (+= run c) (set most (max most run))))
    (+= i len))
  most)

(defn take-prefix
  "The longest prefix of TEXT whose display width fits BUDGET."
  [text budget]
  (var w 0) (var i 0) (var cut nil)
  (def n (length text))
  (while (and (< i n) (nil? cut))
    (def [c len] (char-width-at text i))
    (+= w c)
    (if (> w budget) (set cut i) (+= i len)))
  (if cut (string/slice text 0 cut) text))

(defn settled-length
  "How many bytes of TEXT, still arriving, end on a whole grapheme so far:
  TEXT less a trailing incomplete UTF-8 codepoint, a trailing ZWJ (U+200D,
  waiting for what it joins) and the unpaired last of a run of regional
  indicators (U+1F1E6-U+1F1FF, half a flag)."
  [text]
  (var n (length text))
  # an incomplete codepoint: back over continuation bytes to the lead
  (var i (dec n))
  (while (and (>= i 0) (> i (- n 4)) (= 0x80 (band (in text i) 0xC0))) (-- i))
  (when (>= i 0)
    (def b (in text i))
    (def need (cond (= 0xC0 (band b 0xE0)) 2 (= 0xE0 (band b 0xF0)) 3 (= 0xF0 (band b 0xF8)) 4 1))
    (when (< (- n i) need) (set n i)))
  (defn suffix? [at bs] (and (>= at (length bs)) (deep= bs (string/slice text (- at (length bs)) at))))
  (when (suffix? n "\u200D") (-= n 3))
  (defn indicator-before? [at]
    (and (>= at 4) (= 0xF0 (in text (- at 4))) (= 0x9F (in text (- at 3))) (= 0x87 (in text (- at 2)))
         (<= 0xA6 (in text (- at 1)) 0xBF)))
  (var run 0)
  (while (indicator-before? (- n (* 4 run))) (++ run))
  (when (odd? run) (-= n 4))
  n)

(defn spaces "COUNT spaces (none for a count under one)." [n] (string/repeat " " (max 0 n)))

(defn clip "TEXT in at most MAX-WIDTH columns, an … at the cut." [text max-width]
  (cond
    (<= (display-width text) (max 0 max-width))
    text
    # Only trailing blanks cut: no words lost, so no mark.
    (<= (display-width (string/trimr text)) (max 0 max-width))
    (string/trimr text)
    (let [budget (dec max-width)]
      # No blank before the mark: "claude-sonnet…", not "claude-sonnet …".
      (if (pos? budget) (string (string/trimr (take-prefix text budget)) "…") ""))))

(defn clip-tail
  "The last WIDTH columns of TEXT, an … leading when it was cut; AT-WORD,
  forward to a word's start."
  [text w &opt at-word]
  (if (<= (display-width text) w) text
    (let [cs (width/glyphs text)
          kept @[]]
      (var used 0)
      (var i (dec (length cs)))
      (while (and (>= i 0) (<= (+ used (display-width (cs i))) (max 0 (dec w))))
        (array/insert kept 0 (cs i))
        (+= used (display-width (cs i)))
        (-- i))
      (when (and at-word (>= i 0) (not= " " (cs i)))
        (when-let [blank (index-of " " kept)]
          (array/remove kept 0 (inc blank))))
      (string "…" (string/triml (string/join kept ""))))))

(defn clip-path
  "PATH in WIDTH columns: its head, an … and whole trailing folders.  A
  file's name too long for the room alone keeps its start and its end
  (`…/alpha-be…kappa-2.md'), so the name and its extension still show.
  A relative path's head is its leading `../' and `./' steps, which say
  where it starts (`../../…/home/fakeagent'); steps so many they leave
  a folder little room give way to their first (`../…/exp-test-dir/'),
  else to the … alone."
  [path width]
  (defn middle [name w]
    (def front (div (dec w) 2))
    (string (take-prefix name front) (clip-tail name (- w front))))
  (if (<= (display-width path) width) path
    # Windows paths cut at their own separator.
    (let [sep (if (and (string/find "\\" path) (not (string/find "/" path))) "\\" "/")
          head (cond (string/has-prefix? (string "~" sep) path) (string "~" sep)
                     (string/has-prefix? sep path) sep
                     (peg/match ~(* :a ":" ,sep) path) (string/slice path 0 3)
                     (or (get (peg/match ~(<- (some (* (+ ".." ".") ,sep))) path) 0) ""))
          parts (reverse (string/split sep (string/slice path (length head))))]
      # The trailing folders whole that fit beside HEAD (its own steps among
      # the folders it stands for when shorter than the path's).
      (defn trailing [head]
        (def room (- width (display-width head) 2))
        (def kept @[])
        (var used 0)
        (var stop false)
        (each p parts
          (unless stop
            (def w (+ (display-width p) (if (empty? kept) 0 1)))
            (if (<= (+ used w) room) (do (array/insert kept 0 p) (+= used w)) (set stop true))))
        (when (some |(not (empty? $)) kept) (string head "…" sep (string/join kept sep))))
      (def room (- width (display-width head) 2))
      # A lone name under the head has no folders an `…/' could stand
      # for: it keeps its start and end after the head (`~/.no…ode').
      (def own (- width (display-width head)))
      (def steps (peg/match ~(<- (* (+ ".." ".") ,sep)) head))
      # Steps wider than half the room would leave the folders little.
      (def many-steps (and steps (> (display-width head) (div width 2))))
      (or (unless many-steps (trailing head))
          (cond many-steps nil
                (and (= 1 (length parts)) (>= own 5)) (string head (middle (first parts) own))
                (and (> (length parts) 1) (>= room 5) (not steps)) (string head "…" sep (middle (first parts) room)))
          (when steps (or (trailing (first steps)) (trailing "")))
          (clip path width)))))

(defn pad
  "TEXT clipped (an … at the cut) and padded with spaces to exactly WIDTH
  columns; ALIGN is :left (the default), :right or :center."
  [text width &opt align]
  (def t (clip text width))
  (def room (- width (display-width t)))
  (case align
    :right (string (spaces room) t)
    :center (let [l (div room 2)] (string (spaces l) t (spaces (- room l))))
    (string t (spaces room))))

# ------------------------------------------------------------ wrap

(def- row-start-banned
  "Characters a broken row never starts on: the , - / _ . or = a soft break
  falls after, a colon (`https' `://'), and the closing CJK punctuation
  (。，、）」 and kin) that stays with the character before it."
  (let [t @{}]
    (each c (string/bytes ",-/_.=:") (put t (string/from-bytes c) true))
    (each c ["、" "。" "，" "．" "：" "；" "？" "！" "）" "］" "｝" "」" "』" "】" "〕" "〉" "》" "〗" "’" "”" "・"]
      (put t c true))
    t))

(def- row-end-banned
  "The opening CJK punctuation (（「『【 and kin) a broken row never ends
  on: it stays with the character after it."
  (tabseq [c :in ["（" "［" "｛" "「" "『" "【" "〔" "〈" "《" "〖" "‘" "“"]] c true))

(def- phrase-start
  "What every phrase `phrase-holds' keeps opens on or holds: a bracket, or
  a placeholder's first two capitals."
  (peg/compile ~(+ (set "[(") (* (range "AZ") (range "AZ" "09" "__")))))

(defn- phrase-holds
  "TEXT's phrases a row keeps whole, as [glued breaks] for break-fragments:
  GLUED the spaces inside them, BREAKS the offsets just past a `|' a row
  may end on.  A choice list in brackets (`[switch NAME|fresh]') breaks
  after its `|'s, never inside one choice; a short parenthesis (`(ZDR:
  enterprise only)') and a word with the capitals' placeholder it takes
  (`switch NAME', `rename NAME NEW') stay on one row.  Each is held only
  while it is at most WIDE columns: a longer one wraps as words do."
  [text wide]
  (def len (length text))
  (def glued @{})
  (def breaks @{})
  (defn fits? [s e] (<= (display-width (string/slice text s e)) wide))
  (defn glue-inside [s e]
    # The spaces between S and E, not those at either end.
    (var s s) (var e e)
    (while (and (< s e) (= 32 (in text s))) (++ s))
    (while (and (> e s) (= 32 (in text (dec e)))) (-- e))
    (when (fits? s e)
      (for i s e (when (= 32 (in text i)) (put glued i true)))))
  (defn choices [o c]
    (def pipes (seq [i :range [(inc o) c] :when (= 124 (in text i))] i))
    (unless (empty? pipes)
      (var from (inc o))
      (each p pipes
        (glue-inside from p)
        (set from (inc p))
        (if (= 32 (in text (dec p)))
          (put glued (dec p) true)
          (unless (= 32 (get text (inc p))) (put breaks (inc p) true))))
      (glue-inside from c)))
  (def opens @[])
  (for i 0 len
    (case (in text i)
      91 (array/push opens i)
      40 (array/push opens i)
      93 (when-let [o (array/pop opens)] (when (= 91 (in text o)) (choices o i)))
      41 (when-let [o (array/pop opens)]
           (when (and (= 40 (in text o)) (fits? o (inc i)))
             (glue-inside (inc o) i)))))
  # A placeholder: capitals (digits or _ past the first), two or more, a
  # word's start, not run on into lower case.
  (defn upper? [c] (and c (<= 65 c 90)))
  (defn placeholder? [s]
    (var e s)
    (while (and (< e len) (let [c (in text e)] (or (upper? c) (<= 48 c 57) (= c 95)))) (++ e))
    (and (upper? (get text s)) (>= (- e s) 2)
         (not (let [c (get text e)] (and c (<= 97 c 122))))))
  (defn word-end [s] (var e s) (while (and (< e len) (not= 32 (in text e))) (++ e)) e)
  (var s 0)
  (while (< s len)
    (if (= 32 (in text s))
      (++ s)
      (let [e (word-end s)
            w (string/slice text s e)
            lead (or (string/find "-" w) (string/find "/" w))]
        # A verb (lower case, or an option's -- or a command's /) and the
        # placeholders right after it.
        (var last-end e)
        (when (and (or (peg/find '(range "az") w) (= lead 0))
                   (not (string/check-set ",;:.!?" (string/slice w -2))))
          (while (and (< last-end len) (= 32 (in text last-end)) (placeholder? (inc last-end)))
            (set last-end (word-end (inc last-end)))))
        (when (and (> last-end e) (fits? s last-end))
          (for i e last-end (when (= 32 (in text i)) (put glued i true))))
        (set s e))))
  [glued breaks])

(defn break-fragments
  "Split TEXT (one logical line) into [start end] byte fragments: FIRST-WIDTH
  columns for the first, CONT-WIDTH for the rest; a row a word fills to
  its last column ends on it, the blank after it between the fragments
  (unless LITERAL).  HIDDEN, an indexed
  collection of booleans over TEXT's bytes, marks bytes never painted
  (Markdown's markers); SOFT breaks a word wider than the row after its last
  , - / _ or . (never its opening ones) instead of where the row runs out.  Greedy and word-aware; a
  word wider than any row is the one hard break, begun on the row it
  reaches; empty text yields one empty fragment.  FROM, a fragment's start an earlier break found, resumes there:
  the fragments from it on, as the whole text's would be (the wrap is
  greedy, each fragment starting where the last ended).  GLUED, a table of
  byte offsets, names spaces that hold their neighbours together (a paste
  marker's): never a break there.  The phrases `phrase-holds' finds stay
  whole too, unless LITERAL (typed text, rewrapped as it is typed).  TABS,
  the columns between tab stops counted from each row's start: a tab takes
  the columns `expand-tabs' gives it there and a row may break after it.
  MOST stops after that many fragments."
  [text first-width cont-width &named hidden soft from glued literal tabs most]
  (def len (length text))
  (defn shown? [i] (not (and hidden (get hidden i))))
  (def [held breaks] (if (or literal (not (peg/find phrase-start text))) [nil nil]
                         (phrase-holds text (min 24 (math/floor (/ cont-width 2))))))
  (defn tab? [at] (and tabs (= (in text at) 9)))
  (defn break-space? [at]
    (and (or (= (in text at) 32) (tab? at)) (shown? at) (not (and glued (get glued at))) (not (and held (get held at)))))
  # Between a wide (CJK) character and its neighbour a row may break, as
  # at a blank (longest-word-width counts each a word of its own): never
  # before the closing punctuation that stays with what it closes, nor
  # after an opening one.  PREV is the character before AT.
  (defn wide-break? [prev at]
    (and (< at len) (or (>= (in text prev) 0x80) (>= (in text at) 0x80)) (shown? prev) (shown? at)
         (not= 32 (in text prev)) (not= 32 (in text at))
         (let [[pc pn] (char-width-at text prev) [c n] (char-width-at text at)]
           (and (or (> pc 1) (> c 1))
                (not (get row-start-banned (string/slice text at (+ at n))))
                (not (get row-end-banned (string/slice text prev (+ prev pn))))))))
  (if (zero? len)
    @[[0 0]]
    (let [out @[]]
      (var start (or from 0))
      (var width (max 1 (if (pos? start) cont-width first-width)))
      (while (and (< start len) (not= most (length out)))
        (var fw 0) (var index start) (var break-end nil) (var break-fw 0) (var stop false)
        # A blank the row has no room for, right after a word that fills
        # it, is the break: the row ends on that word and the blank is
        # taken out between the rows (typed text keeps it on the row, where
        # the caret stands after it).
        (var skip 0)
        (while (and (< index len) (not stop))
          (def [c n] (char-width-at text index))
          (def delta (cond (not (shown? index)) 0 (tab? index) (tab-columns fw tabs) c))
          (if (and (pos? fw) (> (+ fw delta) width))
            (do (set stop true)
              (when (and (not literal) (break-space? index))
                (set break-end index) (set break-fw fw) (set skip n)))
            (do (+= fw delta)
              (def at index)
              (+= index n)
              (when (or (break-space? at) (and breaks (get breaks index)) (wide-break? at index))
                (set break-end index) (set break-fw fw)))))
        # A word wider than any row is broken where it starts: on this row,
        # after the words before it, never leaving them (a list's bullet)
        # alone on a row above it -- unless the row has only a sliver left
        # for it (under eight columns, or a third of a narrower row), where
        # it starts the next row: `the word' `Supercali…', not `the word S'.
        (defn wider-than-rows? [from]
          (var w 0) (var at from)
          (while (and (< at len) (<= w cont-width) (not (break-space? at))
                      (not (and breaks (> at from) (get breaks at))))
            (def [c n] (char-width-at text at))
            (when (shown? at) (+= w c))
            (+= at n))
          (> w cont-width))
        (def least (min 8 (math/floor (/ width 3))))
        (def marker-only (and break-end (let [t (string/trim (string/slice text start break-end) " ")]
                                          (and (<= (display-width t) 3) (not (string/find " " t))))))
        # A URL begun on the row keeps its scheme and host together there
        # (`https://docs.example.org/'), never the scheme alone at the row's
        # end -- unless they are wider than any row, where moving them down
        # would only leave the row's words (a bullet) alone above them: the
        # URL starts there and may break after its scheme.
        # URL: [the scheme's end, the host's] when the next word is one.
        (def url (and break-end
                      (peg/match ~(* (some (+ (range "az" "AZ" "09") (set "+.-"))) "://" ($)
                                     (any (if-not (set "/ ") 1)) (? "/") ($))
                                 text break-end)))
        (def wide-host (and url (> (display-width (string/slice text break-end (url 1))) cont-width)))
        (def keep-word (and break-end (> break-end start) (< index len) (wider-than-rows? break-end)
                            (or marker-only (>= (- width break-fw) least))
                            (or (nil? url) wide-host (<= (display-width (string/slice text break-end (url 1))) (- width break-fw)))))
        # Never fewer than eight columns before a break inside a word, or a
        # third of a narrower row: `data-' `team' in eight, not `data-tea' `m'.
        (def floor-at (max (+ start least) (if keep-word (if (and url (not wide-host)) (url 0) break-end) 0)))
        # After , - / _ . or =, before ? or & (a URL's query), never between
        # the slashes of `://': within the last 32 columns, or anywhere past
        # FLOOR-AT when REACH is :row.  A break after a / or a : (a model's
        # provider, a host's port) whose rest of the word fits the next row
        # comes first: `vendor/' `model-name-5-5', `http://127.0.0.1:'
        # `44485', not `vendor/model-' `name-5-5'.
        # The columns of the word from AT on, counted to one past a row;
        # asked from the row's end back, each adds to the one before it.
        (var rest-from nil)
        (var rest-columns 0)
        (defn rest-width [at]
          (var w 0) (var i at)
          (while (and (< i len) (not= i rest-from) (not= 32 (in text i)) (<= w cont-width))
            (def [c n] (char-width-at text i))
            (when (shown? i) (+= w c))
            (+= i n))
          (when (= i rest-from) (+= w rest-columns))
          (set rest-from at)
          (set rest-columns (min w (inc cont-width))))
        # A break where the row runs out leaves at least four columns of
        # the word for the next row (on a row under twelve, a third of it):
        # `thin' `g' moves down as `th' `ing'; a soft break leaves less
        # only where no other is in the row: `valid 2026-' `12-20', not
        # `valid 2026-12-' `20', but `anthropic.' `com' over `anthropi' `c.com'.
        (def tail (min 4 least))
        # The row's last column is a candidate too: `https://example.com/'
        # fills a 20-column row, never `https://example.' `com/'.  A break
        # after = (a key's value: `CN=' `*.example.com') counts with / and
        # : when the rest fits the next row.
        # The word's opening punctuation (a path's leading `/', `~/', an
        # option's `--') is no piece of it: alone at the row's end it reads
        # as punctuation after the word before.
        (defn opening? [at]
          (var i (dec at))
          (while (and (> i start) (not= 32 (in text i)) (string/check-set "~,-/_.=" (string/from-bytes (in text i)))) (-- i))
          (= 32 (in text i)))
        (defn soft-at [&opt reach]
          (var found nil)
          (var short nil)
          (var strong nil)
          (var at index)
          (while (and (> at (if (= reach :row) floor-at (max floor-at (- index 32)))) (nil? strong))
            (def after (when (shown? (dec at)) (in text (dec at))))
            (def next (in text at))
            # The bytes of , - / _ . = and of ? &.
            (when (and (or (and after (index-of after [44 45 47 95 46 61])) (and (or (= next 63) (= next 38)) (shown? at)))
                       (not (and (= 47 (in text (dec at))) (= 47 next)))
                       (not (opening? at)))
              (if (>= (rest-width at) tail)
                (unless found (set found at))
                (unless short (set short at))))
            (when (and (or (= after 47) (= after 58) (= after 61)) (not= 47 next) (<= (rest-width at) cont-width))
              (set strong at))
            (-- at))
          (or strong found short))
        (defn hard-at []
          (var rest 0) (var at index)
          (while (and (< at len) (< rest tail) (not (= (in text at) 32)))
            (def [c n] (char-width-at text at))
            (when (shown? at) (+= rest c))
            (+= at n))
          (var end index)
          (when (and (pos? rest) (or (>= at len) (= (in text at) 32)))
            (var moved rest)
            (while (and (< moved tail) (> end (inc floor-at)))
              (set end (max floor-at (width/prev-boundary text end)))
              (when (shown? end) (+= moved (first (char-width-at text end))))))
          (if (> end floor-at) end index))
        (defn banned-at? [at]
          (and (< at len) (shown? at) (get row-start-banned (string/slice text at (+ at ((char-width-at text at) 1))))))
        # A break where the row runs out never starts the next row on a
        # hyphen, a slash or a full stop (`-antidis…', `。朋友'): a soft break
        # anywhere in the row takes its place, else the word begun on this
        # row goes down whole, else the character before it goes with it.
        (defn kept-at []
          (var end (hard-at))
          (if (banned-at? end)
            (or (and soft (soft-at :row))
                (and keep-word break-end)
                (do (var back end)
                  (while (and (> back (+ floor-at 1)) (banned-at? back))
                    (set back (max floor-at (width/prev-boundary text back))))
                  (if (and (> back floor-at) (not (banned-at? back))) back end)))
            end))
        (def end
          (cond (>= index len) len
                (and break-end (> break-end start) (not keep-word)) break-end
                (or (and soft (soft-at))
                    # A word that opens on such punctuation, with no break past
                    # it in this row, starts the next: `Visit' `/tmp/'.
                    (and soft keep-word (not marker-only) (opening? (inc break-end)) break-end)
                    (kept-at))))
        (array/push out [start end])
        (set start (if (= end break-end) (+ end skip) end))
        (set width (max 1 cont-width)))
      out)))

(defn wrap
  "TEXT broken at WIDTH columns, each line's trailing blanks trimmed, and the
  leading blanks of every line past the first.  HANG
  indents the lines past the first by that many columns (an item's words
  under its words, not under its marker); SOFT breaks a word wider than a
  row after a / , - _ or . (a path between its folders), as
  break-fragments does.  A ` · ' separator a break falls beside goes: the
  break parts the two facts, and a line ending on a bare `·' reads as one
  cut.  GLUED names spaces never broken at, as break-fragments takes it."
  [text width &named hang soft glued]
  (def hang (min (or hang 0) (dec width)))
  (def pad (spaces hang))
  (def fragments (break-fragments text width (- width hang) :soft soft :glued glued))
  # A row a break starts at a ` · ' does not show it: the row is measured
  # from the word after it, so it never holds the `·' alone, nor gives
  # its two columns away (`claude-sonnet-5-5', not `claude-sonnet-5-' `5').
  (var i 1)
  (while (< i (length fragments))
    (def at ((fragments i) 0))
    (when (string/has-prefix? "· " (string/slice text at))
      (array/remove fragments i (- (length fragments) i))
      (array/concat fragments (break-fragments text width (- width hang) :soft soft :glued glued :from (+ at (length "· ")))))
    (++ i))
  (seq [[i [s e]] :pairs fragments]
    (var line (string/trimr (string/slice text s e) " "))
    # A break at a ` · ' separator leaves it on neither row.
    (when (and (< (inc i) (length fragments)) (string/has-suffix? " ·" line))
      (set line (string/trimr (string/slice line 0 -3) " ")))
    (when (and (pos? i) (string/has-prefix? "· " (string/triml line " ")))
      (set line (string/slice (string/triml line " ") (length "· "))))
    # A row past the first starts at a word: the space a full row left
    # behind is not part of it (`weaknesses' `and', not ` and').
    (if (pos? i) (string pad (string/triml line " ")) line)))

(defn cap-lines
  "LINES, at most MOST of them, the last cut to WIDTH columns with an … when
  there were more."
  [lines most width]
  (def kept (array/slice lines 0 (min most (length lines))))
  (when (and (< most (length lines)) (pos? (length kept)))
    (put kept (dec (length kept)) (string (take-prefix (last kept) (dec width)) "…")))
  kept)

# ------------------------------------------------------------ escapes

(defn- escape-length
  "The byte length of the SGR / OSC escape sequence at I of ROW, or nil."
  [row i]
  (when (= 27 (in row i))
    (def n (length row))
    (def nb (get row (inc i)))
    (var j (+ i 2))
    (cond
      (= nb (chr "["))
      (do (while (and (< j n) (not (<= 64 (in row j) 126))) (++ j)) (- (inc j) i))
      (= nb (chr "]"))
      (do (while (and (< j n) (not= 7 (in row j)) (not (and (= 27 (in row j)) (= (chr "\\") (get row (inc j))))))
            (++ j))
          (- (if (and (< j n) (= 7 (in row j))) (inc j) (+ j 2)) i))
      2)))

(defn strip-escapes
  "ROW with its escape sequences removed: the characters a display column
  indexes, and what a copy carries."
  [row]
  (def out @"")
  (var i 0)
  (def n (length row))
  (while (< i n)
    (if-let [e (escape-length row i)]
      (+= i e)
      (do (buffer/push-byte out (in row i)) (++ i))))
  (string out))

(defn put-at-column
  "Painted ROW with the character at display column COL replaced by
  GLYPH, one column wide, in the style it stood in (a wide character
  gives way to GLYPH and a blank); a COL past ROW's last column puts
  GLYPH there after blanks (a row painted with no fill past its text)."
  [row col glyph]
  (def out @"")
  (var i 0)
  (var at 0)
  (def n (length row))
  (while (< i n)
    (if-let [e (escape-length row i)]
      (do (buffer/push out (string/slice row i (+ i e))) (+= i e))
      (let [[c len] (char-width-at row i)]
        (buffer/push out (if (= at col) (string glyph (spaces (dec c))) (string/slice row i (+ i len))))
        (+= at c) (+= i len))))
  (when (>= col at) (buffer/push out (spaces (- col at)) glyph))
  (string out))

# ------------------------------------------------------------ segments

(defn segs-text "The plain text SEGS paint." [segs] (string/join (map |($ :text) segs) ""))

(defn segs-width "Columns SEGS occupy." [segs] (sum (map |(display-width ($ :text)) segs)))

(defn clip-segs
  "SEGS when they fit WIDTH, else the longest prefix that does, MARK (an …)
  painted at the cut when it fits, in the style of the segment cut.
  TIGHT cuts where the room ends, never back to a word's start: a column
  follows, and the blanks a word's cut would leave before it say nothing.
  WORDS goes back to a word's start however much room that leaves (a
  heading names its section by whole words: `Judgments as…', not
  `Judgments as probabil…')."
  [segs width &named mark tight words]
  (cond
    (<= (segs-width segs) width)
    segs
    # Only trailing blanks cut (a padded label): no words lost, no mark.
    (and mark (<= (display-width (string/trimr (string/join (map |($ :text) segs)))) width))
    (clip-segs segs width)
    (let [mark (and mark (>= width (display-width mark)) mark)
          budget (max 0 (- width (if mark (display-width mark) 0)))
          kept @[]]
      (var used 0)
      (var done false)
      (each s segs
        (unless done
          (def w (display-width (s :text)))
          (if (<= (+ used w) budget)
            (do (array/push kept s) (+= used w))
            (do (var head (take-prefix (s :text) (- budget used)))
              # A cut through a word goes back to the word's start when
              # that keeps most of the room: "Start a fresh…", not "ses…".
              (when (and mark (not tight) (pos? (length head)) (< (length head) (length (s :text)))
                         (not= 32 (last head))
                         # A whole word followed by its punctuation is no cut through one.
                         (not (index-of ((s :text) (length head)) (string/bytes " ,.;:)!?"))))
                (when-let [sp (last (string/find-all " " head))]
                  (when (or (and words (pos? (+ used sp))) (>= (+ used (display-width (string/slice head 0 sp))) (* 0.6 budget)))
                    (set head (string/slice head 0 sp)))))
              (when (pos? (length head)) (array/push kept (merge s {:text head})))
              # The mark goes against the last word kept: a cut on a blank
              # left two spaces before it, and one just past a ` · ' left
              # the separator dangling with nothing after it.
              (when mark
                (defn bare [t] (var t (string/trimr t))
                  (while (string/has-suffix? "·" t) (set t (string/trimr (string/slice t 0 (- (length t) 2))))) t)
                (while (and (not (empty? kept)) (empty? (bare ((last kept) :text))))
                  (array/pop kept))
                (when-let [l (last kept)] (put kept (dec (length kept)) (merge l {:text (bare (l :text))}))))
              # A kept part already cut with its own mark (a name's
              # `…') says it once: `A very long…', not `A very long… …'.
              (when (and mark (not (when-let [l (last kept)] (string/has-suffix? "…" (l :text)))))
                # Against a word, a mark's leading blank goes: `or…', not `or …'
                # (its trailing blank still parts it from the next column).
                (array/push kept (merge s {:text (if (empty? kept) mark (string/triml mark)) :link nil})))
              (set done true)))))
      kept)))

(defn clip-at-word
  "TEXT in at most WIDTH columns, an … at the cut, which goes back to a
  word's start as clip-segs's does: `Markdown table, code…', not `code bloc…'."
  [text width]
  (segs-text (clip-segs [@{:text text}] width :mark "…")))

(defn slice-segs
  "The segments SEGS paint over bytes [FROM TO) of their joined text, each
  cut piece keeping its style."
  [segs from to]
  (def out @[])
  (var at 0)
  (each s segs
    (def t (s :text))
    (def end (+ at (length t)))
    (def a (max from at))
    (def b (min to end))
    (when (< a b)
      (array/push out (if (and (= a at) (= b end)) s (merge s {:text (string/slice t (- a at) (- b at))}))))
    (set at end))
  out)

(defn wrap-segs
  "SEGS word-wrapped at WIDTH columns: an array of rows, each an array of
  segments, the blanks a break falls on trimmed from the row's end and the
  next row's start.  A newline in a segment's text starts a new row."
  [segs width]
  (def rows @[])
  # Split at newlines first: each logical line wraps on its own.
  (def lines @[@[]])
  (each s segs
    (def parts (string/split "\n" (s :text)))
    (eachp [i p] parts
      (when (pos? i) (array/push lines @[]))
      (when (pos? (length p)) (array/push (last lines) (if (= p (s :text)) s (merge s {:text p}))))))
  (each line lines
    (def text (segs-text line))
    (eachp [i [s e]] (break-fragments text width width)
      (var s s)
      (var e e)
      # A continuation row does not open on the blank the break fell before.
      (when (pos? i) (while (and (< s e) (= 32 (in text s))) (++ s)))
      (while (and (> e s) (= 32 (in text (dec e)))) (-- e))
      (array/push rows (slice-segs line s e))))
  rows)
