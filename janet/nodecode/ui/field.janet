# field.janet -- one-line text input: the keystroke edit a search box
# takes, and a field with a caret that moves.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  Keys are
# term/message's: CODE a one-character string for a typed key, a keyword
# for a named one, and the ctrl/alt modifiers as booleans.  Text is UTF-8;
# the caret is a byte offset on a codepoint boundary.
#
#   (edit text code &named ctrl alt max)   an append-only field's new text
#                                          after one key, nil when the key
#                                          is none of the field's
#   (make &opt text)                       a field @{:text :caret}, caret at
#                                          the end
#   (insert f s)                           S typed at the caret
#   (key f code &named ctrl alt max)       one key against the field: true
#                                          when it took it
#   (window-start text caret bound &opt lead)
#                                          where a view of TEXT starts for
#                                          the caret to stay in it
#   (view f width)                         [shown caret-column]: the window
#                                          of the text WIDTH columns hold,
#                                          the caret kept in view
#   (paint c x y w f ink &named placeholder placeholder-ink)
#                                          the field onto a canvas: the
#                                          caret's [x y]

(import ../term/width)
(import ./text)
(import ./canvas)

# ------------------------------------------------------------ append-only

# Backspace by codepoint: the offset the last codepoint of TEXT starts at.
(defn- last-char-start [text]
  (var i (dec (length text)))
  (while (and (pos? i) (= 0x80 (band (in text i) 0xC0))) (-- i))
  (max 0 i))

(defn printable?
  "Whether CODE, a key's code, types a character (no ctrl or alt held)."
  [code &named ctrl alt]
  (and (string? code) (not ctrl) (not alt) (pos? (length code)) (>= (in code 0) 32) (not= (in code 0) 127)))

(defn edit
  "One keystroke against a one-line field: its new TEXT, or nil when the key
  is none of the field's.  Ctrl+U clears, Ctrl+W and Ctrl/Alt+Backspace drop
  the trailing word and the blanks after it, Backspace a character, a
  printable key appends while the field is shorter than MAX characters."
  [text code &named ctrl alt max]
  (cond
    (and ctrl (= code "u")) ""
    (or (and ctrl (= code "w")) (and (= code :backspace) (or ctrl alt)))
    (let [t (string/trimr text " \t")
          cut (reduce (fn [acc i] (if (index-of (in t i) [32 9]) (inc i) acc)) 0 (range (length t)))]
      (string/slice t 0 cut))
    (= code :backspace)
    (when (pos? (length text)) (string/slice text 0 (last-char-start text)))
    (printable? code :ctrl ctrl :alt alt)
    (if (or (nil? max) (< (width/char-count text) max)) (string text code) text)))

# ------------------------------------------------------------ with a caret

(defn make "A field holding TEXT (empty by default), the caret at its end." [&opt text]
  (def t (string (or text "")))
  @{:text t :caret (length t)})

(defn insert "S typed at F's caret; F." [f s]
  (def t (f :text))
  (def c (f :caret))
  (put f :text (string (string/slice t 0 c) s (string/slice t c)))
  (put f :caret (+ c (length s)))
  f)

(defn- blank? [b] (or (= b 32) (= b 9)))

(defn- word-left [t i]
  (var i i)
  (while (and (pos? i) (blank? (in t (dec i)))) (-- i))
  (while (and (pos? i) (not (blank? (in t (dec i))))) (-- i))
  i)

(defn- word-right [t i]
  (def n (length t))
  (var i i)
  (while (and (< i n) (blank? (in t i))) (++ i))
  (while (and (< i n) (not (blank? (in t i)))) (++ i))
  i)

(defn key
  "One key against field F, editing at its caret: Left/Right and Ctrl+B/F
  (by word with Ctrl or Alt, Alt+B/F; Alt+D deletes one), Home/End and Ctrl+A/E, Backspace/Delete (Ctrl+W, Alt or
  Ctrl+Backspace a word), Ctrl+U to the start, Ctrl+K to the end, a
  printable key typed while the text is under MAX characters.  True when F took
  the key."
  [f code &named ctrl alt max]
  (def t (f :text))
  (def c (f :caret))
  (defn cut [from to] (put f :text (string (string/slice t 0 from) (string/slice t to))) (put f :caret from) true)
  (cond
    (or (and (= code :left) (or ctrl alt)) (and alt (= code "b"))) (put f :caret (word-left t c))
    (or (and (= code :right) (or ctrl alt)) (and alt (= code "f"))) (put f :caret (word-right t c))
    (or (= code :left) (and ctrl (= code "b"))) (put f :caret (width/prev-boundary t c))
    (or (= code :right) (and ctrl (= code "f"))) (put f :caret (width/next-boundary t c))
    (and alt (= code "d")) (cut c (word-right t c))
    (or (= code :home) (and ctrl (= code "a"))) (put f :caret 0)
    (or (= code :end) (and ctrl (= code "e"))) (put f :caret (length t))
    (and ctrl (= code "u")) (cut 0 c)
    (and ctrl (= code "k")) (cut c (length t))
    (or (and ctrl (= code "w")) (and (= code :backspace) (or ctrl alt))) (cut (word-left t c) c)
    (= code :backspace) (if (pos? c) (cut (width/prev-boundary t c) c) true)
    (= code :delete) (if (< c (length t)) (cut c (width/next-boundary t c)) true)
    (printable? code :ctrl ctrl :alt alt)
    (do (when (or (nil? max) (< (width/char-count t) max)) (insert f code)) true)))

(defn window-start
  "The byte offset a view of TEXT starts at for what stands before CARET, a
  byte offset, to stay under BOUND columns: 0 where all of it does, else
  the furthest back that leaves LEAD (0) columns free ahead of it.  Walked
  back from the caret, so a long text costs no more than the columns shown."
  [text caret bound &opt lead]
  (default lead 0)
  (var at caret)
  (var w 0)
  (var start nil)
  (while (and (pos? at) (< w bound))
    (def before (width/prev-boundary text at))
    (def next (+ w (get (text/char-width-at text before) 0)))
    (when (and (nil? start) (>= (+ lead next) bound)) (set start at))
    (set at before)
    (set w next))
  (if (< w bound) 0 (or start caret)))

(defn view
  "[shown caret-column]: the part of F's text a WIDTH-column window shows,
  scrolled so the caret has a cell of its own, and the caret's column in
  it."
  [f width]
  (def t (text/display-text (f :text)))
  (def c (length (text/display-text (string/slice (f :text) 0 (f :caret)))))
  (def start (window-start t c width))
  [(text/take-prefix (string/slice t start) width) (text/display-width (string/slice t start c))])

(defn paint
  "Field F in the W columns from X on row Y of canvas C, in INK: its text,
  or PLACEHOLDER in PLACEHOLDER-INK while it is empty.  The caret's [x y]."
  [c x y w f ink &named placeholder placeholder-ink]
  (canvas/fill c x y w 1 ink)
  (if (and placeholder (empty? (f :text)))
    (do (canvas/write c x y (text/clip placeholder w) (or placeholder-ink ink) (+ x w)) [x y])
    (let [[shown col] (view f w)]
      (canvas/write c x y shown ink (+ x w))
      [(+ x col) y])))
