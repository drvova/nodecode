# text.janet -- the small text and time helpers the import's modules share.
#
# SPDX-License-Identifier: MIT
#
# Every refusal of the import is an error whose message is the detail, as
# upstream's IMPORT-ERROR renders it; a refusal that costs a whole YAML
# document, not one of its sections, is a table {:document TEXT}
# (upstream's YAML-UNREADABLE), so a reader recovering per section can tell
# the two apart.

(import ../util)
(import ../paths)

(defn fail
  "Refuse the import: an error whose message is PARTS joined."
  [& parts]
  (error (string ;parts)))

(defn fail-document
  "A YAML refusal that costs the whole document rather than one section."
  [& parts]
  (error @{:document (string ;parts)}))

(defn document-error? [e] (and (dictionary? e) (not (nil? (e :document)))))

(defn error-text
  "The words of an import refusal E, whatever its shape."
  [e]
  (cond (document-error? e) (e :document)
        (string? e) e
        (buffer? e) (string e)
        (string/format "%v" e)))

# ------------------------------------------------------------------ strings

(defn blank-char? [c] (or (= c 32) (= c 9) (= c 10) (= c 13) (= c 12)))
(defn digit? [c] (and c (>= c 48) (<= c 57)))
(defn alpha? [c] (and c (or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122)))))
(defn alnum? [c] (or (alpha? c) (digit? c)))
(defn upper? [c] (and c (>= c 65) (<= c 90)))

(defn trimmed [s] (string/trim (string (or s "")) " \t\r\n\f"))

(defn trim-chars
  "S with every character of BAG off both ends."
  [s bag]
  (string/trim (string s) bag))

(defn one-line
  "VALUE as one line: runs of blanks one space, trimmed; past CAP, cut to
  CAP - 1 characters and ELLIPSIS."
  [value &opt cap ellipsis]
  (def text (cond (nil? value) "" (bytes? value) (string value) (string/format "%v" value)))
  (def out @"")
  (var blank false)
  (each c text
    (if (blank-char? c)
      (set blank true)
      (do (when (and blank (not (empty? out))) (buffer/push out " "))
        (set blank false)
        (buffer/push-byte out c))))
  (def s (string out))
  (if (and cap (> (length s) cap))
    (string (string/slice s 0 (max 0 (dec cap))) (or ellipsis "..."))
    s))

(defn clip
  "TEXT cut to its first LIMIT characters when longer, followed by ELLIPSIS."
  [s limit &opt ellipsis]
  (if (> (length s) limit) (string (string/slice s 0 limit) (or ellipsis "...")) s))

(defn one-line-of
  "The first non-empty line of TEXT, whitespace folded, cut to LIMIT."
  [text limit]
  (def text (string (or text "")))
  (var found "")
  (each line (string/split "\n" text)
    (unless (empty? (string/trim line " \t\r-"))
      (set found line)
      (break)))
  (one-line found limit "…"))

(defn distinct-list
  "XS with each repeat after its first mention dropped, order kept."
  [xs]
  (def seen @{})
  (def out @[])
  (each x xs (unless (seen x) (put seen x true) (array/push out x)))
  out)

(defn keep-last-distinct
  "XS with each repeat before its last mention dropped (Common Lisp's
  REMOVE-DUPLICATES)."
  [xs]
  (reverse (distinct-list (reverse xs))))

(defn lines-of
  "TEXT's lines, CRLF read as LF, trailing blank lines off."
  [text]
  (def ls (map |(string/trimr $ "\r") (string/split "\n" (string text))))
  (while (and (not (empty? ls)) (empty? (last ls))) (array/pop ls))
  ls)

(defn join [xs sep] (string/join (map string xs) sep))

(defn and-list
  "XS as `a', `a and b', `a, b and c'."
  [xs]
  (case (length xs)
    0 ""
    1 (string (xs 0))
    (string (join (slice xs 0 -2) ", ") " and " (last xs))))

(defn plural [n word &opt suffix] (string n " " word (if (= n 1) "" (or suffix "s"))))

(defn size-text
  "BYTES as a reader sizes a disk by eye: B, then KB, MB, GB or TB to one decimal."
  [bytes]
  (def bytes (or bytes 0))
  (if (< bytes 1024) (string bytes " B")
    (do
      (var size (/ bytes 1024))
      (var unit "KB")
      (each u ["MB" "GB" "TB"]
        (when (>= size 1024) (set size (/ size 1024)) (set unit u)))
      (string/format "%.1f %s" size unit))))

(defn short-digest [text &opt digits]
  (string/slice (util/sha256-hex (or text "")) 0 (or digits 8)))

(defn home-abbreviated
  "PATH with the operator's home written `~'."
  [path]
  (def path (string path))
  (def home (string/trimr (paths/account-home) "/\\"))
  (cond (util/same-path? path home) "~"
        (util/path-within? path home) (string "~" (string/slice path (length home)))
        path))

(defn utf8-encode
  "Code point CP as UTF-8 bytes."
  [cp]
  (def b @"")
  (cond
    (< cp 0x80) (buffer/push-byte b cp)
    (< cp 0x800) (buffer/push-byte b (bor 0xC0 (brshift cp 6)) (bor 0x80 (band cp 0x3F)))
    (< cp 0x10000) (buffer/push-byte b (bor 0xE0 (brshift cp 12)) (bor 0x80 (band (brshift cp 6) 0x3F))
                                     (bor 0x80 (band cp 0x3F)))
    (buffer/push-byte b (bor 0xF0 (brshift cp 18)) (bor 0x80 (band (brshift cp 12) 0x3F))
                      (bor 0x80 (band (brshift cp 6) 0x3F)) (bor 0x80 (band cp 0x3F))))
  (string b))

(defn hex-value
  "TEXT read as a hexadecimal number, or nil."
  [text]
  (when (and (not (empty? text)) (all |(or (digit? $) (and (>= $ 97) (<= $ 102)) (and (>= $ 65) (<= $ 70))) text))
    (scan-number (string "16r" text))))

# --------------------------------------------------------------------- time

(defn iso-time
  "SECONDS since 1970 as UTC ISO-8601 with milliseconds."
  [seconds]
  (util/iso-time (math/round (* 1000 seconds))))

(def- iso-peg
  (peg/compile ~(* (/ (<- (4 :d)) ,scan-number) "-" (/ (<- (2 :d)) ,scan-number) "-" (/ (<- (2 :d)) ,scan-number)
                   (set "Tt ") (/ (<- (2 :d)) ,scan-number) ":" (/ (<- (2 :d)) ,scan-number) ":" (/ (<- (2 :d)) ,scan-number)
                   (+ (* "." (/ (<- :d+) ,|(scan-number (string "0." $)))) (/ 0 0))
                   (+ (/ (set "Zz") 0)
                      (/ (* (<- (set "+-")) (<- (2 :d)) (? ":") (<- (2 :d)))
                         ,(fn [s h m] (* (if (= s "-") -1 1) (+ (* 3600 (scan-number h)) (* 60 (scan-number m))))))
                      (/ 0 0)))))

(defn iso-seconds
  "An ISO-8601 time as seconds since 1970 (UTC when it names no offset), or nil."
  [text]
  (when (string? text)
    (when-let [m (peg/match iso-peg text)]
      (def [y mo d h mi s frac offset] m)
      (when (and (<= 1 mo 12) (<= 1 d 31) (<= 0 h 23) (<= 0 mi 59) (<= 0 s 60))
        (- (+ (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds s}) frac)
           offset)))))

(defn now-seconds [] (/ (util/now-ms) 1000))
