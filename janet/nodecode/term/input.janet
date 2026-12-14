# input.janet -- terminal bytes to messages.
#
# SPDX-License-Identifier: MIT
#
# Port of src/term/input.lisp (derived from cl-tuition's input.lisp), with
# the nodecode fork's decoder rules: LF is Ctrl+J and never Enter, ESC ESC is
# the alt-modified Escape, ESC followed by a C0 byte is a ctrl+alt chord, SGR
# mouse coordinates are 1-based on the wire and reported as they are.  The
# terminal replies the shells never ask for (mode reports, clipboard reads)
# are consumed and dropped; the replies they do ask for (focus, the kitty
# graphics query, the truecolor probe, the background query, the colour
# scheme report, DA1, XTVERSION, the cell size) surface as their messages.
#
# `read-key` reads a source: a byte buffer, the offset decoded so far, and a
# MORE function that waits up to a gap for further bytes.  The live reader
# hands it the tty's bytes, a test a string, so the same decode runs in
# both.  Where upstream hands bytes it read back to the tty as keys (a
# person's Alt chord, read as the start of a reply), this rewinds the
# source's offset: the bytes are still there.

(import ./width)
(import ./message :as msg)

(def sequence-gap
  "Seconds the decoder waits for the next byte of a sequence: a terminal
  writes a key's sequence or a reply whole, so a longer gap is a person."
  0.04)

(def paste-gap
  "Seconds a bracketed paste may pause between the chunks the terminal
  writes it in before the decoder takes it as ended: a paste bigger than
  one read comes in several."
  1)

(defn source
  "A decoder source over BYTES.  MORE, when given, is (fn [seconds]) that
  appends bytes to the source's :buf within SECONDS and answers whether any
  came; it sets :ended on the source when the input closed."
  [&opt bytes more]
  @{:buf (buffer (or bytes "")) :pos 0 :more more :ended false})

(defn string-source
  "A source over the bytes of S and nothing more: what a test decodes."
  [s]
  (source s nil))

(defn- avail? [src] (< (src :pos) (length (src :buf))))

(defn- wait-byte
  "Whether a byte is waiting at the source's offset, waiting up to GAP
  seconds for one (no wait when GAP is nil)."
  [src gap]
  (or (avail? src)
      (and gap (src :more) (not (src :ended))
           (do ((src :more) gap) (avail? src)))))

(defn- take-byte [src]
  (def b (in (src :buf) (src :pos)))
  (put src :pos (inc (src :pos)))
  b)

(defn compact!
  "Drop the bytes decoded so far from SRC's buffer."
  [src]
  (when (pos? (src :pos))
    (def rest (buffer/slice (src :buf) (src :pos)))
    (buffer/clear (src :buf))
    (buffer/push (src :buf) rest)
    (put src :pos 0))
  src)

(defn- read-sequence
  "The bytes of the control sequence an introducer opened, each within the
  gap of the one before, up to its final, and whether a final ended them.
  A byte no sequence holds ends the read, kept."
  [src]
  (def text @"")
  (var ended false)
  (while (wait-byte src sequence-gap)
    (def c (take-byte src))
    (buffer/push-byte text c)
    (cond (<= 0x40 c 0x7e) (do (set ended true) (break))
          (not (<= 0x20 c 0x3f)) (break)))
  [(string text) ended])

(defn- read-until
  "The bytes up to the first of the strings ENDS, that end consumed and not
  kept, and whether one came.  With GAP, the read also stops when no next
  byte comes within GAP."
  [src ends &opt gap]
  (def text @"")
  (var found nil)
  (while (if gap (wait-byte src gap) (avail? src))
    (buffer/push-byte text (take-byte src))
    (when-let [end (find |(string/has-suffix? $ text) ends)]
      (buffer/popn text (length end))
      (set found end)
      (break)))
  [(string text) (truthy? found)])

(defn- read-until-st [src] (read-until src ["\e\\" "\x07"] sequence-gap))

(defn- introducer-chord
  "Alt and INTRODUCER's key: the bytes read after it, from AFTER on, go
  back to the source as keys."
  [src introducer after]
  (put src :pos after)
  (msg/key introducer :mod msg/mod-alt :text introducer))

(defn- reply-or-chord
  "The payload of the reply an introducer opened, up to its ST or BEL; when
  none ends it in the window it was a person: [nil chord]."
  [src introducer]
  (def after (src :pos))
  (def [payload ended] (read-until-st src))
  (if ended [payload nil] [nil (introducer-chord src introducer after)]))

(defn ctrl-char-to-key
  "The key a C0 byte stands for: BS is Backspace, HT is Tab, CR is Enter,
  every other byte is its letter (LF is \"j\": a terminal in raw mode sends
  CR for Enter, so a bare LF can only be the Ctrl+J chord)."
  [b]
  (case b
    8 :backspace
    9 :tab
    13 :enter
    (string/from-bytes (+ b 96))))

(defn c0-key-press
  "The key press C0 byte B stands for: its key, MOD added to the modifier
  that key carries.  Enter and Tab carry none (the ctrl bit on their bytes
  is an artifact of ASCII, not a gesture)."
  [b &opt mod]
  (def key (ctrl-char-to-key b))
  (msg/key key :mod (bor (or mod 0) (if (index-of key [:enter :tab]) 0 msg/mod-ctrl))))

(defn- modifier-mask [parameter] (band (dec parameter) 0xff))

(defn final-byte-key
  "The cursor or function key a CSI or SS3 final byte names, or nil."
  [c]
  (case c
    (chr "A") :up (chr "B") :down (chr "C") :right
    (chr "D") :left (chr "H") :home (chr "F") :end
    (chr "P") :f1 (chr "Q") :f2 (chr "S") :f4
    nil))

(defn- read-parameters
  "The CSI parameters in SQ from offset I, as [groups final next-i]: one
  group per ';'-separated parameter holding its ':'-separated sub-values,
  FINAL the byte that closed them (nil when the bytes ran out)."
  [sq i first-digit]
  (def groups @[])
  (var group @[])
  (var current first-digit)
  (var final nil)
  (var j i)
  (defn close-group [] (array/push group current) (array/push groups group) (set group @[]) (set current 0))
  (while (< j (length sq))
    (def c (in sq j))
    (++ j)
    (cond (<= 48 c 57) (set current (+ (* 10 current) (- c 48)))
          (= c 59) (close-group)
          (= c 58) (do (array/push group current) (set current 0))
          (do (close-group) (set final c) (break))))
  [groups final j])

(def- kitty-runs
  [[9 [:tab]] [13 [:enter]] [27 [:escape]] [127 [:backspace]]
   [57344 [:escape :enter :tab :backspace :insert :delete :left :right
           :up :down :page-up :page-down :home :end :caps-lock :scroll-lock
           :num-lock :print-screen :pause :menu :f1 :f2 :f3 :f4 :f5 :f6 :f7
           :f8 :f9 :f10 :f11 :f12 :f13 :f14 :f15 :f16 :f17 :f18 :f19 :f20]]
   [57399 [:kp-0 :kp-1 :kp-2 :kp-3 :kp-4 :kp-5 :kp-6 :kp-7 :kp-8 :kp-9
           :kp-decimal :kp-divide :kp-multiply :kp-subtract :kp-add
           :kp-enter :kp-equal]]])

(defn parse-kitty-key-sequence
  "The message for CSI key[:shifted[:base]] ; modifiers[:event] ; text u,
  GROUPS being the parameter groups.  A release (event 3) answers nil."
  [groups]
  (def mod-group (get groups 1))
  (def text-group (get groups 2))
  (def codepoint (or (get-in groups [0 0]) 0))
  (def code (or (some (fn [[start keys]] (and (<= start codepoint) (get keys (- codepoint start)))) kitty-runs)
                (if (<= 32 codepoint 0x10FFFF) (width/encode codepoint) :unknown)))
  (def text (cond text-group (string/join (map width/encode (filter |(< 0 $ 0x110000) text-group)))
                  (< 31 codepoint 127) (string/from-bytes codepoint)
                  ""))
  (unless (= 3 (get mod-group 1))
    (msg/key code :mod (modifier-mask (or (get mod-group 0) 1)) :text text)))

(defn parse-mouse-sequence
  "The message for ESC [ < Cb ; Cx ; Cy (M or m), PAYLOAD the bytes after
  the <.  Coordinates arrive 1-based and are reported 1-based."
  [payload]
  (def [groups final] (read-parameters payload 0 0))
  (def params (map first groups))
  (def cb (or (get params 0) 0))
  (def x (or (get params 1) 0))
  (def y (or (get params 2) 0))
  (def low (band cb 3))
  (def extra (not= 0 (band cb 128)))
  (def button (get (if extra [:button-8 :button-9 :button-10 :button-11] [:left :middle :right nil]) low))
  (def mod (band (brshift cb 2) 7))
  (cond
    (not (index-of final [(chr "M") (chr "m")])) (msg/key :unknown)
    (and (not= 0 (band cb 64)) (not extra))
    (msg/mouse :wheel x y :mod mod :direction (get [:up :down :left :right] low))
    (not= 0 (band cb 32)) (msg/mouse :motion x y :button button :mod mod)
    (= final (chr "M")) (msg/mouse :click x y :button button :mod mod)
    (msg/mouse :release x y :button button :mod mod)))

(defn- csi-message
  "The message for the CSI sequence SQ holds whole; SRC holds the tty's
  bytes after it: a paste's text, or the raw bytes a sequence trails."
  [sq src]
  (def ch (get sq 0))
  (cond
    (= ch (chr "<")) (parse-mouse-sequence (string/slice sq 1))
    (= ch (chr "Z")) (msg/key :tab :mod msg/mod-shift)
    (final-byte-key ch) (msg/key (final-byte-key ch))
    (= ch (chr "I")) (msg/focus true)
    (= ch (chr "O")) (msg/focus false)
    (= ch (chr "?"))
    (let [reply (string/slice sq 1)]
      (cond
        (peg/match ~(* "997;" (<- (set "12")) "n" -1) reply)
        (msg/color-scheme (if (= "1" (first (peg/match ~(* "997;" (<- (set "12"))) reply))) :dark :light))
        (peg/match ~(* (any (set "0123456789;")) "c" -1) reply)
        (msg/device-attributes (map scan-number (peg/match ~(any (+ (<- (some (range "09"))) 1)) reply)))))
    (and ch (<= 48 ch 57))
    (let [[groups term] (read-parameters sq 1 (- ch 48))
          params (map first groups)
          key (case (first params)
                1 :home 4 :end 7 :home 8 :end
                2 :insert 3 :delete 5 :page-up 6 :page-down
                11 :f1 12 :f2 13 :f3 14 :f4 15 :f5 17 :f6
                18 :f7 19 :f8 20 :f9 21 :f10 23 :f11 24 :f12 nil)]
      (cond
        (= term (chr "u")) (parse-kitty-key-sequence groups)
        # xterm's modifyOtherKeys (tmux's extended keys): CSI 27 ; MOD ; CODE ~
        # is the kitty CSI CODE ; MOD u -- Shift+Enter among them.
        (and (= term (chr "~")) (= 27 (first params)) (= 3 (length params)))
        (parse-kitty-key-sequence @[(groups 2) (groups 1)])
        (and (final-byte-key term) (<= 1 (length params) 2) (= (first params) 1))
        (msg/key (final-byte-key term) :mod (modifier-mask (or (get params 1) 1)))
        (and (= term (chr "~")) key)
        (msg/key key :mod (if (= (length params) 2) (modifier-mask (get params 1)) 0))
        (and (= term (chr "~")) (= (first params) 200))
        (msg/paste (first (read-until src ["\e[201~"] paste-gap)))
        (and (= term (chr "t")) (= (first params) 6) (= (length params) 3))
        (msg/cell-size (get params 2) (get params 1))
        (msg/key :unknown)))
    (index-of ch [(chr "M") (chr "[")])
    (do (for _ 0 (if (= ch (chr "M")) 3 1)
          (unless (wait-byte src sequence-gap) (break))
          (take-byte src))
      (msg/key :unknown))
    (msg/key :unknown)))

(defn- utf8-tail
  "The bytes of the character whose lead byte B was read, waiting the gap
  for its continuation bytes."
  [src b]
  (def need (cond (< b 0xC0) 0 (< b 0xE0) 1 (< b 0xF0) 2 (< b 0xF8) 3 0))
  (def out @"")
  (buffer/push-byte out b)
  (for _ 0 need
    (unless (wait-byte src sequence-gap) (break))
    (def c (in (src :buf) (src :pos)))
    (unless (= 0x80 (band c 0xC0)) (break))
    (buffer/push-byte out (take-byte src)))
  (string out))

(defn- graphic? [b] (and (>= b 32) (not= b 127)))

(defn read-key
  "One message from the bytes waiting on SRC, or nil when none wait (or
  the bytes were a reply nothing asks for); EOF once SRC has ended."
  [src &opt eof]
  (cond
    (avail? src)
    (let [b (take-byte src)]
      (cond
        (= b 27)
        (if (not (wait-byte src sequence-gap))
          (msg/key :escape)
          (let [c (take-byte src)]
            (cond
              (= c (chr "["))
              (let [after (src :pos)
                    [bytes ended] (read-sequence src)]
                (if ended (csi-message bytes src) (introducer-chord src "[" after)))
              (= c (chr "O"))
              (let [after (src :pos)
                    [bytes ended] (read-sequence src)]
                (cond (not ended) (introducer-chord src "O" after)
                      (= 1 (length bytes))
                      (msg/key (or (final-byte-key (in bytes 0)) (and (= (in bytes 0) (chr "R")) :f3) :unknown))
                      (msg/key :unknown)))
              (= c (chr "]"))
              (let [[payload chord] (reply-or-chord src "]")]
                (or chord
                    (when-let [m (peg/match ~(* "11;rgb" (? "a") ":" (<- (between 1 4 :h)) "/" (<- (between 1 4 :h))
                                                "/" (<- (between 1 4 :h))) payload)]
                      (msg/background (map (fn [hex] (math/round (/ (* 255 (scan-number hex 16))
                                                                    (dec (math/pow 16 (length hex))))))
                                           m)))))
              (= c (chr "P"))
              (let [[payload chord] (reply-or-chord src "P")]
                (cond chord chord
                      (string/has-prefix? ">|" payload) (msg/terminal-version (string/slice payload 2))
                      (and (string/find "$r" payload) (string/has-suffix? "m" payload))
                      (msg/truecolor (truthy? (or (string/find ":1:2:3" payload) (string/find ";1;2;3" payload))))
                      (and (string/has-prefix? "1+r" payload) (string/find "524742" payload))
                      (msg/truecolor true)))
              (= c (chr "_"))
              (let [[payload chord] (reply-or-chord src "_")]
                (cond chord chord
                      (and (pos? (length payload)) (= (in payload 0) (chr "G")))
                      (msg/kitty-graphics (truthy? (string/find ";OK" payload)))))
              (= c 127) (msg/key :backspace :mod msg/mod-alt)
              # ESC ESC [ B: Alt with a sequence key (rxvt, Terminal.app).
              (= c 27)
              (if (and (wait-byte src sequence-gap)
                       (index-of (in (src :buf) (src :pos)) [(chr "[") (chr "O")]))
                (do (put src :pos (dec (src :pos)))
                  (def m (read-key src eof))
                  (when (and (dictionary? m) (= :key (m :type)))
                    (put m :mod (bor (m :mod) msg/mod-alt)))
                  m)
                (msg/key :escape :mod msg/mod-alt))
              (< c 32) (c0-key-press c msg/mod-alt)
              (graphic? c) (let [t (utf8-tail src c)] (msg/key t :mod msg/mod-alt :text t))
              (msg/key :escape))))
        (= b 127) (msg/key :backspace)
        (< b 32) (c0-key-press b)
        (let [t (utf8-tail src b)] (msg/key t :text t))))
    (src :ended) eof
    nil))
