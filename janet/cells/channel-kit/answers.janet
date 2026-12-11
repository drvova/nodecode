# channel-kit/answers.janet -- what rides an answer's own message: the
# files its turn handed over (channel_answer_file), the choices it offered
# (channel_answer_choices), the tables it wrote drawn as pictures, and a
# file posted as its own message (channel_post_file).
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (delivery.lisp: *answer-files*,
# *answer-choices*, riding-answer-files; host.lisp: running-answer,
# answer-file, answer-choices, post-file; tables.lisp). Upstream draws a
# table through tools/table-png.py and Pillow with DejaVu Sans Mono; here
# the same card -- its colours, paddings, gap, rule and rounded corners,
# numbers set right -- is drawn in Janet with the classic 5x7 character
# generator glyphs, scaled, and written by nodecode/image/fit's PNG
# encoder: no python, no font file. A cell outside printable ASCII draws as
# "?" in the picture.

# ------------------------------------------------------------ handed files and choices

(def answer-files
  "Session id -> {:turn-id ID :files [PATH ...]}: the files a running turn
  handed to its answer with channel_answer_file, in the order handed."
  @{})

(def answer-choices
  "Session id -> {:turn-id ID :labels [LABEL ...]}: the choices a running
  turn handed to its answer, the last set handed."
  @{})

(defn take-answer-files
  "The files LANE's TURN-ID handed to its answer, taken: an answer carries
  its files once, and an entry another turn left is dropped."
  [lane turn-id]
  (def entry (answer-files (lane :session-id)))
  (put answer-files (lane :session-id) nil)
  (and entry (= turn-id (entry :turn-id)) (entry :files)))

(defn handed-answer-files
  "The files LANE's TURN-ID handed so far, left in place."
  [lane turn-id]
  (def entry (answer-files (lane :session-id)))
  (and entry (= turn-id (entry :turn-id)) (entry :files)))

(defn add-answer-files
  "Hand PATHS to the answer LANE's TURN-ID delivers, after the ones it
  handed already. Every file the answer now carries."
  [lane turn-id paths]
  (def files @[;(or (handed-answer-files lane turn-id) []) ;paths])
  (put answer-files (lane :session-id) @{:turn-id turn-id :files files})
  files)

(defn take-answer-choices
  "The choices LANE's TURN-ID handed to its answer, taken, or nil."
  [lane turn-id]
  (def entry (answer-choices (lane :session-id)))
  (put answer-choices (lane :session-id) nil)
  (and entry (= turn-id (entry :turn-id)) (entry :labels)))

(def answer-file-count-cap
  "Files one answer's message carries: Discord takes ten attachments on one
  message and refuses a plan that names more."
  10)

(def answer-file-byte-cap
  "Largest file one answer attaches, in bytes -- under Discord's default
  upload allowance of 10 MiB. A larger file stays for channel_post_file."
  (* 8 1024 1024))

(defn attachable-file-size
  "PATH's size when it names an existing regular file (never followed
  through a link); nil otherwise."
  [path]
  (def st (try (os/lstat path) ([_] nil)))
  (when (and st (= :file (st :mode))) (st :size)))

(defn riding-answer-files
  "[FILES REFUSALS] for PATHS handed to one answer, in the order handed:
  FILES the ones its message carries, [PATH KIND WHY] for each it does not
  -- KIND :gone, :size or :count. A file handed twice rides once."
  [paths]
  (def files @[])
  (def refusals @[])
  (each path paths
    (def size (attachable-file-size path))
    (cond
      (nil? size) (array/push refusals [path :gone "is gone or names no file"])
      (> size answer-file-byte-cap)
      (array/push refusals [path :size (string "is " (image/commas size) " bytes, over the "
                                               (image/commas answer-file-byte-cap) " one answer attaches")])
      (index-of path files) nil
      (>= (length files) answer-file-count-cap)
      (array/push refusals [path :count (string "would be one past the " answer-file-count-cap
                                                " files one answer carries")])
      (array/push files path)))
  [files refusals])

(defn file-part
  "PATH as the {:name :content :type} a platform's plan uploads."
  [path]
  (def content (slurp path))
  (def name (last (string/split "/" path)))
  @{:name name :content content
    :type (cond (string/has-prefix? "\x89PNG" content) "image/png"
                (string/has-prefix? "\xFF\xD8\xFF" content) "image/jpeg"
                (string/has-prefix? "GIF8" content) "image/gif"
                (and (string/has-prefix? "RIFF" content) (= "WEBP" (string/slice content 8 12))) "image/webp"
                (string/has-prefix? "OggS" content) "audio/ogg"
                (string/has-prefix? "%PDF" content) "application/pdf"
                "application/octet-stream")})

(defn collect-answer-files
  "The files one answer carries -- what its turn handed, taken -- as file
  parts; a file that changed since it was handed is warned of."
  [host lane turn-id]
  (def [files refusals] (riding-answer-files (or (take-answer-files lane turn-id) [])))
  (each [path _ why] refusals (tasks/log (host :id) " " (lane :session-id) " answer file " path " " why))
  (seq [path :in files :let [part (try (file-part path) ([_] nil))] :when part] part))

# ------------------------------------------------------------ the running answer

(defn- blank-arg? [s] (or (nil? s) (and (string? s) (util/blank? s))))

(defn running-answer
  "[HOST LANE TURN-ID]: the running channel PLATFORM names, its lane in the
  room CHANNEL and THREAD name -- SESSION naming the lane itself -- and the
  turn running there; an error naming WHAT when there is none."
  [what platform channel thread session]
  (when (blank-arg? platform) (errorf "%s names no platform" what))
  (when (and (blank-arg? channel) (blank-arg? thread) (blank-arg? session))
    (errorf "%s names no room for %s" what platform))
  (def host (or (find |(= (string/ascii-lower platform) (string/ascii-lower ($ :id))) (values hosts))
                (errorf "no %s channel is running" platform)))
  (def matches
    (seq [lane :in (values (host :lanes))
          :let [target (lane :target)]
          :when (or (blank-arg? session) (= session (lane :session-id)))
          :when (cond (not (blank-arg? thread)) (or (= thread (target :thread-id)) (= thread (target :channel-id)))
                      (not (blank-arg? channel)) (and (nil? (target :thread-id)) (= channel (target :channel-id)))
                      true)]
      lane))
  (def room (or thread channel session))
  (var chosen matches)
  (when (and (> (length chosen) 1) (blank-arg? session))
    (def running (filter |($ :active-turn-id) chosen))
    (when (> (length running) 1) (errorf "several lanes are running in %s — name the session" room))
    (unless (empty? running) (set chosen running)))
  (when (> (length chosen) 1) (errorf "several lanes answer in %s — name the thread" room))
  (when (empty? chosen) (errorf "no lane answers in %s" room))
  (def lane (first chosen))
  (def turn-id (or (and (lane :digest) ((lane :digest) :turn-id)) (lane :active-turn-id)))
  (unless turn-id (errorf "no turn is running in %s" room))
  [host lane turn-id])

(defn session-host
  "The running host whose lanes hold SESSION-ID, or nil."
  [session-id]
  (when session-id
    (find |(get ($ :lanes) session-id) (values hosts))))

(defn answer-file
  "Hand the file PATH to the answer the running turn is about to deliver:
  it rides the answer's own message. {:session-id :turn-id :files}; a file
  the answer could not carry is refused before it is taken."
  [path &named platform channel thread session]
  (def [host lane turn-id] (running-answer "answer-file" platform channel thread session))
  (def [_ refusals] (riding-answer-files [;(or (handed-answer-files lane turn-id) []) path]))
  (when-let [[p kind why] (last refusals)]
    (when (= p path)
      (errorf "answer-file: %s %s, so the answer would not carry it%s -- nothing was handed"
              path why (if (= kind :size) "; channel_post_file posts it as its own message" ""))))
  @{:session-id (lane :session-id) :turn-id turn-id :files (add-answer-files lane turn-id [path])})

(def answer-choice-cap "The most choices one answer carries: one row of buttons." 5)

(defn answer-choices-hand
  "Hand the answer the running turn is about to deliver LABELS, two to five
  choices riding its message as buttons; a press is the presser's reply,
  its words the label. A second call replaces the first."
  [labels &named platform channel thread session]
  (unless (and (indexed? labels) (<= 2 (length labels) answer-choice-cap)
               (all |(and (string? $) (<= 1 (length (string/trim $)) 80)) labels)
               (= (length labels) (length (distinct labels))))
    (errorf "answer-choices takes 2 to %d distinct labels of 1 to 80 characters, got %j"
            answer-choice-cap labels))
  (def [host lane turn-id] (running-answer "answer-choices" platform channel thread session))
  (unless (get-in host [:platform :choices])
    (errorf "%s messages carry no choices" (get-in host [:platform :name])))
  (def labels (map string/trim labels))
  (put answer-choices (lane :session-id) @{:turn-id turn-id :labels labels})
  @{:session-id (lane :session-id) :turn-id turn-id :choices labels})

(defn post-file
  "Post the file PATH into one room as that room's bot: {:status :body
  [:error]}; a platform that carries no file answers status 0 and the
  reason."
  [path &named platform channel thread content reply-to]
  (when (blank-arg? platform) (error "post-file names no platform"))
  (when (blank-arg? channel) (errorf "post-file names no channel for %s" platform))
  (def host (or (find |(= (string/ascii-lower platform) (string/ascii-lower ($ :id))) (values hosts))
                (errorf "no %s channel is running" platform)))
  (def plan-file (get-in host [:platform :plan-file]))
  (def size (attachable-file-size path))
  (cond
    (nil? plan-file) @{:status 0 :error (string (get-in host [:platform :name]) " carries no files")}
    (nil? size) (errorf "post-file: %s is gone or names no file" path)
    (let [r (execute-plan (host :executor)
                          (plan-file @{:channel-id channel :thread-id (unless (blank-arg? thread) thread)}
                                     (file-part path) :caption content :reply-to reply-to))]
      @{:status (r :status) :body (r :body) :error (r :error)})))

(defn- tool-room
  "The room keys a tool's INPUT names, the session the tool runs in
  standing for the lane when it names none, and its host's id for the
  platform."
  [input ctx]
  (def session (or (input "session") (unless (or (input "channel") (input "thread")) (get ctx :session-id))))
  (def platform (or (input "platform") (when-let [h (session-host session)] (h :id))))
  [platform (input "channel") (input "thread") session])

(def room-schema
  "The properties every answer tool names its room by."
  {"platform" {"type" "string" "description" "the running channel: telegram, discord, slack"}
   "channel" {"type" "string"} "thread" {"type" "string"}
   "session" {"type" "string" "description" "the lane's session; defaults to this session"}})

(defn answer-file-tool
  "channel_answer_file: hand one file to the running answer."
  [input ctx]
  (def [platform channel thread session] (tool-room input ctx))
  (def r (answer-file (input "path") :platform platform :channel channel :thread thread :session session))
  (json/encode @{"session_id" (r :session-id) "turn_id" (r :turn-id) "files" (r :files)}))

(defn answer-choices-tool
  "channel_answer_choices: hand two to five choices to the running answer."
  [input ctx]
  (def [platform channel thread session] (tool-room input ctx))
  (def r (answer-choices-hand (input "labels") :platform platform :channel channel :thread thread :session session))
  (json/encode @{"session_id" (r :session-id) "turn_id" (r :turn-id) "choices" (r :choices)}))

(defn post-file-tool
  "channel_post_file: post one file as its own message."
  [input ctx]
  (def r (post-file (input "path") :platform (input "platform") :channel (input "channel")
                    :thread (input "thread") :content (input "content") :reply-to (input "reply_to")))
  (json/encode @{"status" (r :status) "body" (r :body) "error" (r :error)}))

# ------------------------------------------------------------ Close thread

(defn answer-controls
  "The rows of buttons LANE's answer carries: its CHOICES, one row of
  buttons each saying its label; then, in a thread the platform can close,
  Close thread, naming who asked."
  [host lane choices]
  (def thread (get-in lane [:target :thread-id]))
  (def close (get-in host [:platform :plan-close-thread]))
  (def rows @[])
  (when (and choices (not (empty? choices)))
    (array/push rows (seq [label :in choices] (choice label label :style :primary))))
  (when (and thread (get-in host [:platform :choices]) close (close thread))
    (array/push rows [["Close thread" (string "nck:close:" (or (lane :owner-id) "")) :secondary]]))
  (unless (empty? rows) rows))

# ------------------------------------------------------------ tables

(def table-row-cap "Rows one table picture draws." 60)
(def table-column-cap "Columns one table picture draws." 14)
(def table-cell-cap "Characters one cell may carry before the table falls back to a fence." 200)

(defn table-cell-characters
  "The characters ROWS' cells hold, the header's among them."
  [rows]
  (sum (seq [row :in rows cell :in row] (code-point-count cell))))

(defn table-drawn-there?
  "Whether a platform that draws tables up to DRAWN {:rows :columns
  :characters} draws one of ROWS itself, with LEFT cell characters free."
  [rows drawn left]
  (truthy? (and drawn (<= (length rows) (get drawn :rows 0))
                (<= (max 0 ;(map length rows)) (get drawn :columns 0))
                (<= (table-cell-characters rows) left))))

(defn- trim-sp [s] (string/trim s " \t"))

(defn table-split-lines
  "TEXT's lines, a trailing carriage return trimmed."
  [text]
  (map |(if (string/has-suffix? "\r" $) (string/slice $ 0 -2) $) (string/split "\n" text)))

(defn table-cells
  "LINE's cells: split on the pipes, the empty ends a leading or trailing
  pipe makes dropped, every cell trimmed."
  [line]
  (var s (string/trim line " "))
  (when (string/has-prefix? "|" s) (set s (string/slice s 1)))
  (when (string/has-suffix? "|" s) (set s (string/slice s 0 -2)))
  (map trim-sp (string/split "|" s)))

(defn table-carries-a-pipe?
  "A line a table row could be: not blank, and carrying a pipe."
  [line]
  (truthy? (and (not (empty? (string/trim line " "))) (string/find "|" line))))

(defn table-fence-line?
  "LINE opens or closes a ``` fence."
  [line]
  (string/has-prefix? "```" (string/trim line " ")))

(defn table-rule-cell?
  "CELL is one cell of a rule line: dashes, at most one colon each end."
  [cell]
  (def trimmed (trim-sp cell))
  (def core (string/trim trimmed ":"))
  (and (not (empty? core)) (all |(= $ (chr "-")) core) (<= (- (length trimmed) (length core)) 2)))

(defn table-rule-line?
  "LINE is a table's rule line: pipe-separated cells of dashes only."
  [line]
  (def cells (table-cells line))
  (and (table-carries-a-pipe? line) (not (empty? cells)) (all table-rule-cell? cells)))

(defn answer-table-blocks
  "Every GitHub-style table TEXT carries, as [START END ROWS] -- line
  indices, END inclusive; ROWS the header first, the rule line left out.
  Rows inside a ``` fence are code and never read."
  [text]
  (def lines (table-split-lines text))
  (def n (length lines))
  (def blocks @[])
  (var fence false)
  (var i 0)
  (while (< i n)
    (def line (lines i))
    (cond
      (table-fence-line? line) (set fence (not fence))
      (and (not fence) (table-carries-a-pipe? line) (< (+ i 1) n) (table-rule-line? (lines (+ i 1))))
      (do (var end (+ i 1))
        (while (and (< (+ end 1) n) (table-carries-a-pipe? (lines (+ end 1)))) (++ end))
        (array/push blocks [i end (map table-cells [line ;(array/slice lines (+ i 2) (+ end 1))])])
        (set i end)))
    (++ i))
  blocks)

# The classic 5x7 character generator, columns left to right, bit 0 the top
# row: printable ASCII from the space on.
(def- glyphs
  [[0x00 0x00 0x00 0x00 0x00] [0x00 0x00 0x5F 0x00 0x00] [0x00 0x07 0x00 0x07 0x00] [0x14 0x7F 0x14 0x7F 0x14]
   [0x24 0x2A 0x7F 0x2A 0x12] [0x23 0x13 0x08 0x64 0x62] [0x36 0x49 0x55 0x22 0x50] [0x00 0x05 0x03 0x00 0x00]
   [0x00 0x1C 0x22 0x41 0x00] [0x00 0x41 0x22 0x1C 0x00] [0x14 0x08 0x3E 0x08 0x14] [0x08 0x08 0x3E 0x08 0x08]
   [0x00 0x50 0x30 0x00 0x00] [0x08 0x08 0x08 0x08 0x08] [0x00 0x60 0x60 0x00 0x00] [0x20 0x10 0x08 0x04 0x02]
   [0x3E 0x51 0x49 0x45 0x3E] [0x00 0x42 0x7F 0x40 0x00] [0x42 0x61 0x51 0x49 0x46] [0x21 0x41 0x45 0x4B 0x31]
   [0x18 0x14 0x12 0x7F 0x10] [0x27 0x45 0x45 0x45 0x39] [0x3C 0x4A 0x49 0x49 0x30] [0x01 0x71 0x09 0x05 0x03]
   [0x36 0x49 0x49 0x49 0x36] [0x06 0x49 0x49 0x29 0x1E] [0x00 0x36 0x36 0x00 0x00] [0x00 0x56 0x36 0x00 0x00]
   [0x08 0x14 0x22 0x41 0x00] [0x14 0x14 0x14 0x14 0x14] [0x00 0x41 0x22 0x14 0x08] [0x02 0x01 0x51 0x09 0x06]
   [0x32 0x49 0x79 0x41 0x3E] [0x7E 0x11 0x11 0x11 0x7E] [0x7F 0x49 0x49 0x49 0x36] [0x3E 0x41 0x41 0x41 0x22]
   [0x7F 0x41 0x41 0x22 0x1C] [0x7F 0x49 0x49 0x49 0x41] [0x7F 0x09 0x09 0x09 0x01] [0x3E 0x41 0x49 0x49 0x7A]
   [0x7F 0x08 0x08 0x08 0x7F] [0x00 0x41 0x7F 0x41 0x00] [0x20 0x40 0x41 0x3F 0x01] [0x7F 0x08 0x14 0x22 0x41]
   [0x7F 0x40 0x40 0x40 0x40] [0x7F 0x02 0x0C 0x02 0x7F] [0x7F 0x04 0x08 0x10 0x7F] [0x3E 0x41 0x41 0x41 0x3E]
   [0x7F 0x09 0x09 0x09 0x06] [0x3E 0x41 0x51 0x21 0x5E] [0x7F 0x09 0x19 0x29 0x46] [0x46 0x49 0x49 0x49 0x31]
   [0x01 0x01 0x7F 0x01 0x01] [0x3F 0x40 0x40 0x40 0x3F] [0x1F 0x20 0x40 0x20 0x1F] [0x3F 0x40 0x38 0x40 0x3F]
   [0x63 0x14 0x08 0x14 0x63] [0x07 0x08 0x70 0x08 0x07] [0x61 0x51 0x49 0x45 0x43] [0x00 0x7F 0x41 0x41 0x00]
   [0x02 0x04 0x08 0x10 0x20] [0x00 0x41 0x41 0x7F 0x00] [0x04 0x02 0x01 0x02 0x04] [0x40 0x40 0x40 0x40 0x40]
   [0x00 0x01 0x02 0x04 0x00] [0x20 0x54 0x54 0x54 0x78] [0x7F 0x48 0x44 0x44 0x38] [0x38 0x44 0x44 0x44 0x20]
   [0x38 0x44 0x44 0x48 0x7F] [0x38 0x54 0x54 0x54 0x18] [0x08 0x7E 0x09 0x01 0x02] [0x0C 0x52 0x52 0x52 0x3E]
   [0x7F 0x08 0x04 0x04 0x78] [0x00 0x44 0x7D 0x40 0x00] [0x20 0x40 0x44 0x3D 0x00] [0x7F 0x10 0x28 0x44 0x00]
   [0x00 0x41 0x7F 0x40 0x00] [0x7C 0x04 0x18 0x04 0x78] [0x7C 0x08 0x04 0x04 0x78] [0x38 0x44 0x44 0x44 0x38]
   [0x7C 0x14 0x14 0x14 0x08] [0x08 0x14 0x14 0x18 0x7C] [0x7C 0x08 0x04 0x04 0x08] [0x48 0x54 0x54 0x54 0x20]
   [0x04 0x3F 0x44 0x40 0x20] [0x3C 0x40 0x40 0x20 0x7C] [0x1C 0x20 0x40 0x20 0x1C] [0x3C 0x40 0x30 0x40 0x3C]
   [0x44 0x28 0x10 0x28 0x44] [0x0C 0x50 0x50 0x50 0x3C] [0x44 0x64 0x54 0x4C 0x44] [0x00 0x08 0x36 0x41 0x00]
   [0x00 0x00 0x7F 0x00 0x00] [0x00 0x41 0x36 0x08 0x00] [0x08 0x04 0x08 0x10 0x08]])

(def table-card
  "The table picture's look, as upstream's table-png.py draws it."
  {:card [43 45 49 255] :head [242 243 245 255] :body [219 222 225 255] :rule [63 65 71 255]
   :pad-x 20 :pad-y 14 :gap 30 :row-pad 11 :radius 12 :max-width 1800 :scales [4 3 2]})

(defn- cell-glyphs
  "CELL as glyph indices, one per code point; outside printable ASCII a ?."
  [cell]
  (def out @[])
  (var i 0)
  (def n (length cell))
  (while (< i n)
    (def b (cell i))
    (def step (cond (< b 0x80) 1 (< b 0xE0) 2 (< b 0xF0) 3 4))
    (array/push out (if (and (= step 1) (<= 32 b 126)) (- b 32) (- 63 32)))
    (+= i step))
  out)

(defn- numeric-cell?
  "Whether CELL reads as a number: table-png.py's NUMERIC, ASCII signs."
  [cell]
  (truthy? (peg/match '(* (? (set "~+-")) (? "$") :d (any (+ :d (set ".,"))) (? (set "kmbKMB%")) -1)
                      (string/trim cell))))

(defn table-png
  "ROWS drawn as table-png.py draws them, as the bytes of a PNG -- nil
  when the table is too wide at the smallest scale."
  [rows]
  (def look table-card)
  (def cols (max ;(map length rows)))
  (def rows (map |[;$ ;(array/new-filled (- cols (length $)) "")] rows))
  (def glyph-rows (map |(map cell-glyphs $) rows))
  (label drawn
    (each scale (look :scales)
      (def advance (* 6 scale))
      (def widths (seq [c :range [0 cols]] (max ;(map |(* advance (length ($ c))) glyph-rows))))
      (def width (+ (* 2 (look :pad-x)) (sum widths) (* (look :gap) (- cols 1))))
      (when (<= width (look :max-width))
        (def size (* 8 scale))
        (def head-h (+ size (* 2 (look :row-pad)) 8))
        (def row-h (+ size (* 2 (look :row-pad))))
        (def height (+ (* 2 (look :pad-y)) head-h (* row-h (- (length rows) 1))))
        (def px (image/pixels width height 4))
        (def data (px :data))
        (defn paint [x y colour]
          (when (and (>= x 0) (< x width) (>= y 0) (< y height))
            (def at (* 4 (+ x (* y width))))
            (for k 0 4 (put data (+ at k) (colour k)))))
        # The card, its corners rounded.
        (def r (look :radius))
        (for y 0 height
          (for x 0 width
            (def dx (cond (< x r) (- r x 0.5) (>= x (- width r)) (- x (- width r) -0.5) 0))
            (def dy (cond (< y r) (- r y 0.5) (>= y (- height r)) (- y (- height r) -0.5) 0))
            (when (<= (+ (* dx dx) (* dy dy)) (* r r)) (paint x y (look :card)))))
        (defn text [gs x y colour bold]
          (eachp [k g] gs
            (def cols5 (glyphs g))
            (for cx 0 5
              (def bits (cols5 cx))
              (for cy 0 7
                (when (pos? (band bits (blshift 1 cy)))
                  (for sx 0 (if bold (+ scale 1) scale)
                    (for sy 0 scale
                      (paint (+ x (* k advance) (* cx scale) sx) (+ y (* cy scale) sy) colour))))))))
        (def numeric (seq [c :range [0 cols]]
                       (and (pos? c) (all |(numeric-cell? ($ c)) (array/slice rows 1)))))
        (var x (look :pad-x))
        (for c 0 cols
          (text ((glyph-rows 0) c) x (+ (look :pad-y) (look :row-pad)) (look :head) true)
          (+= x (+ (widths c) (look :gap))))
        (def rule-y (+ (look :pad-y) head-h))
        (for rx 0 width (paint rx rule-y (look :rule)))
        (for i 1 (length rows)
          (def y (+ (look :pad-y) head-h (look :row-pad) (* (- i 1) row-h)))
          (var x (look :pad-x))
          (for c 0 cols
            (def gs ((glyph-rows i) c))
            (def offset (if (numeric c) (- (widths c) (* advance (length gs))) 0))
            (text gs (+ x offset) y (look :body) false)
            (+= x (+ (widths c) (look :gap)))))
        (return drawn (image/pixels-png px))))
    nil))

(var table-renders "How many table pictures this process has named." 0)

(defn render-table-image
  "ROWS -> the path of a PNG drawn of them in the temp directory, or nil
  when no picture can be drawn."
  [rows]
  (when-let [png (try (table-png rows) ([_] nil))]
    (def dir (or (os/getenv "TMPDIR") "/tmp"))
    (label done
      (for _ 0 64
        (def path (string dir "/nck-table-" (os/getpid) "-" (++ table-renders) ".png"))
        (unless (os/stat path)
          (spit path png)
          (return done path))))))

(var table-image-renderer
  "ROWS -> a PNG path, or nil when no picture can be drawn here."
  render-table-image)

(defn table-picture
  "ROWS -> a PNG path, or nil when the table is outside what a card draws
  or the renderer refuses."
  [rows]
  (when (and (<= (length rows) table-row-cap)
             (<= (max ;(map length rows)) table-column-cap)
             (not (find |(> (code-point-count $) table-cell-cap) (flatten rows))))
    (table-image-renderer rows)))

(defn answer-tables-as-images
  "[TEXT IMAGES]: TEXT with every table it carries replaced by a picture
  that rides the answer (IMAGES, in order) or, when none can be drawn, the
  rows in a fenced block. A table inside DRAWN (the platform's :tables)
  stays as written."
  [text &opt drawn]
  (if (not (string? text))
    [text nil]
    (try
      (let [blocks (answer-table-blocks text)]
        (if (empty? blocks)
          [text nil]
          (let [lines (table-split-lines text)
                out @[]
                images @[]]
            (var skip nil)
            (var cursor 0)
            (var left (get drawn :characters 0))
            (var replaced false)
            (defn copy [from below]
              (for i from below (unless (= i skip) (array/push out (lines i)))))
            (each [start end rows] blocks
              (def kept (table-drawn-there? rows drawn left))
              (def path (and (not kept) (table-picture rows)))
              (def before (and (pos? start) (lines (- start 1))))
              (def after (and (< (+ end 1) (length lines)) (lines (+ end 1))))
              (copy cursor start)
              (cond
                kept (do (-= left (table-cell-characters rows)) (copy start (+ end 1)))
                (not path) (do (array/push out "```") (copy start (+ end 1)) (array/push out "```"))
                (not (and before after)) nil
                (and (= "" before) (= "" after)) (set skip (+ end 1))
                (and (not (util/blank? before)) (not (util/blank? after))) (array/push out ""))
              (unless kept (set replaced true))
              (when path (array/push images path))
              (set cursor (+ end 1)))
            (copy cursor (length lines))
            (if (not replaced)
              [text nil]
              (let [joined (string/join out "\n")]
                [(if (util/blank? joined) "*(table attached)*" joined) images])))))
      ([e] (eprint "channel: reading answer tables failed: " e) [text nil]))))

(defn answer-tables-into-files
  "Before an answer posts: its tables drawn -- the text loses the raw pipe
  rows and the pictures join the answer's files. A table the platform
  draws itself (its :tables) stays as written."
  [host lane digest text]
  (if (and (string? text) (digest :turn-id))
    (try
      (let [[stripped images] (answer-tables-as-images text (get-in host [:platform :tables]))]
        (when (and images (not (empty? images)))
          (add-answer-files lane (digest :turn-id) images))
        stripped)
      ([e] (tasks/log (host :id) " answer tables for " (lane :session-id) " failed: " e) text))
    text))
