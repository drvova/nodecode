# term.janet -- pictures in a terminal: kitty graphics, sixel, block glyphs.
#
# SPDX-License-Identifier: MIT
#
# Copyright (C) 2025  Anthony Green <green@moxielogic.com>
# The kitty half is derived, through upstream's term/image.lisp, from
# cl-tuition's image.lisp (MIT; see NOTICE): an image is transmitted once
# (direct base64 PNG, chunked at 4096 bytes as the protocol requires) and
# placed by id.  The raster half is upstream's term/raster.lisp: where the
# kitty protocol is not spoken, SIXEL (the pixels quantized to a palette by
# median cut, one DCS string) or block glyphs (half blocks, sextants or
# octants, each cell two colours) need no transmission at all.  Both start
# from `raster-colors`, one packed RGB per pixel or -1 where it shows
# through.
#
# Which one a terminal gets is upstream's choice: kitty once the terminal
# answers the graphics query OK, else sixel when its DA1 answer lists 4,
# else blocks under a 256-colour or truecolor profile.  `probe-replies`
# reads those answers, which `probe` asks a POSIX terminal for.  The
# functions here answer escape strings; upstream's full-screen TUI placed
# them in a frame, the line-mode shell writes them at the cursor
# (`inline-image`).

(import ../util)
(import ../sys)
(import ./media)
(import ./fit)

(def- esc "\e")

(defn- push
  "Append each of XS to BUF, numbers as their decimal text."
  [buf & xs]
  (each x xs (buffer/push buf (if (number? x) (string/format "%d" x) x)))
  buf)

(defn- round-even [v]
  (def r (math/floor (+ v 0.5)))
  (if (and (= (- r v) 0.5) (odd? r)) (- r 1) r))

(defn utf8
  "The code point CP as UTF-8."
  [cp]
  (cond
    (< cp 0x80) (string/from-bytes cp)
    (< cp 0x800) (string/from-bytes (bor 0xC0 (brshift cp 6)) (bor 0x80 (band cp 0x3F)))
    (< cp 0x10000) (string/from-bytes (bor 0xE0 (brshift cp 12)) (bor 0x80 (band (brshift cp 6) 0x3F))
                                      (bor 0x80 (band cp 0x3F)))
    (string/from-bytes (bor 0xF0 (brshift cp 18)) (bor 0x80 (band (brshift cp 12) 0x3F))
                       (bor 0x80 (band (brshift cp 6) 0x3F)) (bor 0x80 (band cp 0x3F)))))

# ------------------------------------------------------------- the terminal

(defn multiplexer
  "The terminal multiplexer this process runs under: :tmux, :screen, or nil."
  [&opt getenv]
  (def env (or getenv os/getenv))
  (cond (env "TMUX") :tmux
        (string/has-prefix? "screen" (or (env "TERM") "")) :screen))

(defn color-profile
  "The colour profile the environment says: :truecolor, :ansi256, :ansi or
  :none (upstream's detect-color-profile). IS-TTY false is :none."
  [&named is-tty getenv]
  (def env (or getenv os/getenv))
  (def term (env "TERM"))
  (defn has [hay & needles]
    (and hay (some |(string/find $ (string/ascii-lower hay)) needles)))
  (cond
    (or (false? is-tty) (= term "dumb")) :none
    (env "NO_COLOR") :ansi
    (or (env "WT_SESSION") (env "TERM_PROGRAM")
        (has (env "COLORTERM") "truecolor" "24bit" "direct")
        (has term "truecolor" "24bit" "direct" "kitty" "ghostty" "wezterm" "alacritty" "foot" "konsole" "iterm"))
    :truecolor
    (has term "256color") :ansi256
    (has term "color" "ansi" "xterm" "screen") :ansi
    :ansi256))

(defn rgb-to-ansi256
  "The nearest xterm-256 index to R G B: the 6x6x6 cube against the grey ramp."
  [r g b]
  (defn cube [v] (cond (< v 48) 0 (< v 115) 1 (max 0 (min 5 (div (- v 35) 40)))))
  (def levels [0 0x5f 0x87 0xaf 0xd7 0xff])
  (def [cr cg cb] [(cube r) (cube g) (cube b)])
  (def gray (min 23 (div (+ r g b 6) 30)))
  (def gv (+ 8 (* 10 gray)))
  (defn d2 [a b c x y z] (+ (* (- a x) (- a x)) (* (- b y) (- b y)) (* (- c z) (- c z))))
  (if (<= (d2 r g b (levels cr) (levels cg) (levels cb)) (d2 r g b gv gv gv))
    (+ 16 (* 36 cr) (* 6 cg) cb)
    (+ 232 gray)))

(def ansi16
  "The sixteen base colours as xterm paints them."
  [[0 0 0] [205 0 0] [0 205 0] [205 205 0] [0 0 205] [205 0 205] [0 205 205] [229 229 229]
   [127 127 127] [255 0 0] [0 255 0] [255 255 0] [92 92 255] [255 0 255] [0 255 255] [255 255 255]])

(defn color-sgr
  "The SGR parameters for the packed RGB COLOR under PROFILE, foreground when
  FG; nil under :none."
  [color fg profile]
  (def r (band (brshift color 16) 255))
  (def g (band (brshift color 8) 255))
  (def b (band color 255))
  (case profile
    :truecolor (string (if fg 38 48) ";2;" r ";" g ";" b)
    :ansi256 (string (if fg 38 48) ";5;" (rgb-to-ansi256 r g b))
    :ansi (let [best (reduce (fn [best i]
                               (def [x y z] (ansi16 i))
                               (def d (+ (* (- r x) (- r x)) (* (- g y) (- g y)) (* (- b z) (- b z))))
                               (if (< d (best 1)) [i d] best))
                             [0 math/inf] (range 16))
                i (best 0)]
            (string (+ (if fg 30 40) (* 60 (div i 8)) (% i 8))))
    nil))

# ------------------------------------------------------------- kitty graphics

(var- kitty-id 0)

(def kitty-chunk-size "Base64 payload bytes per kitty graphics escape." 4096)

(defn png-size
  "[width height] from a PNG's IHDR, or nil."
  [b]
  (when (and b (>= (length b) 24) (= "\x89PNG\r\n\x1A\n" (string/slice b 0 8)) (= "IHDR" (string/slice b 12 16)))
    (defn be [at] (+ (* 16777216 (get b at)) (* 65536 (get b (+ at 1))) (* 256 (get b (+ at 2))) (get b (+ at 3))))
    (def w (be 16)) (def h (be 20))
    (when (and (pos? w) (pos? h)) [w h])))

(defn kitty-transmit
  "Transmit ENCODED, a base64 PNG, under a fresh id: => [escapes image],
  IMAGE a table {:protocol :kitty :id :width :height} carrying the pixel
  size its PNG header declares. The first chunk carries the keys (and m=1
  when more follow); the rest m= alone."
  [encoded]
  (def size (png-size (try (util/base64-decode encoded) ([_] nil))))
  (def id (++ kitty-id))
  (def len (length encoded))
  (def dims (if size (string ",s=" (size 0) ",v=" (size 1)) ""))
  (def out @"")
  (var start 0)
  (while (< start (max len 1))
    (def end (min (+ start kitty-chunk-size) len))
    (if (zero? start)
      (push out esc "_Gf=100" dims ",i=" id (if (< end len) ",m=1" "") ";"
                   (string/slice encoded 0 end) esc "\\")
      (push out esc "_Gm=" (if (= end len) 0 1) ";" (string/slice encoded start end) esc "\\"))
    (+= start kitty-chunk-size))
  [(string out) @{:protocol :kitty :id id :width (get size 0) :height (get size 1)}])

(defn place-image
  "Show IMAGE at cell X, Y (zero-based): the cursor there, then a kitty
  image's a=p with the geometry it was given -- each key omitted when its
  argument is nil, COLUMNS and ROWS the cell box (c and r), CROP-Y and
  CROP-HEIGHT the source rectangle -- and C=1 so the cursor does not move;
  or a sixel's own string. A block picture is cells, never a placement:
  the empty string. With X nil the image goes at the cursor, which moves
  past it, as a line-mode shell wants."
  [image x y &named rows columns placement-id crop-y crop-height]
  (def at (if x (string esc "[" (+ 1 y) ";" (+ 1 x) "H") ""))
  (case (image :protocol)
    :kitty (string at esc "_Ga=p,i=" (image :id)
                   (if placement-id (string ",p=" placement-id) "")
                   (if columns (string ",c=" columns) "")
                   (if rows (string ",r=" rows) "")
                   (if (and crop-height crop-y) (string ",y=" crop-y) "")
                   (if crop-height (string ",h=" crop-height) "")
                   (if x ",C=1" "") esc "\\")
    :sixel (string at (image :data))
    ""))

(defn delete-placements
  "Remove a kitty IMAGE's placements, or just PLACEMENT-ID, keeping its data."
  [image &opt placement-id]
  (if (= :kitty (image :protocol))
    (string esc "_Ga=d,d=i,i=" (image :id) (if placement-id (string ",p=" placement-id) "") esc "\\")
    ""))

(def clear-kitty-images "Delete every image and placement the terminal holds." (string esc "_Ga=d" esc "\\"))

(defn kitty-query
  "The kitty graphics query: the query action over one RGB pixel, so a
  terminal that speaks it answers OK. Nothing behind a multiplexer
  (MUX, the one this process runs under), which would take the bare APC as
  a title."
  [&opt mux]
  (if mux "" (string esc "_Gi=1,s=1,v=1,a=q,t=d,f=24;AAAA" esc "\\")))

(def attributes-query
  "Ask for the cell size in pixels (XTWINOPS 16), the terminal's name and
  version (XTVERSION), then its primary device attributes (DA1), whose 4
  says it draws sixel. Every terminal answers DA1, in order, so its answer
  also says an earlier kitty query went unanswered."
  (string esc "[16t" esc "[>q" esc "[c"))

(def cell-size-query "Ask for the cell size in pixels alone." (string esc "[16t"))

(defn probe-replies
  "What a terminal answered the queries in TEXT: {:kitty true when it said
  OK to the graphics query, :attributes the DA1 numbers, :name its XTVERSION
  name, :cell [width height] in pixels}; keys absent for what it did not say."
  [text]
  (def out @{})
  (when-let [m (peg/match ~(any (+ (* "\e_G" (<- (to "\e\\"))) 1)) text)]
    (each payload m (put out :kitty (or (out :kitty) (truthy? (string/find ";OK" payload))))))
  (when-let [m (peg/match ~(any (+ (* "\e[?" (<- (any (set "0123456789;"))) "c") 1)) text)]
    (unless (empty? m)
      (put out :attributes (map scan-number (filter |(not= "" $) (string/split ";" (last m)))))))
  (when-let [m (peg/match ~(any (+ (* "\eP>|" (<- (to "\e\\"))) 1)) text)]
    (unless (empty? m) (put out :name (first m))))
  (when-let [m (peg/match ~(any (+ (* "\e[6;" (<- :d+) ";" (<- :d+) "t") 1)) text)]
    (when (>= (length m) 2)
      (def h (scan-number (m 0))) (def w (scan-number (m 1)))
      (when (and (pos? w) (pos? h)) (put out :cell [w h]))))
  out)

(defn image-protocol
  "How a terminal is given a picture, from its REPLIES (`probe-replies`):
  :kitty once it said OK; once it answered DA1, :sixel when that listed 4
  and no multiplexer (MUX) answered for it, else :blocks where PROFILE draws
  block glyphs (:truecolor or :ansi256); nil otherwise."
  [replies profile &opt mux]
  (cond
    (replies :kitty) :kitty
    (nil? (replies :attributes)) nil
    (and (index-of 4 (replies :attributes)) (nil? mux)) :sixel
    (or (= profile :truecolor) (= profile :ansi256)) :blocks))

(def vte-octants-version
  "The VTE (as XTVERSION names it, VTE(8401) for 0.84.1) that first draws
  octants itself, whatever its font: 0.78."
  7800)

(defn block-cell
  "The pixels [width height] one cell of a block picture holds: octants
  [2 4] where the terminal draws them itself (VTE from 0.78, by NAME), sextants
  [2 3] where it draws those (Alacritty, by TERM or ALACRITTY-WINDOW, outside
  a multiplexer), else half blocks [1 2]."
  [name &named term alacritty-window mux]
  (def term (or term (os/getenv "TERM") ""))
  (def version (when name (peg/match ~(* "VTE(" (<- :d+) ")") name)))
  (cond
    (and version (>= (scan-number (version 0)) vte-octants-version)) [2 4]
    (and (nil? mux) (or (string/has-prefix? "alacritty" term) (and (nil? name) alacritty-window))) [2 3]
    [1 2]))

# ------------------------------------------------------------- pixels to colours

(defn raster-colors
  "One packed RGB per pixel of DATA, WIDTH x HEIGHT pixels of CHANNELS
  samples (1 gray, 2 gray and alpha, 3 RGB, 4 RGBA): -1 where a pixel is
  less than half opaque, and a partly transparent one laid over CANVAS, an
  [r g b], or over black. Half opaque is the line because a cell can only
  show a pixel or what is under it."
  [data width height channels &opt canvas]
  (def [cr cg cb] (or canvas [0 0 0]))
  (def n (* width height))
  (def out (array/new-filled n 0))
  (defn over [v c a] (round-even (/ (+ (* v a) (* c (- 255 a))) 255)))
  (for i 0 n
    (def at (* i channels))
    (def gray (< channels 3))
    (def r (get data at))
    (def g (if gray r (get data (+ at 1))))
    (def b (if gray r (get data (+ at 2))))
    (def a (case channels 2 (get data (+ at 1)) 4 (get data (+ at 3)) 255))
    (put out i (cond (< a 128) -1
                     (= a 255) (+ (* 65536 r) (* 256 g) b)
                     (+ (* 65536 (over r cr a)) (* 256 (over g cg a)) (over b cb a)))))
  out)

# ------------------------------------------------------------- a palette
# Median cut over a 15-bit histogram: the colours are binned at five bits a
# channel, and boxes of bins are halved at their weighted median along their
# widest channel until there are as many as registers.  A chart or a
# screenshot, which has fewer bins than that, keeps every colour it has.

(def sixel-colors "Colour registers a sixel image uses at most." 256)

(defn- bin-of [c]
  (bor (blshift (band (brshift c 19) 31) 10) (blshift (band (brshift c 11) 31) 5) (band (brshift c 3) 31)))

(defn- bin-channel [bin ch] (band (brshift bin (* 5 (- 2 ch))) 31))

(defn- widest-channel [box]
  (var best 0) (var rng -1)
  (for ch 0 3
    (var lo 31) (var hi 0)
    (each bin box (def v (bin-channel bin ch)) (set lo (min lo v)) (set hi (max hi v)))
    (when (> (- hi lo) rng) (set best ch) (set rng (- hi lo))))
  [best rng])

(defn- split-box [box counts]
  (def [ch] (widest-channel box))
  (def sorted (sort-by |(bin-channel $ ch) (array ;box)))
  (def half (/ (sum (map |(counts $) sorted)) 2))
  (var seen 0)
  (var cut (- (length sorted) 2))
  (for i 0 (- (length sorted) 1)
    (+= seen (counts (sorted i)))
    (when (>= seen half) (set cut i) (break)))
  [(slice sorted 0 (+ cut 1)) (slice sorted (+ cut 1))])

(defn quantize-colors
  "COLORS, packed RGBs with -1 for a clear pixel, brought to at most LIMIT
  colours: [indices palette], INDICES one palette index per pixel (-1 where
  clear), PALETTE an array of [r g b], each its bins' pixels' mean. The box
  split next is the one spread widest, so a few pixels of a far colour keep
  a register of their own."
  [colors &opt limit]
  (def limit (or limit sixel-colors))
  (def counts (array/new-filled 32768 0))
  (def sums (array/new-filled (* 3 32768) 0))
  (each c colors
    (unless (neg? c)
      (def bin (bin-of c))
      (put counts bin (+ 1 (counts bin)))
      (def s (* 3 bin))
      (put sums s (+ (sums s) (band (brshift c 16) 255)))
      (put sums (+ s 1) (+ (sums (+ s 1)) (band (brshift c 8) 255)))
      (put sums (+ s 2) (+ (sums (+ s 2)) (band c 255)))))
  (var boxes @[(filter |(pos? (counts $)) (range 32768))])
  (while (< (length boxes) limit)
    (var best nil) (var best-range 0)
    (each box boxes
      (def [_ r] (widest-channel box))
      (when (and (> (length box) 1) (> r best-range)) (set best box) (set best-range r)))
    (unless best (break))
    (def [lower upper] (split-box best counts))
    (set boxes (array/concat @[lower upper] (filter |(not= $ best) boxes))))
  (def map-of (array/new-filled 32768 -1))
  (def palette @[])
  (each box boxes
    (unless (empty? box)
      (var n 0) (var r 0) (var g 0) (var b 0)
      (def index (length palette))
      (each bin box
        (+= n (counts bin))
        (+= r (sums (* 3 bin))) (+= g (sums (+ 1 (* 3 bin)))) (+= b (sums (+ 2 (* 3 bin))))
        (put map-of bin index))
      (array/push palette [(round-even (/ r n)) (round-even (/ g n)) (round-even (/ b n))])))
  [(map |(if (neg? $) -1 (map-of (bin-of $))) colors) palette])

# ------------------------------------------------------------- sixel

(defn sixel-data
  "The DCS string that draws HEIGHT rows of INDICES (palette indices WIDTH a
  row, -1 for clear) from row TOP, at the cursor: 1:1 pixels, the PALETTE
  in registers by percentage, clear pixels left as the cells under them.
  Each band of six rows is one line per colour present in it, `$' between
  them and `-' to the next band, every line cut at its last set bit."
  [indices palette width height &opt top]
  (def top (or top 0))
  (def ncol (length palette))
  (def bits (buffer/new-filled (* (max ncol 1) width) 0))
  (def present (buffer/new-filled (max ncol 1) 0))
  (def out @"")
  (push out esc "P0;1;0q\"1;1;" width ";" height)
  (eachp [reg [r g b]] palette
    (push out "#" reg ";2;" (round-even (/ (* r 100) 255)) ";" (round-even (/ (* g 100) 255))
                 ";" (round-even (/ (* b 100) 255))))
  (defn run [ch count]
    (if (> count 3)
      (push out "!" count (string/from-bytes ch))
      (repeat count (buffer/push-byte out ch))))
  (var strip 0)
  (while (< strip height)
    (def used @[])
    (for y strip (min height (+ strip 6))
      (def bit (blshift 1 (- y strip)))
      (for x 0 width
        (def color (indices (+ (* (+ top y) width) x)))
        (unless (neg? color)
          (when (zero? (get present color))
            (put present color 1)
            (array/push used color))
          (def at (+ (* color width) x))
          (put bits at (bor bit (get bits at))))))
    (sort used)
    (eachp [k color] used
      (def start (* color width))
      (var end start)
      (var x (+ start width -1))
      (while (>= x start)
        (unless (zero? (get bits x)) (set end (+ x 1)) (break))
        (-- x))
      (push out "#" color)
      (var run-ch nil) (var count 0)
      (for x start end
        (def ch (+ 63 (get bits x)))
        (if (= ch run-ch) (++ count)
          (do (when run-ch (run run-ch count)) (set run-ch ch) (set count 1))))
      (when run-ch (run run-ch count))
      (when (< k (- (length used) 1)) (buffer/push out "$"))
      (for x start (+ start width) (put bits x 0))
      (put present color 0))
    (when (< (+ strip 6) height) (buffer/push out "-"))
    (+= strip 6))
  (buffer/push out esc "\\")
  (string out))

# ------------------------------------------------------------- block glyphs

(def- upper-half (utf8 0x2580))
(def- lower-half (utf8 0x2584))

(defn- cached-sgr [sgr]
  (def cache @{})
  (fn [color fg]
    (def key (if fg color (- -2 color)))
    (or (cache key) (let [v (sgr color fg)] (put cache key v) v))))

(defn half-block-grid
  "COLORS, WIDTH x HEIGHT packed RGBs with -1 for clear, as cells: an array
  of rows, each WIDTH entries, nil where both of a cell's pixels are clear,
  else [char fg bg]: the upper half block over the lower pixel's ground, or
  one half alone over :keep, the cell's own ground. SGR answers a packed
  colour's SGR text, foreground when its second argument is true."
  [colors width height sgr]
  (def text (cached-sgr sgr))
  (def rows @[])
  (var top 0)
  (while (< top height)
    (def row @[])
    (for x 0 width
      (def up (colors (+ (* top width) x)))
      (def down (if (< (+ top 1) height) (colors (+ (* (+ top 1) width) x)) -1))
      (array/push row
                  (cond (and (neg? up) (neg? down)) nil
                        (neg? down) [upper-half (text up true) :keep]
                        (neg? up) [lower-half (text down true) :keep]
                        [upper-half (text up true) (text down false)])))
    (array/push rows row)
    (+= top 2))
  rows)

# Octants and sextants: a cell of 2 x 4 (or 2 x 3) pixels, each the cell's
# foreground or its ground.  Unicode numbers a cell's pixels 1 2 / 3 4 / 5 6
# / 7 8 and encodes the patterns in rising order of the mask that sets bit
# N-1 for pixel N, leaving out the ones an older block already draws.

(defn- cells-mask [cells]
  (var m 0)
  (each d cells (+= m (blshift 1 (- d (chr "1")))))
  m)

(def- mosaic-block-elements
  [["" 0x20] ["1234" 0x2580] ["5678" 0x2584] ["1357" 0x258C] ["2468" 0x2590]
   ["13" 0x2598] ["24" 0x259D] ["57" 0x2596] ["68" 0x2597] ["1368" 0x259A] ["2457" 0x259E]
   ["123457" 0x259B] ["123468" 0x259C] ["135678" 0x2599] ["245678" 0x259F]
   ["78" 0x2582] ["345678" 0x2586] ["12345678" 0x2588]])

(def- sextant-block-elements [["" 0x20] ["135" 0x258C] ["246" 0x2590] ["123456" 0x2588]])

(defn- mosaic-glyphs [pixels first elements elsewhere]
  (def table (array/new-filled (blshift 1 pixels) nil))
  (def skip (array/concat (map |(cells-mask ($ 0)) elements) (map cells-mask elsewhere)))
  (each [cells cp] elements (put table (cells-mask cells) (utf8 cp)))
  (var code first)
  (for mask 0 (length table)
    (unless (index-of mask skip)
      (put table mask (utf8 code))
      (++ code)))
  table)

(def- octant-glyphs (mosaic-glyphs 8 0x1CD00 mosaic-block-elements ["1" "2" "7" "8" "12" "35" "46" "123456"]))
(def- sextant-glyphs (mosaic-glyphs 6 0x1FB00 sextant-block-elements []))

(defn- logcount [v] (var n 0) (var x v) (while (pos? x) (+= n (band x 1)) (set x (brshift x 1))) n)

(defn- nearest-glyph-masks
  "For each mask, itself when GLYPHS draws it, else the drawn mask fewest
  pixels away, of those the one with more pixels: a cell with clear pixels
  cannot swap its colours."
  [glyphs]
  (def drawn (filter |(glyphs $) (range (length glyphs))))
  (seq [mask :range [0 (length glyphs)]]
    (if (glyphs mask) mask
      (do
        (var best nil) (var distance nil)
        (each other drawn
          (def d (logcount (bxor mask other)))
          (when (or (nil? best) (< d distance) (and (= d distance) (> (logcount other) (logcount best))))
            (set best other) (set distance d)))
        best))))

(def- octant-nearest (nearest-glyph-masks octant-glyphs))
(def- sextant-nearest (nearest-glyph-masks sextant-glyphs))

(defn- color-distance [a b]
  (def dr (- (band (brshift a 16) 255) (band (brshift b 16) 255)))
  (def dg (- (band (brshift a 8) 255) (band (brshift b 8) 255)))
  (def db (- (band a 255) (band b 255)))
  (+ (* 2 dr dr) (* 4 dg dg) (* 3 db db)))

(defn- mean-color [pixels mask want]
  (var r 0) (var g 0) (var b 0) (var n 0)
  (for i 0 (length pixels)
    (when (= want (band (brshift mask i) 1))
      (def c (pixels i))
      (+= r (band (brshift c 16) 255)) (+= g (band (brshift c 8) 255)) (+= b (band c 255)) (++ n)))
  (+ (* 65536 (round-even (/ r n))) (* 256 (round-even (/ g n))) (round-even (/ b n))))

(defn- two-colors
  "PIXELS, opaque packed RGBs, split in two by two-means seeded with the pair
  farthest apart: [mask foreground background], MASK's pixels nearer the
  foreground; every pixel when they are one colour."
  [pixels]
  (def n (length pixels))
  (var far 0) (var sa 0) (var sb 0)
  (for i 0 n
    (for j (+ i 1) n
      (def d (color-distance (pixels i) (pixels j)))
      (when (> d far) (set far d) (set sa i) (set sb j))))
  (if (zero? far)
    [(- (blshift 1 n) 1) (pixels 0) (pixels 0)]
    (do
      (var a (pixels sa)) (var b (pixels sb)) (var mask 0)
      (for _ 0 4
        (var next 0)
        (for i 0 n
          (when (<= (color-distance (pixels i) a) (color-distance (pixels i) b))
            (+= next (blshift 1 i))))
        (when (or (= next mask) (zero? next) (= next (- (blshift 1 n) 1))) (break))
        (set mask next)
        (set a (mean-color pixels mask 1))
        (set b (mean-color pixels mask 0)))
      [mask a b])))

(defn mosaic-grid
  "COLORS, WIDTH x HEIGHT packed RGBs with -1 for clear, as cells of CELL,
  [2 4] octants or [2 3] sextants, laid out as `half-block-grid` lays its
  own: nil where all a cell's pixels are clear, else [char fg bg], its
  pixels split between two colours, or between their mean and :keep where
  some are clear."
  [colors width height sgr cell]
  (def [cw ch] cell)
  (def octants (= ch 4))
  (def glyphs (if octants octant-glyphs sextant-glyphs))
  (def nearest (if octants octant-nearest sextant-nearest))
  (def n (* cw ch))
  (def full (- (blshift 1 n) 1))
  (def pixels (array/new-filled n 0))
  (def text (cached-sgr sgr))
  (def rows @[])
  (var top 0)
  (while (< top height)
    (def row @[])
    (var left 0)
    (while (< left width)
      (var opaque 0)
      (for i 0 n
        (def x (+ left (% i cw)))
        (def y (+ top (div i cw)))
        (put pixels i (if (and (< x width) (< y height)) (colors (+ (* y width) x)) -1))
        (unless (neg? (pixels i)) (set opaque (bor opaque (blshift 1 i)))))
      (array/push row
                  (cond
                    (zero? opaque) nil
                    (not= opaque full)
                    [(glyphs (nearest opaque)) (text (mean-color pixels opaque 1) true) :keep]
                    (let [[mask fg bg] (two-colors pixels)]
                      (if (glyphs mask)
                        [(glyphs mask) (text fg true) (text bg false)]
                        [(glyphs (bxor mask full)) (text bg true) (text fg false)]))))
      (+= left cw))
    (array/push rows row)
    (+= top ch))
  rows)

(defn grid-text
  "A block GRID as lines a line-mode terminal prints: each cell its SGR
  colours and glyph, a :keep ground the terminal's default, a clear cell a
  space; every line reset at its end."
  [grid]
  (def out @"")
  (each row grid
    (each cell row
      (if (nil? cell)
        (buffer/push out esc "[0m ")
        (let [[char fg bg] cell]
          (buffer/push out esc "[0;" fg (if (= bg :keep) "" (string ";" bg)) "m" char))))
    (buffer/push out esc "[0m\n"))
  (string out))

# ------------------------------------------------------------- sizing

(def preview-rows-default "Rows an image's preview takes when its size is unknown." 8)
(def preview-max-rows "The most rows an image's preview takes." 16)

(defn preview-rows
  "Rows the preview of a WIDTH x HEIGHT image takes in a frame COLUMNS wide:
  its own aspect at a nominal cell 18 pixels tall and twice as tall as wide,
  never taller than its pixels ask for, nor than `preview-max-rows`, nor so
  tall that its width would run past the frame."
  [width height columns]
  (def cols (max 8 (- columns 4)))
  (if (and width height (pos? width) (pos? height))
    (max 1 (min preview-max-rows (div (+ height 17) 18) (div (* cols height) (* 2 width))))
    preview-rows-default))

(defn kitty-box
  "The cell box [columns rows] a kitty image of WIDTH x HEIGHT pixels is
  drawn in, under a band ROWS tall in a frame COLUMNS wide, CELL the
  terminal's [width height] in pixels: the band's rows when the width they
  want fits, else every column and the rows that keep the aspect; [nil
  ROWS] with no cell size, for the terminal to derive the width."
  [width height rows columns cell]
  (if (and cell width height (pos? width) (pos? height))
    (let [[cwid chei] cell
          wide (max 1 (round-even (/ (* rows chei width) (* height cwid))))]
      (if (<= wide columns) [wide rows]
        [columns (max 1 (min rows (round-even (/ (* columns cwid height) (* width chei)))))]))
    [nil rows]))

(def sixel-cell-pixels
  "The cell [width height] in pixels a sixel is scaled to where the terminal
  never said its own: the VT340's."
  [10 20])

(defn raster-size
  "The pixel size [tw th] a W x H picture is drawn at as a raster in ROWS
  rows COLUMNS wide under CELL ([width height] pixels a cell), each pixel
  ASPECT times as tall as wide: the band's height, never wider than the
  columns, never larger than the picture (upstream's raster-image)."
  [w h rows columns cell &opt aspect]
  (def aspect (or aspect 1))
  (def [cw ch] cell)
  (var th (min h (* rows ch)))
  (var tw (round-even (/ (* w th aspect) h)))
  (when (> tw w)
    (set tw w)
    (set th (max 1 (min th (round-even (/ h aspect))))))
  (set tw (max 1 tw))
  (when (> tw (* columns cw))
    (set tw (* columns cw))
    (set th (max 1 (min h (round-even (/ (* h tw) (* w aspect)))))))
  [tw th])

# ------------------------------------------------------------- line mode

(defn inline-image
  "The text that draws image bytes B (PNG, JPEG, GIF or WebP) at the cursor
  of a line-mode terminal COLUMNS wide, as PROTOCOL (`image-protocol`) gives
  pictures: a kitty transmission and placement, a sixel, or block-glyph
  lines, sized as upstream sizes a preview band (`preview-rows`), then a
  newline. CELL is the terminal's cell in pixels when it said, NAME its
  XTVERSION name, PROFILE its colour profile. nil when nothing here decodes
  B or PROTOCOL is nil."
  [b protocol columns &named cell name profile mux]
  (when protocol
    (def kind (media/media-type b))
    (def px (when kind (try (fit/image-pixels b kind) ([_] nil))))
    (when px
      (def px (if (= kind "image/jpeg") (fit/orient-pixels px (fit/jpeg-orientation b)) px))
      (def w (px :width))
      (def h (px :height))
      (def rows (preview-rows w h columns))
      (def cols (max 8 (- columns 4)))
      (case protocol
        :kitty
        (let [[tw th] (raster-size w h rows cols (or cell sixel-cell-pixels))
              small (fit/shrink-pixels px tw th)
              [escapes image] (kitty-transmit (util/base64-encode (fit/pixels-png small)))
              [bc br] (kitty-box tw th rows cols cell)]
          (string escapes (place-image image nil nil :columns bc :rows br) "\n"))
        :sixel
        (let [[tw th] (raster-size w h rows cols (or cell sixel-cell-pixels))
              small (fit/shrink-pixels px tw th)
              colors (raster-colors (small :data) tw th (small :channels))
              [indices palette] (quantize-colors colors)]
          (string (sixel-data indices palette tw th) "\n"))
        :blocks
        (let [bcell (block-cell name :mux mux :alacritty-window (os/getenv "ALACRITTY_WINDOW_ID"))
              [tw th] (raster-size w h rows cols bcell (/ (* 2 (bcell 0)) (bcell 1)))
              small (fit/shrink-pixels px tw th)
              colors (raster-colors (small :data) tw th (small :channels))
              sgr (fn [c fg] (color-sgr c fg (or profile :truecolor)))
              grid (if (deep= bcell [1 2])
                     (half-block-grid colors tw th sgr)
                     (mosaic-grid colors tw th sgr bcell))]
          (grid-text grid))
        nil))))

(defn probe
  "Ask the terminal on /dev/tty the kitty graphics query and the attribute
  queries, and read its answers until its DA1 arrives or TIMEOUT seconds
  (default 1) pass: `probe-replies` of what came back. The terminal is put
  in raw mode for the read and restored after. {} where there is no POSIX
  terminal to ask."
  [&opt timeout]
  (default timeout 1)
  (def mux (multiplexer))
  (if (or (= :windows (os/which)) (not (os/isatty stdin)) (not (os/isatty stdout)))
    @{}
    (do
      (def saved (string/trim (or (get (util/run ["sh" "-c" "stty -g < /dev/tty"]) :out) "")))
      (if (empty? saved) @{}
        (do
          (util/run ["sh" "-c" "stty -icanon -echo min 1 < /dev/tty"])
          (def tty (try (os/open "/dev/tty" :r) ([_] nil)))
          (def got @"")
          (defer (do (when tty (:close tty)) (util/run ["sh" "-c" (string "stty " saved " < /dev/tty")]))
            (when tty
              (prin (kitty-query mux) attributes-query)
              (flush)
              (def deadline (+ (os/clock) timeout))
              (while (and (< (os/clock) deadline)
                          (not (peg/find ~(* "\e[?" (any (set "0123456789;")) "c") got)))
                (try (ev/read tty 256 got (max 0.01 (- deadline (os/clock)))) ([_] (break))))))
          (put (probe-replies got) :multiplexer mux))))))

(defn terminal-columns
  "The columns of the terminal on /dev/tty, by stty (on Windows the
  console's window), else $COLUMNS, else 80."
  []
  (def size (unless (= :windows (os/which))
              (try (get (util/run ["sh" "-c" "stty size < /dev/tty 2>/dev/null"]) :out) ([_] nil))))
  (def m (when size (peg/match ~(* :d+ :s+ (<- :d+)) size)))
  (def n (if (= :windows (os/which))
           (get (try (sys/console-size) ([_] nil)) 0)
           (when m (scan-number (m 0)))))
  (def env (scan-number (or (os/getenv "COLUMNS") "")))
  (cond (and n (pos? n)) n
        (and env (pos? env)) env
        80))

(defn shell-graphics
  "What the line-mode shell draws pictures with, asked of the terminal once:
  {:protocol :cell :name :profile :mux}, :protocol nil where it draws none."
  []
  (def profile (color-profile :is-tty (os/isatty stdout)))
  (def replies (if (= profile :none) @{} (probe)))
  (def mux (replies :multiplexer))
  @{:protocol (image-protocol replies profile mux) :cell (replies :cell)
    :name (replies :name) :profile profile :mux mux})
