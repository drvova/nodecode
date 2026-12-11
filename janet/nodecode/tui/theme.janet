# theme.janet -- the terminal design system: palette, tones, profile, wrap.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/theme.lisp.  Everything here is pure but for the
# environment read that resolves the colour profile.  An rgb is a tuple
# [r g b]; a style is a struct with optional :fg/:bg rgbs and the
# attributes :bold :dim :italic :underline :strike (struct equality is by
# value, which is what lets the SGR and dim caches key on a style).
#
# Text is UTF-8 bytes in this port: every offset below (fragments, hidden
# markers, spans) is a byte offset on a codepoint boundary where upstream
# counts characters.
#
# The compiled-in defaults below are upstream's own fallback palette; the
# theme catalog (general.theme, the bundled and the operator's themes.json,
# the per-theme answer hues) lives in themes.janet, which replaces
# `palette' when a theme is engaged.

(import ../term/width)
(import ../image/term :as picture)

(defn vstyle
  "One resolved style: optional fg/bg rgb plus attributes."
  [&named fg bg bold dim italic underline strike]
  (def t @{})
  (when fg (put t :fg (tuple ;fg)))
  (when bg (put t :bg (tuple ;bg)))
  (each [k v] [[:bold bold] [:dim dim] [:italic italic] [:underline underline] [:strike strike]]
    (when v (put t k true)))
  (table/to-struct t))

(defn style-with
  "A copy of STYLE with the given slots replaced; an attribute given as
  false clears it."
  [style & kvs]
  (def t (merge (or style {})))
  (each [k v] (partition 2 kvs)
    (cond (or (= k :fg) (= k :bg)) (when v (put t k v))
          v (put t k true)
          (put t k nil)))
  (table/to-struct t))

# --------------------------------------------------------------- the palette

(def tones
  "Every colour the UI paints: tone keyword -> the compiled-in default style
  (upstream's *tones*, its theme-key chains dropped with the catalog)."
  {:background (vstyle :bg [28 31 38])
   :foreground (vstyle :fg [235 238 244])
   :title (vstyle :fg [242 244 248] :bold true)
   :session-title (vstyle :fg [246 192 117])
   :chrome (vstyle :fg [210 214 222])
   :muted (vstyle :fg [142 150 164])
   :composer (vstyle :fg [235 238 244] :bg [61 65 74])
   :dialog-accent (vstyle :fg [235 238 244])
   :own-model (vstyle :fg [130 214 176])
   :assistant (vstyle :fg [130 214 176])
   :success (vstyle :fg [130 214 176])
   :user (vstyle :fg [132 178 255])
   :steer-preview (vstyle :fg [142 150 164] :dim true)
   :tool (vstyle :fg [228 184 96])
   :disclosure-hover (vstyle :fg [232 78 14])
   :thought (vstyle :fg [96 140 228])
   :system (vstyle :fg [178 184 196])
   :danger (vstyle :fg [255 126 126])
   :section (vstyle :fg [162 170 184] :bg [24 27 34] :bold true)
   :approval (vstyle :fg [255 206 115] :bg [45 38 24] :bold true)
   :selection (vstyle :fg [242 244 248] :bg [58 63 76])
   :hover (vstyle :bg [41 45 55])
   :user-block (vstyle :fg [235 238 244] :bg [61 65 74])
   :user-block-hover (vstyle :fg [235 238 244] :bg [87 91 100])
   :system-block (vstyle :fg [178 184 196] :bg [35 39 48])
   :diagnostic-block (vstyle :fg [255 126 126] :bg [76 42 41])
   :toast (vstyle :fg [210 214 222] :bg [45 49 58])
   :toast-hover (vstyle :fg [210 214 222] :bg [55 59 68])
   :toast-danger (vstyle :fg [255 126 126])
   :scrollbar-track (vstyle :bg [35 39 48])
   :scrollbar-thumb (vstyle :fg [142 150 164] :bg [58 63 76])
   :scrollbar-rail (vstyle :fg [58 63 76])
   :composer-steer (vstyle :fg [235 238 244] :bg [69 58 46])
   :key-chip (vstyle :fg [242 244 248] :bg [87 91 100])
   :panel-lift (vstyle :bg [78 82 91])
   :sheet (vstyle :fg [235 238 244] :bg [35 39 48])
   :sheet-rail (vstyle :fg [210 214 222] :bg [30 33 41])
   :sheet-focus (vstyle :fg [235 238 244] :bg [49 54 65])
   :sheet-chip (vstyle :fg [210 214 222] :bg [58 63 76])
   :sheet-chip-set (vstyle :fg [246 192 117] :bg [69 58 46])
   :sheet-chip-on (vstyle :fg [28 31 38] :bg [246 192 117])
   :sheet-restart (vstyle :fg [255 206 115])
   :sheet-undone (vstyle :fg [142 150 164] :dim true)
   :sheet-ask (vstyle :fg [235 238 244] :bg [69 58 46])
   :diff-added (vstyle :fg [130 214 176])
   :diff-removed (vstyle :fg [255 126 126])
   :diff-added-line (vstyle :bg [40 56 52])
   :diff-removed-line (vstyle :bg [58 42 45])
   :diff-added-emphasis (vstyle :fg [130 214 176] :bg [62 92 86])
   :diff-removed-emphasis (vstyle :fg [255 126 126] :bg [101 61 68])
   :diff-added-word (vstyle :fg [235 238 244] :bg [62 92 86])
   :diff-removed-word (vstyle :fg [235 238 244] :bg [101 61 68])
   :syntax-keyword (vstyle :fg [71 208 177] :bold true)
   :syntax-string (vstyle :fg [110 168 255])
   :syntax-type (vstyle :fg [90 175 255])
   :syntax-function (vstyle :fg [232 236 244])
   :syntax-number (vstyle :fg [255 198 93])
   :syntax-comment (vstyle :fg [134 145 160])
   :syntax-punctuation (vstyle :fg [112 123 139])
   :syntax-constant (vstyle :fg [168 176 188])
   :syntax-builtin (vstyle :fg [94 201 123])
   :syntax-operator (vstyle :fg [168 176 188])
   :syntax-flag (vstyle :fg [200 160 255])
   :syntax-variable (vstyle :fg [255 198 93])
   :syntax-command (vstyle :fg [253 186 116])
   :inline-strong (vstyle :fg [253 179 118] :bold true)
   :chip (vstyle :bg [77 48 26])
   :list-mark (vstyle :fg [207 119 48])
   :heading (vstyle :fg [188 220 245] :bold true)
   :heading-band (vstyle :bg [29 55 75])
   :title-band (vstyle :bg [33 71 100])
   :subheading (vstyle :fg [145 196 238] :bold true)
   :inline-code (vstyle :fg [127 176 215])
   :code-path (vstyle :fg [145 196 238])
   :code-quiet (vstyle :fg [91 133 166])
   :markdown-bar (vstyle :fg [104 152 190])
   :markdown-line (vstyle :fg [69 93 112])
   :slab (vstyle :bg [27 33 37])
   :thought-strong (vstyle :fg [155 194 232] :bold true)
   :link (vstyle :fg [110 168 255])
   :warn (vstyle :fg [253 186 116])
   :lane-recognised (vstyle :fg [130 214 176])
   :lane-unresolved (vstyle :fg [253 186 116])
   :context-prompt (vstyle :fg [210 214 222])
   :context-tools (vstyle :fg [130 214 176])
   :context-index (vstyle :fg [246 192 117])
   :context-notes (vstyle :fg [124 201 16])
   :context-free (vstyle :fg [41 37 36])
   :context-zone (vstyle :fg [90 44 24])
   :context-other (vstyle :fg [87 83 78])})

(defn default-palette
  "A fresh palette carrying the compiled-in defaults."
  []
  (def t (merge tones))
  (put t :selection-ground (t :background))
  t)

(var palette "Tone keyword -> style: one authority for every colour the UI paints." (default-palette))

(defn style-for-tone
  "The named palette style, or TONE itself when it is already a style.
  Unknown tones fall back to :foreground."
  [tone]
  (if (dictionary? tone) tone (or (palette tone) (palette :foreground))))

# --------------------------------------- blending, contrast, the dim primitive

(defn blend-rgb
  "PERCENT parts FG over BG, integer math rounded."
  [fg bg percent]
  (cond (nil? fg) bg
        (nil? bg) fg
        (tuple ;(map (fn [f b] (math/floor (/ (+ (* f percent) (* b (- 100 percent)) 50) 100))) fg bg))))

(defn relative-luminance
  "WCAG relative luminance of RGB, 0 for black to 1 for white."
  [rgb]
  (defn lin [c] (def s (/ c 255))
    (if (<= s 0.03928) (/ s 12.92) (math/pow (/ (+ s 0.055) 1.055) 2.4)))
  (+ (* 0.2126 (lin (rgb 0))) (* 0.7152 (lin (rgb 1))) (* 0.0722 (lin (rgb 2)))))

(defn contrast-ratio
  "WCAG relative-contrast ratio between rgb A and B."
  [a b]
  (def la (relative-luminance a))
  (def lb (relative-luminance b))
  (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05)))

(defn contrast-ratio-x100 "The contrast ratio scaled by 100, rounded." [a b]
  (math/round (* 100 (contrast-ratio a b))))

(defn dark-rgb? "Whether RGB is a dark ground (luminance under 0.2)." [rgb]
  (< (relative-luminance rgb) 0.2))

(defn dim-color
  "Deepest blend of FOREGROUND toward BACKGROUND still clearing the contrast
  floor (4.50:1, or the tone's own when lower) on every one of GROUNDS."
  [foreground background &opt grounds]
  (default grounds [background])
  (def target (reduce (fn [m g] (min m (contrast-ratio-x100 foreground g))) 450 grounds))
  (var found nil)
  (loop [p :range-to [50 100] :until found]
    (def c (blend-rgb foreground background p))
    (when (all |(>= (contrast-ratio-x100 c $) target) grounds) (set found c)))
  found)

(defn rgb-to-ansi256 "The nearest xterm-256 index to RGB." [rgb]
  (picture/rgb-to-ansi256 ;rgb))

(defn ansi256-rgb
  "The rgb xterm paints for 256-colour INDEX, nil out of range."
  [index]
  (def scale [0 0x5f 0x87 0xaf 0xd7 0xff])
  (cond (or (not (int? index)) (neg? index) (> index 255)) nil
        (< index 16) (tuple ;(picture/ansi16 index))
        (< index 232) (let [i (- index 16)] [(scale (div i 36)) (scale (% (div i 6) 6)) (scale (% i 6))])
        (let [v (+ 8 (* 10 (- index 232)))] [v v v])))

(def text-grounds
  "The tones whose backgrounds text is painted on."
  [:background :composer :composer-steer :user-block :sheet :sheet-rail :sheet-focus])

(def- dim-cache @{})

(defn dim-style
  "The de-emphasized variant of STYLE: fg blended toward the background under
  a 4.50:1 floor on every ground it may be painted on."
  [style]
  (or (dim-cache style)
      (let [grounds (if (style :bg) [(style :bg)]
                      (filter identity (map |((style-for-tone $) :bg) text-grounds)))
            bg (first grounds)
            fg (or (style :fg) ((style-for-tone :foreground) :fg))
            v (if (and fg bg)
                (style-with style :fg (dim-color fg bg grounds) :dim false)
                (style-with style :dim true))]
        (put dim-cache style v)
        v)))

(def shadow-percent "Share of each colour channel a shadowed cell keeps." 68)

(defn shadow-rgb
  "RGB at shadow-percent of every channel (toward white on a light palette)."
  [rgb]
  (when rgb
    (if (dark-rgb? ((style-for-tone :foreground) :fg))
      (tuple ;(map |(- 255 (math/floor (/ (* (- 255 $) shadow-percent) 100))) rgb))
      (tuple ;(map |(math/floor (/ (* $ shadow-percent) 100)) rgb)))))

(defn shadow-style
  "STYLE under a shadow: the foreground dimmed, the background untouched."
  [style]
  (style-with style :fg (shadow-rgb (or (style :fg) ((style-for-tone :foreground) :fg)))))

# ------------------------------------------------------------- colour profile

(var color-profile-setting "Requested profile: :auto :truecolor :ansi256 :ansi :none." :auto)

(defn detect-color-profile
  "Resolve :auto against the environment (upstream's rule order)."
  [&named is-tty getenv]
  (picture/color-profile :is-tty (if (nil? is-tty) true is-tty) :getenv getenv))

(defn effective-color-profile
  "The profile frames render under, resolving :auto once."
  []
  (when (= color-profile-setting :auto) (set color-profile-setting (detect-color-profile)))
  color-profile-setting)

(defn set-color-profile! "Pin the profile (tests pin :none)." [p] (set color-profile-setting p))

(defn color-profile-upgradable?
  "Whether the live truecolor probe may upgrade the resolved profile."
  [&opt getenv]
  (def env (or getenv os/getenv))
  (and (index-of (effective-color-profile) [:ansi256 :ansi])
       (empty? (or (env "NO_COLOR") ""))))

(defn color-sgr
  "SGR parameter string for RGB under PROFILE, or nil when colourless."
  [rgb fg profile]
  (picture/color-sgr (bor (blshift (rgb 0) 16) (blshift (rgb 1) 8) (rgb 2)) fg
                     (if (= profile :auto) :truecolor profile)))

(def sgr-reset "\e[0m")
(def- sgr-cache @{})

(defn sgr-prefix
  "The full SGR escape prefix for STYLE under PROFILE, \"\" when bare."
  [style profile]
  (def key [style profile])
  (or (sgr-cache key)
      (let [parts @[]]
        (unless (= profile :none)
          (when (style :bold) (array/push parts "1"))
          (when (style :dim) (array/push parts "2"))
          (when (style :italic) (array/push parts "3"))
          (when (style :underline) (array/push parts "4"))
          (when (style :strike) (array/push parts "9"))
          (when (style :fg) (array/push parts (color-sgr (style :fg) true profile)))
          (when (style :bg) (array/push parts (color-sgr (style :bg) false profile))))
        (def v (if (empty? parts) "" (string "\e[" (string/join parts ";") "m")))
        (put sgr-cache key v)
        v)))

# --------------------------------------------------------- display authority

(defn- control-at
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

(defn styled
  "TEXT, every control codepoint pictured, wrapped in the SGR sequence for
  STYLE; plain under :none."
  [text style &opt profile]
  (default profile (effective-color-profile))
  (def t (display-text text))
  (def prefix (and style (sgr-prefix style profile)))
  (if (and prefix (pos? (length prefix)) (pos? (length t)))
    (string prefix t sgr-reset)
    t))

(defn blank-byte? "Space, tab, CR or LF." [b] (or (= b 32) (= b 9) (= b 13) (= b 10)))

(defn trim-blanks "TEXT without leading and trailing space/tab/CR/LF." [text]
  (string/trim text " \t\r\n"))

# --------------------------------------------- display width, the line breaker

(defn char-width-at
  "[columns bytes] of the codepoint at byte I of TEXT, as painted: a control
  codepoint is 1 column, its picture."
  [text i]
  (if-let [n (control-at text i)]
    [1 n]
    (let [[cp len] (width/decode text i)]
      [(width/codepoint-width cp) len])))

(defn text-display-width
  "Columns TEXT occupies as painted."
  [text]
  (var w 0) (var i 0)
  (def n (length text))
  (while (< i n)
    (def [c len] (char-width-at text i))
    (+= w c) (+= i len))
  w)

(defn take-display-prefix
  "The longest prefix of TEXT whose display width fits BUDGET."
  [text budget]
  (var w 0) (var i 0) (var cut nil)
  (def n (length text))
  (while (and (< i n) (nil? cut))
    (def [c len] (char-width-at text i))
    (+= w c)
    (if (> w budget) (set cut i) (+= i len)))
  (if cut (string/slice text 0 cut) text))

(defn break-fragments
  "Split TEXT (one logical line) into [start end] byte fragments: FIRST-WIDTH
  columns for the first, CONT-WIDTH for the rest.  HIDDEN, an indexed
  collection of booleans over TEXT's bytes, marks bytes never painted
  (Markdown's markers); SOFT breaks a word wider than the row after its last
  , - / _ or . instead of where the row runs out.  Greedy and word-aware; a
  word wider than any row is the one hard break; empty text yields one empty
  fragment."
  [text first-width cont-width &named hidden soft]
  (def len (length text))
  (defn shown? [i] (not (and hidden (get hidden i))))
  (if (zero? len)
    @[[0 0]]
    (let [out @[]]
      (var start 0)
      (var width (max 1 first-width))
      (while (< start len)
        (var fw 0) (var index start) (var break-end nil) (var stop false)
        (while (and (< index len) (not stop))
          (def [c n] (char-width-at text index))
          (def delta (if (shown? index) c 0))
          (if (and (pos? fw) (> (+ fw delta) width))
            (set stop true)
            (do (+= fw delta)
              (def at index)
              (+= index n)
              (when (and (= (in text at) 32) (shown? at)) (set break-end index)))))
        (defn soft-at []
          (var found nil)
          (var at (dec index))
          (def floor-at (max (+ start 8) (- index 32)))
          (while (and (> at floor-at) (nil? found))
            (when (and (string/check-set ",-/_." (string/slice text (dec at) at)) (shown? (dec at)))
              (set found at))
            (-- at))
          found)
        (def end
          (cond (>= index len) len
                (and break-end (> break-end start)) break-end
                (or (and soft (soft-at)) index)))
        (array/push out [start end])
        (set start end)
        (set width (max 1 cont-width)))
      out)))

(defn wrapped-lines
  "TEXT broken at WIDTH columns, each line's trailing blanks trimmed."
  [text width]
  (map (fn [[s e]] (string/trimr (string/slice text s e) " ")) (break-fragments text width width)))

(defn cap-lines
  "LINES, at most MOST of them, the last cut to WIDTH columns with an … when
  there were more."
  [lines most width]
  (def kept (array/slice lines 0 (min most (length lines))))
  (when (and (< most (length lines)) (pos? (length kept)))
    (put kept (dec (length kept)) (string (take-display-prefix (last kept) (dec width)) "…")))
  kept)

# ---------------------------------------------------- body gutter geometry

(def body-gutters
  "role -> [lead mark first-indent continuation-indent]."
  {:prose ["   " "" 3 3]
   :heading [" " "▌ " 3 1]
   :ordinal ["  " "" 2 2]
   :code ["   " "▌ " 5 3]
   :system [" " "■ " 3 3]
   :system-cont ["   " "" 3 3]
   :diagnostic [" " "■ Error: " 10 3]
   :tool ["   " "⎿ " 5 5]
   :image-slot ["   " "" 3 3]
   :tool-cont ["     " "" 5 5]
   :tool-omission ["   " "⋮ " 5 5]
   :status [" " "" 1 1]
   :disclosure [" " "▸ " 3 3]
   :disclosure-open [" " "▾ " 3 3]
   :steer-band ["   " "⌎ " 5 5]
   :steer-band-cont ["     " "" 5 5]})

(defn body-gutter
  "The gutter row for ROLE: [lead mark first-indent cont-indent].  An inset
  role is [base-role columns]."
  [role]
  (if (indexed? role)
    (let [[lead mark first cont] (body-gutter (role 0))
          n (role 1)]
      [(string (string/repeat " " n) lead) mark (+ first n) (+ cont n)])
    (or (body-gutters role) (body-gutters :prose))))

(def transcript-detail-column "Compact activity descriptions' column." 12)
(def transcript-right-padding "Trailing column body text never touches." 1)
(def max-markdown-hang "Cap on markdown hanging indents." 24)

# ------------------------------------------------------------- status marks

(def status-mark-interrupted "×")

(def status-marks
  "Verb kind -> the live mark's frames."
  {:default ["⠸⠇" "⠺⠗" "⠿⠿" "⠺⠗"]
   :wait ["⠐⠂" "⠐⠂" "⠐⠂" "⠐⠂" "⠂⠐" "⠂⠐" "⠂⠐" "⠂⠐"]
   :thinking ["⠜⠀" "⠘⠠" "⠊⠠" "⠂⠨" "⠢⠈" "⠠⠊" "⠡⠂" "⠁⠆" "⠁⠔" "⠀⠕" "⠄⠑" "⠔⠁"]
   :streaming ["⠑⠔" "⠊⠢" "⠔⠑" "⠢⠊"]
   :eval ["⠇⠸" "⠇⠸" "⠸⠇" "⠐⠂" "⠐⠂" "⠐⠂"]
   :read ["⠾⠿" "⠷⠿" "⠿⠾" "⠿⠷" "⠽⠿" "⠯⠿" "⠿⠽" "⠿⠯" "⠻⠿" "⠟⠿" "⠿⠻" "⠿⠟"]
   :search ["⠇⠀" "⠸⠀" "⠀⠇" "⠀⠸" "⠀⠇" "⠸⠀"]
   :list ["⠯⠥" "⠯⠥" "⠷⠒" "⠷⠒" "⠿⠍" "⠿⠍" "⠿⠂" "⠿⠂" "⠿⠅" "⠿⠅" "⠟⠂" "⠟⠂"]
   :fetch ["⠡⠂" "⠂⠌" "⠌⠐" "⠐⠡"]
   :recall ["⠂⠌" "⠂⠌" "⠡⠂" "⠡⠂" "⠐⠡" "⠐⠡" "⠌⠐" "⠌⠐"]
   :poll ["⠉⠁" "⠋⠀" "⠇⠀" "⠦⠀" "⠤⠄" "⠠⠤" "⠀⠴" "⠀⠸" "⠀⠙" "⠈⠉"]
   :image ["⠺⠕" "⠺⠕" "⠺⠕" "⠪⠕" "⠪⠗" "⠪⠗" "⠪⠗" "⠪⠕" "⠒⠒" "⠪⠕"]
   :edit ["⠒⠒" "⠒⠒" "⠒⠺" "⠒⠇" "⠺⠀" "⠺⠀" "⠒⠇" "⠒⠺"]
   :write ["⠉⠀" "⠉⠉" "⠛⠉" "⠛⠛" "⠿⠛" "⠿⠿" "⠿⠿" "⠿⠿"]
   :define ["⠇⠸" "⠇⠸" "⠏⠹" "⠟⠻" "⠿⠿" "⠿⠿"]
   :command ["⠕⠇" "⠕⠌" "⠕⠒" "⠕⠡"]})

(def status-running-frame-ms 150)
(def status-waiting-after-ms 2000)

(defn status-mark
  "KIND's live mark at ELAPSED-MS into the turn."
  [elapsed-ms &opt kind]
  (def frames (or (status-marks (or kind :default)) (status-marks :default)))
  (frames (% (math/trunc (/ elapsed-ms status-running-frame-ms)) (length frames))))

# --------------------------------------------------------- scrollbar geometry

(defn scrollbar-thumb
  "The thumb for a track of TRACK-HEIGHT rows over TOTAL-ROWS of content with
  VISIBLE-ROWS in view, scrolled to SCROLL: [top height].  ROUND-FN is floor
  (the transcript) or ceil (the docked picker); FITS-NIL answers [nil nil]
  while the content fits."
  [track-height visible-rows total-rows scroll &named round-fn fits-nil]
  (default round-fn math/floor)
  (if (or (zero? track-height) (and fits-nil (<= total-rows visible-rows)))
    (if fits-nil [nil nil] [0 0])
    (let [total (max total-rows visible-rows)
          height (min track-height (max 1 (round-fn (/ (* track-height visible-rows) (max total 1)))))
          max-scroll (max 0 (- total visible-rows))
          top (if (zero? max-scroll) 0
                (math/floor (/ (* (min scroll max-scroll) (- track-height height)) max-scroll)))]
      [top height])))
