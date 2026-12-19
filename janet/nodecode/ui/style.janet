# style.janet -- colours and styles, and the SGR escapes that paint them.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  An rgb is a tuple
# [r g b].  A style is a struct with optional :fg and :bg rgbs and the
# attributes :bold :dim :italic :underline :strike :reverse; struct equality
# is by value, so a style keys a cache.  A colour profile (:truecolor
# :ansi256 :ansi :none) says what the terminal takes: a style is written for
# one, rgbs reduced to the nearest of its palette, nothing at all under
# :none.
#
#   (color c)                 [r g b] from an rgb, "#rrggbb", a 0-255 index
#                             or a name (:red :bright-blue ...)
#   (vstyle &named fg bg bold dim italic underline strike reverse)
#   (style-with s & kvs)      s with slots replaced (an attribute false clears)
#   (inherit base over)       OVER's slots laid over BASE's
#   (blend-rgb fg bg pct)     PCT parts FG over BG
#   (color-sgr rgb fg profile)   "38;2;R;G;B", "38;5;N", "31" or nil
#   (sgr-rgb params)          the rgb an SGR colour parameter text names
#   (sgr-prefix style profile)   the escape that sets STYLE, "" when bare
#   (styled text style &opt profile)   TEXT painted in STYLE, reset after
#   (color-profile &named is-tty getenv)   the profile the environment says

(import ./text)

# ------------------------------------------------------------ colours

(def ansi16
  "The sixteen base colours as xterm paints them."
  [[0 0 0] [205 0 0] [0 205 0] [205 205 0] [0 0 205] [205 0 205] [0 205 205] [229 229 229]
   [127 127 127] [255 0 0] [0 255 0] [255 255 0] [92 92 255] [255 0 255] [0 255 255] [255 255 255]])

(def color-names
  "The sixteen base colours by name, as their index in `ansi16`."
  {:black 0 :red 1 :green 2 :yellow 3 :blue 4 :magenta 5 :cyan 6 :white 7
   :bright-black 8 :gray 8 :grey 8 :bright-red 9 :bright-green 10 :bright-yellow 11
   :bright-blue 12 :bright-magenta 13 :bright-cyan 14 :bright-white 15})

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

(defn ansi256-rgb
  "The rgb xterm paints for 256-colour INDEX, nil out of range."
  [index]
  (def scale [0 0x5f 0x87 0xaf 0xd7 0xff])
  (cond (or (not (int? index)) (neg? index) (> index 255)) nil
        (< index 16) (tuple ;(ansi16 index))
        (< index 232) (let [i (- index 16)] [(scale (div i 36)) (scale (% (div i 6) 6)) (scale (% i 6))])
        (let [v (+ 8 (* 10 (- index 232)))] [v v v])))

(defn color
  "C as an rgb: an rgb as it is, \"#rrggbb\", a 256-colour index, or a name
  from `color-names`; nil for nil."
  [c]
  (cond
    (nil? c) nil
    (indexed? c) (tuple ;c)
    (number? c) (ansi256-rgb c)
    (keyword? c) (when-let [i (color-names c)] (tuple ;(ansi16 i)))
    (and (bytes? c) (= 7 (length c)) (= (chr "#") (in c 0)))
    (let [n (scan-number (string/slice c 1) 16)]
      (when n [(band (brshift n 16) 255) (band (brshift n 8) 255) (band n 255)]))
    (error (string "not a colour: " c))))

(defn blend-rgb
  "PERCENT parts FG over BG, integer math rounded."
  [fg bg percent]
  (cond (nil? fg) bg
        (nil? bg) fg
        (tuple ;(map (fn [f b] (math/floor (/ (+ (* f percent) (* b (- 100 percent)) 50) 100))) fg bg))))

(defn color-sgr
  "The SGR parameters for RGB under PROFILE, foreground when FG; nil under
  :none (and for no rgb)."
  [rgb fg profile]
  (when rgb
    (def [r g b] rgb)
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
      nil)))

(defn sgr-rgb
  "The rgb an SGR colour parameter text names (\"38;2;R;G;B\" or \"38;5;N\",
  as a screen buffer cell keeps it), or nil."
  [sgr]
  (def codes (map scan-number (string/split ";" (or sgr ""))))
  (case (length codes)
    5 (tuple ;(array/slice codes 2))
    3 (ansi256-rgb (codes 2))
    nil))

(defn color-profile
  "The colour profile the environment says: :truecolor, :ansi256, :ansi or
  :none.  IS-TTY false is :none, and so is NO_COLOR set to any text
  (no-color.org: set empty, it is unset); GETENV reads the environment
  (os/getenv by default)."
  [&named is-tty getenv]
  (def env (or getenv os/getenv))
  (def term (env "TERM"))
  (defn has [hay & needles]
    (and hay (some |(string/find $ (string/ascii-lower hay)) needles)))
  (cond
    (or (false? is-tty) (= term "dumb")) :none
    (not (empty? (or (env "NO_COLOR") ""))) :none
    (or (env "WT_SESSION") (env "TERM_PROGRAM")
        (has (env "COLORTERM") "truecolor" "24bit" "direct")
        (has term "truecolor" "24bit" "direct" "kitty" "ghostty" "wezterm" "alacritty" "foot" "konsole" "iterm"))
    :truecolor
    (has term "256color") :ansi256
    (has term "color" "ansi" "xterm" "screen") :ansi
    :ansi256))

# ------------------------------------------------------------ styles

(def- attributes [:bold :dim :italic :underline :strike :reverse])

(defn vstyle
  "One resolved style: optional fg/bg colours (anything `color` takes) plus
  attributes."
  [&named fg bg bold dim italic underline strike reverse]
  (def t @{})
  (when fg (put t :fg (color fg)))
  (when bg (put t :bg (color bg)))
  (each [k v] [[:bold bold] [:dim dim] [:italic italic] [:underline underline] [:strike strike] [:reverse reverse]]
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

(defn inherit
  "OVER's colours and attributes laid over BASE's: what OVER leaves unset,
  BASE says."
  [base over]
  (cond (nil? over) base
        (nil? base) over
        (table/to-struct (merge base over))))

(def sgr-reset "\e[0m")
(def- sgr-cache @{})

(defn sgr-prefix
  "The full SGR escape prefix for STYLE under PROFILE, \"\" when bare."
  [style profile]
  (def key [style profile])
  (or (sgr-cache key)
      (let [parts @[]]
        # :none drops the colours only (no-color.org): bold, dim, underline
        # and reverse still tell a heading, a ghost or a selection apart.
        (when (style :bold) (array/push parts "1"))
        (when (style :dim) (array/push parts "2"))
        (when (style :italic) (array/push parts "3"))
        (when (style :underline) (array/push parts "4"))
        (when (style :strike) (array/push parts "9"))
        (when (style :reverse) (array/push parts "7"))
        (when-let [c (and (style :fg) (color-sgr (style :fg) true profile))] (array/push parts c))
        (when-let [c (and (style :bg) (color-sgr (style :bg) false profile))] (array/push parts c))
        (def v (if (empty? parts) "" (string "\e[" (string/join parts ";") "m")))
        (put sgr-cache key v)
        v)))

(defn styled
  "TEXT, every control codepoint pictured, wrapped in the SGR sequence for
  STYLE under PROFILE (:truecolor by default); under :none its attributes
  only, no colour; plain without a style."
  [text style &opt profile]
  (def t (text/display-text text))
  # Faint dims a glyph; on blanks it changes nothing but, in some
  # terminals, the cell's ground -- a darker patch in an even row.
  (def style (if (and style (style :dim) (pos? (length t)) (all |(= 32 $) t))
               (style-with style :dim false) style))
  (def prefix (and style (sgr-prefix style (or profile :truecolor))))
  (if (and prefix (pos? (length prefix)) (pos? (length t)))
    (string prefix t sgr-reset)
    t))
