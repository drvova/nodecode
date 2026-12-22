# themes.janet -- the theme catalog: the bundled and the operator's theme
# documents, a theme's colours overlaid on the compiled defaults through
# every tone's key chain, an answer's two hues solved per theme, a
# transparent theme turned onto the terminal's canvas, and the selection
# /themes persists.
#
# SPDX-License-Identifier: MIT
#
# Port of the theme-catalog half of src/tui/theme.lisp: the same documents
# (the bundled default.json, carried here as nodecode/tui/themes.json and
# read when the executable is built, and <home>/themes.json), the same key
# grammar ("#rrggbb" or [r g b], "error" naming the error colour, unknown
# keys ignored), the same derivations and fallback chains, the same
# general.theme default ("Tungstene") and theme-selection file.
# `engage-theme` installs the palette theme.janet paints with.

(import ../json)
(import ../util)
(import ../config)
(import ../paths)
(import ./theme)

(def bundled-themes-json
  "The bundled themes document, read when the executable is built."
  (slurp (util/path-join (util/dirname (or (dyn :current-file) "nodecode/tui/themes.janet"))
                         "themes.json")))

(var terminal-canvas
  "The terminal's own background [r g b] once it has answered OSC 11, else nil."
  nil)

(def tone-chains
  "Every tone's theme keys, [fg-chain bg-chain]: the first key a theme
  carries wins, a chain resolving to nothing keeps the compiled default."
  {:background [[:foreground] [:background-void :background]]
   :foreground [[:foreground] []]
   :title [[:primary :foreground] []]
   :session-title [[:accent1 :syntax-keyword :foreground] []]
   :chrome [[:secondary :foreground] []]
   :muted [[:tertiary :secondary] []]
   :composer [[:user-input :foreground] [:background-input :background-inset :background-surface]]
   :dialog-accent [[:user-input :foreground] []]
   :own-model [[:success :syntax-builtin :accent4] []]
   :assistant [[:success :syntax-builtin :accent4] []]
   :success [[:success :syntax-builtin :accent4] []]
   :rail-on [[:success :syntax-builtin :accent4] []]
   :user [[:user-input :accent2] []]
   :steer-preview [[:tertiary :secondary] []]
   :tool [[:syntax-string :accent1 :info] []]
   :disclosure-hover [[:accent3 :accent2 :user-input] []]
   :thought [[] []]
   :system [[:secondary :foreground] []]
   :danger [[:error-color] []]
   :section [[:secondary :foreground] [:background-chrome :background-subtle :background-surface]]
   :approval [[:info :syntax-type :accent1] [:background-inset-contrast :background-selected :selection]]
   :selection [[:foreground :user-input] [:selection :background-selected :background-hover]]
   :hover [[] [:background-chrome :background-hover :background-surface]]
   :user-block [[:foreground :user-input] [:background-input :background-inset :background-surface]]
   :user-block-hover [[] []]
   :system-block [[:secondary :foreground] [:background-inset :background-surface]]
   :diagnostic-block [[:error-color] []]
   :toast [[:secondary :foreground] []]
   :toast-hover [[:secondary :foreground] []]
   :toast-danger [[:error-color] []]
   :scrollbar-track [[] [:background-surface :background-track]]
   :scrollbar-thumb [[:tertiary :secondary] [:background-thumb :background-selected :background-hover]]
   :scrollbar-rail [[:background-thumb :background-selected :background-hover] []]
   :composer-steer [[:user-input :foreground] [:background-selected :background-input :background-surface]]
   :key-chip [[:primary :foreground] [:background-floating :background-elevated :background-active]]
   :panel-lift [[] []]
   :sheet [[:foreground] [:background-surface :background-inset :background-input]]
   :sheet-rail [[:secondary :foreground] [:background-subtle :background-chrome :background-surface]]
   :sheet-focus [[:foreground] [:background-active :background-hover :background-selected]]
   :sheet-chip [[:secondary :foreground] [:background-elevated :background-badge :background-active]]
   :sheet-chip-set [[:user-input :accent2] [:background-selected :background-active]]
   :sheet-chip-on [[:background-canvas :background] [:user-input :accent2 :selection]]
   :sheet-restart [[:info :syntax-type :accent1] []]
   :sheet-undone [[:tertiary :secondary] []]
   :sheet-ask [[:foreground] [:background-selected :background-active]]
   :diff-added [[:success :syntax-builtin :accent4] []]
   :diff-removed [[:error-color] []]
   :diff-added-line [[] []]
   :diff-removed-line [[] []]
   :diff-added-emphasis [[:success :syntax-builtin :accent4] []]
   :diff-removed-emphasis [[:error-color] []]
   :diff-added-word [[:foreground] []]
   :diff-removed-word [[:foreground] []]
   :syntax-keyword [[:syntax-keyword] []]
   :syntax-string [[:syntax-string] []]
   :syntax-type [[:syntax-type] []]
   :syntax-function [[:syntax-function] []]
   :syntax-number [[:syntax-number] []]
   :syntax-comment [[:syntax-comment] []]
   :syntax-punctuation [[:syntax-punctuation] []]
   :syntax-constant [[:syntax-constant] []]
   :syntax-builtin [[:syntax-builtin] []]
   :syntax-operator [[:syntax-operator] []]
   :syntax-flag [[:accent2 :syntax-constant] []]
   :syntax-variable [[:syntax-number :syntax-constant] []]
   :syntax-command [[:syntax-type :syntax-keyword] []]
   :inline-strong [[:accent1 :primary] []]
   :chip [[] []]
   :list-mark [[] []]
   :heading [[] []]
   :heading-band [[] []]
   :title-band [[] []]
   :subheading [[] []]
   :inline-code [[] []]
   :code-path [[] []]
   :code-quiet [[] []]
   :markdown-bar [[] []]
   :markdown-line [[] []]
   :slab [[] []]
   :thought-strong [[] []]
   :link [[] []]
   :warn [[:info :accent1] []]
   :lane-recognised [[:success :syntax-builtin :accent4] []]
   :lane-unresolved [[:warning :info :accent1] []]
   :context-prompt [[:secondary :foreground] []]
   :context-tools [[:success] []]
   :context-index [[:accent1] []]
   :context-notes [[:accent4 :syntax-builtin] []]
   :context-free [[:background-surface :background-subtle] []]
   :context-zone [[] []]
   :context-other [[:background-floating :background-elevated] []]})

(defn legible-rgb
  "COLOR, or the least blend of it toward TOWARD that clears 4.50:1 on every
  one of GROUNDS; TOWARD when none does."
  [color grounds toward]
  (def grounds (filter identity grounds))
  (if (or (nil? color) (nil? toward)) color
    (do
      (var found nil)
      (loop [p :range-to [0 100] :until found]
        (def c (theme/blend-rgb toward color p))
        (when (all |(>= (theme/contrast-ratio-x100 c $) 450) grounds) (set found c)))
      (or found toward))))

# ------------------------------------------------------------ the documents

(defn read-user-themes "The operator's themes document, or nil." []
  (util/slurp-or (paths/home "themes.json")))

(defn- theme-keys []
  (def ks @{:background-canvas true})
  (eachp [_ [fg bg]] tone-chains (each k [;fg ;bg] (put ks k true)))
  ks)

(defn- parse-color [v]
  (cond
    (string? v)
    (do (unless (peg/match ~(* "#" (repeat 6 :h) -1) v)
          (error (string/format "theme colors are #rrggbb strings: %j" v)))
      (tuple ;(seq [i :range [1 7 2]] (scan-number (string/slice v i (+ i 2)) 16))))
    (indexed? v)
    (do (unless (= 3 (length v))
          (error (string/format "theme color arrays carry exactly three components: %j" v)))
      (each c v (unless (and (int? c) (<= 0 c 255))
                  (error (string/format "theme color component out of range: %j" c))))
      (tuple ;v))
    (error (string/format "theme colors are #rrggbb strings: %j" v))))

(defn- document-root [text]
  (def root (json/decode (json/strip-jsonc text) true))
  (unless (dictionary? root) (error "themes document root is not an object"))
  root)

(defn- theme-entries "The themes of the document TEXT, an entry with no name left out; raises where it holds no list of them." [text]
  (def themes (or ((document-root text) "themes") []))
  (unless (indexed? themes) (error "themes document \"themes\" is not an array"))
  (filter |(and (dictionary? $) (string? ($ "name")) (not (empty? ($ "name")))) themes))

(defn user-themes-trouble
  "Why the operator's themes.json (USER, its text) adds no theme, a sentence;
  nil when it reads, or there is none."
  [&opt user]
  (when-let [user (or user (read-user-themes))]
    (try (do (theme-entries user) nil)
      ([e] (string "themes.json cannot be read (" e "): showing the built-in themes")))))

(defn- all-entries "The entries of BUNDLED, then USER's: none where it cannot be read." [bundled user]
  [;(theme-entries bundled) ;(if user (try (theme-entries user) ([_] [])) [])])

(defn theme-colors-for-name
  "The colour table of theme NAME: every matching entry of the BUNDLED
  document, then of the USER document, overlaid in order.  Raises when no
  document names it, saying so where USER's cannot be read."
  [name &named bundled user]
  (def bundled (if (nil? bundled) bundled-themes-json bundled))
  (def colors @{})
  (var matched false)
  (def ks (theme-keys))
  (defn overlay [object]
    (def explicit @{})
    (eachp [field value] object
      (def k (if (= field "error") :error-color (let [k (keyword field)] (and (ks k) k))))
      (when k (put explicit k true) (put colors k (parse-color value))))
    # Chrome leans three parts void to one of canvas; inset-contrast the inverse.
    (def void (colors :background-void))
    (def canvas (colors :background-canvas))
    (when (and void canvas)
      (each [k wv wc bias] [[:background-chrome 3 1 2] [:background-inset-contrast 1 3 0]]
        (unless (explicit k)
          (put colors k (tuple ;(map (fn [v c] (div (+ (* wv v) (* wc c) bias) 4)) void canvas)))))))
  (each th (all-entries bundled user)
    (when (= (th "name") name)
      (set matched true)
      (when (has-key? th "transparent-background")
        (def tb (th "transparent-background"))
        (unless (boolean? tb)
          (error (string/format "theme transparent-background is a boolean: %j" tb)))
        (put colors :transparent-background tb))
      (when (dictionary? (th "colors")) (overlay (th "colors")))))
  (unless matched
    (error (or (and user (user-themes-trouble user))
               (string/format "theme %j not found in any themes document" name))))
  colors)

(defn theme-catalog
  "Theme names, bundled first then the operator's additions, the first
  naming winning."
  [&named user]
  (def user (if (nil? user) (read-user-themes) user))
  (distinct (map |($ "name") (all-entries bundled-themes-json user))))

(defn canonical-theme-name
  "The catalog's spelling of NAME, matched ignoring case and taking runs of
  blanks or hyphens as one (\"hello kitty lo fi\" names \"Hello Kitty
  Lo-Fi\"); NAME itself when no theme matches."
  [name &named user]
  (defn fold [n] (string/join (filter |(pos? (length $)) (string/split " " (string/replace-all "-" " " (string/ascii-lower (string/trim n))))) " "))
  (def want (fold name))
  (def names (theme-catalog :user user))
  # Else the one theme the words begin, as a command's name is typed short.
  (def begun (if (empty? want) @[] (filter |(string/has-prefix? want (fold $)) names)))
  (or (find |(= $ name) names) (find |(= (fold $) want) names)
      (when (= 1 (length begun)) (first begun)) name))

(defn theme-names-begun
  "The catalog's themes whose names NAME begins, folded as
  canonical-theme-name folds them."
  [name &named user]
  (defn fold [n] (string/join (filter |(pos? (length $)) (string/split " " (string/replace-all "-" " " (string/ascii-lower (string/trim n))))) " "))
  (def want (fold name))
  (if (empty? want) @[] (filter |(string/has-prefix? want (fold $)) (theme-catalog :user user))))

# ------------------------------------------------------ an answer's two hues
# Every colour an answer adds is solved rather than picked: a hue, a
# saturation, and the lightness at which the two stand a set contrast off
# the canvas.  The cool hue is the strong accent turned half way round.

(defn hsl-rgb
  "The rgb at HUE in degrees, SATURATION and LIGHTNESS from 0 to 1."
  [hue saturation lightness]
  (def a (* saturation (min lightness (- 1 lightness))))
  (tuple ;(map (fn [n]
                 (def k (mod (+ n (/ hue 30)) 12))
                 (max 0 (min 255 (math/floor (+ 0.5 (* 255 (- lightness (* a (max -1 (min (- k 3) (- 9 k) 1))))))))))
               [0 8 4])))

(defn rgb-hsl
  "[hue saturation lightness] of RGB, the hue in degrees."
  [rgb]
  (def [r g b] (map |(/ $ 255) rgb))
  (def mx (max r g b))
  (def mn (min r g b))
  (def l (/ (+ mx mn) 2))
  (def d (- mx mn))
  (if (zero? d) [0 0 l]
    [(mod (+ 360 (* 60 (cond (= mx r) (% (/ (- g b) d) 6)
                             (= mx g) (+ 2 (/ (- b r) d))
                             (+ 4 (/ (- r g) d)))))
          360)
     (/ d (- 1 (math/abs (- (* 2 l) 1))))
     l]))

(defn solved-lightness
  "The lightness at which HUE at SATURATION stands TARGET:1 off CANVAS, on
  the side LIGHTER says; unsaid, away from the canvas.  A target past that
  side's end solves to the end."
  [hue saturation target canvas &opt lighter]
  (def lighter (if (nil? lighter) (theme/dark-rgb? canvas) lighter))
  (var lo 0) (var hi 1)
  (repeat 40
    (def mid (/ (+ lo hi) 2))
    (def rgb (hsl-rgb hue saturation mid))
    (def far (and (= lighter (> (theme/relative-luminance rgb) (theme/relative-luminance canvas)))
                  (>= (theme/contrast-ratio rgb canvas) target)))
    (if (= lighter far) (set hi mid) (set lo mid)))
  (if lighter hi lo))

(def answer-ladder-steps
  "The cool hue's steps, [role contrast saturation] each, brightest first."
  [[:head 10 0.626] [:code 8 0.52] [:marks 6 0.4] [:id 4.7 0.3] [:lines 2.7 0.24]])

(defn- hue-distance [a b] (min (mod (- a b) 360) (mod (- b a) 360)))

(defn answer-ladder
  "The ladder solved for HUE on CANVAS, role -> rgb.  Each step is nudged to
  the nearest a 256-colour terminal still paints in the hue, and the three
  that are text to cells of their own."
  [hue canvas]
  (def taken @[])
  (def out @{})
  (def lightness-steps @[0])
  (var d 0.004)
  (while (<= d 0.06) (array/push lightness-steps d (- d)) (+= d 0.004))
  (each [role target saturation] answer-ladder-steps
    (def text (index-of role [:head :code :id]))
    (def lightness (solved-lightness hue saturation target canvas))
    (var found nil)
    (each dl lightness-steps
      (each ds [0 0.05 -0.05 0.1 -0.1 0.15 0.2]
        (unless found
          (def cand (hsl-rgb hue (max 0 (min 1 (+ saturation ds))) (max 0 (min 1 (+ lightness dl)))))
          (def cell (theme/rgb-to-ansi256 cand))
          (def ratio (theme/contrast-ratio cand canvas))
          (when (and (not (and text (index-of cell taken)))
                     (<= (math/abs (- (/ ratio target) 1)) 0.1)
                     (or (not text)
                         (and (>= ratio 4.5)
                              (>= (theme/contrast-ratio (theme/ansi256-rgb cell) canvas) 4.5)))
                     (or (= role :lines)
                         (let [[ch cs] (rgb-hsl (theme/ansi256-rgb cell))]
                           (and (>= cs 0.15) (<= (hue-distance ch hue) 22)))))
            (set found cand)))))
    (def rgb (or found (hsl-rgb hue saturation lightness)))
    (when text (array/push taken (theme/rgb-to-ansi256 rgb)))
    (put out role rgb))
  out)

(defn answer-tones
  "An answer's colours, [tone slot rgb] each, from ACCENT (the theme's
  strong accent) and LINK on CANVAS."
  [accent link canvas]
  (def warm ((rgb-hsl accent) 0))
  (def total (+ (min ;accent) (max ;accent)))
  (def cool ((rgb-hsl (map |(- total $) accent)) 0))
  (def ladder (answer-ladder cool canvas))
  (defn solved [hue saturation target]
    (hsl-rgb hue saturation (solved-lightness hue saturation target canvas)))
  [[:inline-strong :fg (solved warm 0.97 10.5)]
   [:chip :bg (solved warm 0.5 1.55)]
   [:list-mark :fg (solved warm 0.62 5.6)]
   [:heading :fg (solved cool 0.75 13)]
   [:heading-band :bg (solved cool 0.45 1.5)]
   [:title-band :bg (solved cool 0.5 1.9)]
   [:subheading :fg (ladder :head)]
   [:inline-code :fg (ladder :code)]
   [:code-path :fg (ladder :head)]
   [:code-quiet :fg (ladder :id)]
   [:markdown-bar :fg (ladder :marks)]
   [:markdown-line :fg (ladder :lines)]
   [:slab :bg (solved cool 0.16 1.14)]
   # The link's own blue, darkened on a paper it cannot be read on.
   [:link :fg (if (>= (theme/contrast-ratio link canvas) 4.5) link
                (solved ((rgb-hsl link) 0) 0.7 4.6))]])

# ------------------------------------------------------ a theme turned over
# A transparent theme stands on the terminal's canvas, which can be paper
# where the theme was drawn for the dark.  There every colour of the theme
# turns onto that canvas, as far off it as it stood off the theme's own.

(defn washed-rgb
  "PAPER washed toward POLE just far enough to stand TARGET:1 off it: POLE
  itself when nothing short of it does."
  [pole paper target]
  (defn wash [share]
    (tuple ;(map (fn [p c] (math/round (+ (* share p) (* (- 1 share) c)))) pole paper)))
  (var lo 0) (var hi 1)
  (repeat 30
    (def mid (/ (+ lo hi) 2))
    (if (>= (theme/contrast-ratio (wash mid) paper) target) (set hi mid) (set lo mid)))
  (wash hi))

(defn turned-rgb
  "RGB, drawn on canvas FROM with INK for its text, turned onto canvas TO:
  standing as far off TO as it stood off FROM, on INK's side when it stood
  there.  A colour keeps its hue and saturation; a grey turns into TO
  washed toward black or white."
  [rgb from to ink]
  (if (deep= (tuple ;rgb) (tuple ;from)) to
    (let [[hue saturation] (rgb-hsl rgb)
          ratio (theme/contrast-ratio rgb from)
          inky (= (> (theme/relative-luminance rgb) (theme/relative-luminance from))
                  (> (theme/relative-luminance ink) (theme/relative-luminance from)))
          lighter (= inky (theme/dark-rgb? to))]
      (if (< saturation 0.2)
        (washed-rgb (if lighter [255 255 255] [0 0 0]) to ratio)
        (hsl-rgb hue saturation (solved-lightness hue saturation ratio to lighter))))))

(defn turning-canvas
  "The terminal canvas theme COLORS turns onto, or nil: a transparent
  theme's, once the terminal has said it, when it lies on the other side of
  the theme's own or is a colour of its own (channels 30 or more apart)."
  [colors]
  (def own (colors :background))
  (def term terminal-canvas)
  (and (colors :transparent-background) own term
       (not (deep= (tuple ;own) (tuple ;term)))
       (or (not= (theme/dark-rgb? own) (theme/dark-rgb? term))
           (>= (- (max ;term) (min ;term)) 30))
       term))

(defn turned-colors
  "COLORS, every colour turned from the theme's own canvas onto TO."
  [colors to]
  (def from (colors :background))
  (def ink (or (colors :foreground) ((theme/tones :foreground) :fg)))
  (tabseq [[k v] :pairs colors] k (if (indexed? v) (turned-rgb v from to ink) v)))

(defn turned-palette
  "PALETTE, every tone's colours turned from its canvas onto TO."
  [palette to]
  (def from ((palette :background) :bg))
  (def ink ((palette :foreground) :fg))
  (eachp [tone style] (table/clone palette)
    (when (dictionary? style)
      (put palette tone (theme/style-with style
                                          :fg (and (style :fg) (turned-rgb (style :fg) from to ink))
                                          :bg (and (style :bg) (turned-rgb (style :bg) from to ink))))))
  palette)

(defn palette-from-theme-colors
  "A fresh palette: the compiled defaults with COLORS overlaid through every
  tone's chains, the derived tones solved on the canvas they stand on."
  [colors]
  (def canvas (turning-canvas colors))
  (def colors (if canvas (turned-colors colors canvas) colors))
  (def palette (if canvas (turned-palette (theme/default-palette) canvas) (theme/default-palette)))
  (defn c [& ks] (some |(colors $) ks))
  (defn fg [tone] (get (palette tone) :fg))
  (defn bg [tone] (get (palette tone) :bg))
  (defn put-tone [tone slot rgb]
    (when rgb (put palette tone (theme/style-with (palette tone) slot (tuple ;rgb)))))
  (eachp [tone [fgc bgc]] tone-chains
    (put-tone tone :fg (c ;fgc))
    (put-tone tone :bg (c ;bgc)))
  # A key's chip stands on a ground of its own: where the theme's floating
  # ground is its surface's (a light theme's white on white), the next that
  # differs, else a step off the surface.
  (when-let [surface (c :background-surface)]
    (when (= (tuple ;surface) (bg :key-chip))
      (put-tone :key-chip :bg
                (or (find |(not= (tuple ;$) (tuple ;surface))
                          (filter identity (map colors [:background-elevated :background-active :background-badge])))
                    (theme/blend-rgb (or (c :foreground) [128 128 128]) surface 12)))))
  # A 180-degree hue rotation: (min + max) - channel.
  (when-let [warm (fg :tool)]
    (def total (+ (min ;warm) (max ;warm)))
    (put-tone :thought :fg (map |(- total $) warm)))
  (each [tone slot rgb] (answer-tones (fg :inline-strong) (fg :link)
                                      (or (and (colors :transparent-background) terminal-canvas)
                                          (bg :background)))
    (put-tone tone slot rgb))
  (put-tone :user-block-hover :fg (fg :user-block))
  (put-tone :user-block-hover :bg (map |(min 255 (+ $ 26)) (bg :user-block)))
  (let [success (c :success :syntax-builtin :accent4)
        void (c :background-void :background)
        danger (c :error-color)]
    (put-tone :diagnostic-block :bg
              (theme/blend-rgb (or danger (fg :danger)) (c :background-surface :background-void) 18))
    (each [added removed percent] [[:diff-added-line :diff-removed-line 15]
                                   [:diff-added-emphasis :diff-removed-emphasis 35]
                                   [:diff-added-word :diff-removed-word 35]]
      (put-tone added :bg (theme/blend-rgb success void percent))
      (put-tone removed :bg (theme/blend-rgb danger void percent))))
  (put-tone :toast :bg (theme/blend-rgb (fg :foreground) (bg :composer) 5))
  (put-tone :toast-hover :bg (theme/blend-rgb (fg :foreground) (bg :composer) 10))
  # The lift must read as a row of its own: a light palette's 10% shade
  # sits a hair off its ground, so it steps further until it stands out.
  (put-tone :panel-lift :bg
            (let [ground (bg :composer)]
              (or (find |(>= (theme/contrast-ratio $ ground) 1.2)
                        (seq [p :in [10 14 18 22]] (theme/blend-rgb (fg :foreground) ground p)))
                  (theme/blend-rgb (fg :foreground) ground 22))))
  # Context's empty room is a swatch, not a gap: the foreground a third of
  # the way into the panel's ground, and the rest of the window a shade
  # further, so each reads as a key of its own (3:1 for a graphic).
  (let [ground (bg :composer)]
    (defn swatch [from]
      (or (find |(>= (theme/contrast-ratio $ ground) 3)
                (seq [p :range [from 75 5]] (theme/blend-rgb (fg :foreground) ground p)))
          (theme/blend-rgb (fg :foreground) ground 70)))
    (put-tone :context-free :fg (swatch 30))
    (put-tone :context-other :fg (swatch 50))
    # The parts' own swatches are graphics too: each lifted toward the
    # foreground until it clears 3:1 on the panel.
    (defn graphic [c]
      (when c
        (or (find |(>= (theme/contrast-ratio $ ground) 3)
                  (seq [p :range-to [0 100 5]] (theme/blend-rgb (fg :foreground) c p)))
            (fg :foreground))))
    (put-tone :context-history :fg (graphic (fg :thought)))
    (each t [:context-prompt :context-tools]
      (when-let [c (graphic (fg t))] (put-tone t :fg c))))
  # Quiet text is still text to read: lifted toward the foreground until it
  # clears 4.5:1 on every ground it is painted on.
  # The lifted (selected) row is a ground too: a picker's chosen row keeps
  # its description and its accent label readable.
  (each [tones grounds] [[[:muted :steer-preview :danger :syntax-comment :sheet-undone
                           :lane-recognised :lane-unresolved] [;theme/text-grounds :panel-lift]]
                         [[:dialog-accent] [:composer :user-block :sheet-rail :panel-lift]]
                         [[:session-title] [:background]]
                         # A code block's slab is a ground of its own: its
                         # syntax colours and its language label read on it.
                         [[:syntax-keyword :syntax-string :syntax-type :syntax-function :syntax-number
                           :syntax-punctuation :syntax-constant :syntax-builtin :syntax-operator
                           :syntax-flag :syntax-variable :syntax-command :muted] [:slab]]
                         # A rail's "on" and "now" read on the chosen row too.
                         [[:rail-on] [:sheet-rail :panel-lift]]
                         [[:diagnostic-block] [:diagnostic-block]]
                         [[:toast :toast-hover :toast-danger] [:toast :toast-hover]]]
    (each tone tones
      (put-tone tone :fg (legible-rgb (fg tone) (map bg grounds) (fg :foreground)))))
  # A transparent theme's text stands on the terminal's canvas.
  (let [term (and (colors :transparent-background) terminal-canvas)
        own (bg :background)
        ink (fg :foreground)]
    (when (and term own (not (deep= (tuple ;term) (tuple ;own))))
      (eachp [tone style] (table/clone palette)
        (when (and (dictionary? style) (style :fg) (nil? (style :bg))
                   (>= (theme/contrast-ratio-x100 (style :fg) own) 450)
                   (< (theme/contrast-ratio-x100 (style :fg) term) 450))
          (put palette tone (theme/style-with style :fg (legible-rgb (style :fg) [term] ink)))))))
  (put palette :selection-ground (palette :background))
  # A transparent canvas paints the terminal's own default background.
  (when (colors :transparent-background)
    (def canvas-style (merge (palette :background)))
    (put canvas-style :bg nil)
    (put palette :background (table/to-struct canvas-style)))
  palette)

# ------------------------------------------------------------ engagement

(defn configured-theme-name
  "The theme the operator configured: general.theme in config.jsonc (or
  CONFIG-TEXT), else \"Tungstene\".  An unreadable config falls back."
  [&opt config-text]
  (def root (if config-text
              (try (json/decode-jsonc config-text) ([_] nil))
              (try (config/load) ([_] nil))))
  (def name (and (dictionary? root) (dictionary? (root "general")) ((root "general") "theme")))
  (if (string? name) name "Tungstene"))

(var theme-selection-path
  "Where /themes persists the operator's selection: a function answering
  the path, or nil to persist nothing (tests set it)."
  (fn [] (paths/home "theme-selection")))

(defn saved-theme-selection
  "The persisted /themes selection, or nil; unreadable state is ignored."
  []
  (when theme-selection-path
    (def t (string/trim (or (try (util/slurp-or (theme-selection-path)) ([_] nil)) "")))
    (when (pos? (length t)) t)))

(defn launch-theme-name "The theme the next launch paints in: the saved selection, else the configured one." []
  (or (saved-theme-selection) (configured-theme-name)))

(defn save-theme-selection
  "Persist NAME as the /themes selection -- nil forgets it.  Where it could
  not be, and why, or nil."
  [name]
  (when theme-selection-path
    (def p (theme-selection-path))
    (try (do (if name (util/write-atomic p name) (when (util/exists? p) (os/rm p))) nil)
      # (That the file beside it would not open says no more than the place.)
      ([e] (string (util/home-abbreviated p) (if (string/find ".tmp-" e) "" (string ": " e)))))))

(var engaged-name "The theme the palette was last engaged from, or nil." nil)

(defn engage-theme
  "Resolve NAME (default: the saved selection, else the configured theme)
  against the bundled and operator theme documents and install the palette.
  An empty NAME keeps the compiled defaults; a NAME no document carries
  raises.  USER-DOCUMENT (false for none) stands in for themes.json."
  [&named name user-document]
  (def name (or name (launch-theme-name)))
  (if (zero? (length name))
    theme/palette
    (do
      (def user (cond (= false user-document) nil
                      (nil? user-document) (read-user-themes)
                      user-document))
      (set theme/palette (palette-from-theme-colors (theme-colors-for-name name :user user)))
      (set engaged-name name)
      theme/palette)))
