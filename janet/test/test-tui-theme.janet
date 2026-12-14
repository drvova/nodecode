# test-tui-theme.janet -- the theme catalog: the bundled themes, the key
# chains, the derived tones, transparency, the selection and engagement.
#
# SPDX-License-Identifier: MIT
#
# Port of test/tui/theme-test.lisp's catalog tests.

(use ./harness)
(import /nodecode/json)
(import /nodecode/tui/theme)
(import /nodecode/tui/themes)

(def home (scratch-home "tui-theme"))

(defn theme-palette
  "The palette NAME paints from the bundled document and an optional USER one."
  [name &named bundled user]
  (themes/palette-from-theme-colors
    (themes/theme-colors-for-name name :bundled bundled :user user)))

(defn colored-palette [name & kvs]
  (theme-palette name :bundled (json/encode {"themes" [{"name" name "colors" (table ;kvs)}]})))

(defn fg [p tone] (get (p tone) :fg))
(defn bg [p tone] (get (p tone) :bg))

(deftest "bundled catalog lists the four themes"
  (check (deep= @["Tungstene" "Hello Kitty Lo-Fi" "Komorebi" "Blueprint Daylight"]
                (themes/theme-catalog :user false))))

(deftest "the operator's themes join the catalog after the bundled"
  (check (deep= @["Tungstene" "Hello Kitty Lo-Fi" "Komorebi" "Blueprint Daylight" "Mine"]
                (themes/theme-catalog :user `{"themes":[{"name":"Mine"},{"name":"Komorebi"}]}`))))

(deftest "Tungstene inherits the terminal background and keeps the other tones"
  (def transparent (theme-palette "Tungstene"))
  (def opaque (theme-palette "Tungstene" :user `{"themes":[{"name":"Tungstene","transparent-background":false}]}`))
  (check (nil? (bg transparent :background)) "Tungstene inherits the terminal canvas")
  (check (= [12 10 9] (bg opaque :background)) "explicit false restores the nominal canvas")
  (var same true)
  (eachp [tone style] transparent
    (unless (= tone :background)
      (unless (deep= style (opaque tone)) (set same false) (eprint "  differs: " tone))))
  (check same "only the canvas changes")
  (each name ["Hello Kitty Lo-Fi" "Komorebi" "Blueprint Daylight"]
    (check (bg (theme-palette name) :background) (string name " retains its canvas"))))

(deftest "transparent-background is a boolean and overlayable"
  (each bad ["null" "1" `"true"`]
    (check (try (do (themes/theme-colors-for-name "C" :bundled (string `{"themes":[{"name":"C","transparent-background":` bad `}]}`)) false)
             ([_] true))
           (string "rejects " bad)))
  (def document `{"themes":[{"name":"C","transparent-background":true,"colors":{"background-void":"#112233"}}]}`)
  (check (nil? (bg (theme-palette "C" :bundled document) :background)) "custom themes can inherit the terminal background")
  (check (= [17 34 51] (bg (theme-palette "C" :bundled document :user `{"themes":[{"name":"C","transparent-background":false}]}`) :background))
         "false overrides true without losing the nominal rgb")
  (set theme/palette (theme-palette "Komorebi"))
  (themes/engage-theme :name "Tungstene" :user-document false)
  (check (nil? (bg theme/palette :background)) "switching from opaque to transparent removes the canvas")
  (themes/engage-theme :name "Komorebi" :user-document false)
  (check (= [5 10 5] ((theme/style-for-tone :background) :bg)) "switching back restores it"))

(deftest "Tungstene overlay matches the choose chains"
  (def p (theme-palette "Tungstene"))
  (each [part tone rgb msg]
    [[bg :background nil "the frame inherits the terminal background"]
     [fg :foreground [231 229 228] "foreground #E7E5E4"]
     [fg :title [250 250 249] "title takes primary"]
     [fg :session-title [252 168 100] "session title takes accent1"]
     [fg :muted [189 185 182] "muted clears 4.5:1 on the brighter panels and the lifted row"]
     [fg :assistant [85 191 163] "assistant takes success"]
     [fg :user [251 146 60] "user takes user-input"]
     [fg :tool [252 168 100] "tool takes syntax-string"]
     [fg :danger [234 169 169] "danger clears 4.5:1 on the brighter panels and the lifted row"]
     [bg :composer [59 57 55] "composer takes background-input"]
     [fg :dialog-accent [246 168 104] "the docked list's accent takes user-input, lifted to read on the chosen row"]
     [bg :user-block [59 57 55] "user block takes the hover surface"]
     [bg :section [16 14 13] "section takes background-chrome"]
     [fg :approval [253 186 116] "approval takes info"]
     [fg :inline-code [110 171 221] "inline code takes the answer's cool hue"]
     [fg :inline-strong [253 171 104] "strong takes the answer's warm accent"]
     [fg :syntax-command [253 186 116] "shell command words take syntax-type"]]
    (def got (part p tone))
    (check (= rgb got) (string/format "%s (%j)" msg got)))
  (check ((p :title) :bold))
  (check ((p :steer-preview) :dim))
  (check ((p :inline-strong) :bold)))

(deftest "Tungstene success is teal without changing other accents"
  (def colors (themes/theme-colors-for-name "Tungstene"))
  (def p (themes/palette-from-theme-colors colors))
  (check (= [85 191 163] (colors :success)))
  (each tone [:success :assistant :diff-added :diff-added-emphasis]
    (check (= [85 191 163] (fg p tone)) (string tone " shares the teal")))
  (check (= [250 139 62] (colors :accent2)))
  (check (= [124 201 16] (colors :accent4)))
  (check (= [101 163 13] (colors :syntax-builtin))))

(deftest "Tungstene derives inset-contrast and blends washes"
  (def p (theme-palette "Tungstene"))
  (check (= [24 21 19] (bg p :approval)) (string/format "approval %j" (bg p :approval)))
  (check (= [77 43 42] (bg p :diagnostic-block)) (string/format "diagnostic %j" (bg p :diagnostic-block))))

(deftest "derived chrome fills in when the theme omits it"
  (def p (colored-palette "Derived" "background-void" "#000000" "background-canvas" "#101010"))
  (check (= [4 4 4] (bg p :section)))
  (check (= [12 12 12] (bg p :approval))))

(deftest "a sparse theme keeps the compiled defaults"
  (def p (colored-palette "Sparse" "foreground" "#102030"))
  (check (= [16 32 48] (fg p :foreground)))
  (check (= [228 184 96] (fg p :tool)))
  (check (= [28 31 38] (bg p :background))))

(deftest "the user document overlays the bundled theme"
  (def p (theme-palette "Tungstene" :user (json/encode {"themes" [{"name" "Tungstene" "colors" {"accent1" [250 210 120]}}]})))
  (check (= [250 210 120] (fg p :session-title)))
  (check (= [85 191 163] (fg p :assistant))))

(deftest "theme documents tolerate jsonc and reject the unknown"
  (def document "{\n  // organism themes\n  \"themes\": [\n    {\"name\": \"C\", /* one */ \"colors\": {\"foreground\": \"#ffffff\", \"nonsense\": \"#000000\",}},\n  ],\n}")
  (def colors (themes/theme-colors-for-name "C" :bundled document))
  (check (= [255 255 255] (colors :foreground)))
  (check (nil? (colors :nonsense)))
  (check (try (do (themes/theme-colors-for-name "NoSuchTheme" :bundled document) false) ([_] true)))
  (check (try (do (themes/theme-colors-for-name "C" :bundled `{"themes":[{"name":"C","colors":{"foreground":"fff"}}]}`) false)
           ([_] true))))

(deftest "configured theme name reads general.theme"
  (check (= "Komorebi" (themes/configured-theme-name `{"general": {"theme": "Komorebi"}} // jsonc`)))
  (check (= "Tungstene" (themes/configured-theme-name "not json at all")))
  (check (= "Tungstene" (themes/configured-theme-name `{"general": {}}`))))

(deftest "engage-theme installs and an empty name keeps the defaults"
  (set theme/palette (theme/default-palette))
  (themes/engage-theme :name "Tungstene" :user-document false)
  (check (= [252 168 100] ((theme/style-for-tone :session-title) :fg)))
  (check (nil? ((theme/style-for-tone :background) :bg)))
  (set theme/palette (theme/default-palette))
  (def before theme/palette)
  (check (= before (themes/engage-theme :name ""))))

(deftest "the /themes selection persists and is forgotten"
  (check (nil? (themes/saved-theme-selection)))
  (themes/save-theme-selection "Komorebi")
  (check (= "Komorebi" (themes/saved-theme-selection)))
  (themes/engage-theme :user-document false)
  (check (= "Komorebi" themes/engaged-name) "the saved selection outranks the configured theme")
  (themes/save-theme-selection nil)
  (check (nil? (themes/saved-theme-selection))))

(deftest "every bundled theme keeps quiet text legible"
  (each name (themes/theme-catalog :user false)
    (def p (theme-palette name))
    (each tone [:muted :steer-preview :danger :syntax-comment]
      (each ground [:background :composer :user-block]
        (when (bg p ground)
          (check (>= (theme/contrast-ratio-x100 (fg p tone) (bg p ground)) 450)
                 (string name " " tone " on " ground)))))
    (check (>= (theme/contrast-ratio-x100 (fg p :diagnostic-block) (bg p :diagnostic-block)) 450)
           (string name " error text on its wash"))
    (check (< (theme/contrast-ratio-x100 (fg p :muted) (bg p :composer))
              (theme/contrast-ratio-x100 (fg p :foreground) (bg p :composer)))
           (string name " muted stays quieter")))
  (check (= [191 162 172] (fg (theme-palette "Hello Kitty Lo-Fi") :muted))))

(deftest "dim text clears the floor on every ground"
  (each name (themes/theme-catalog :user false)
    (set theme/palette (theme-palette name))
    (each tone [:foreground :muted]
      (def dimmed ((theme/dim-style (theme/style-for-tone tone)) :fg))
      (each ground theme/text-grounds
        (when-let [g ((theme/style-for-tone ground) :bg)]
          (check (>= (theme/contrast-ratio-x100 dimmed g) 450) (string name " dim " tone " on " ground))))))
  (set theme/palette (theme/default-palette)))

(deftest "thought is the complement of tool under every theme"
  (each colors [@{} (themes/theme-colors-for-name "Tungstene") (themes/theme-colors-for-name "Blueprint Daylight")
                @{:syntax-string [210 110 60] :transparent-background true}]
    (def p (themes/palette-from-theme-colors colors))
    (def warm (fg p :tool))
    (def total (+ (min ;warm) (max ;warm)))
    (check (= (tuple ;(map |(- total $) warm)) (fg p :thought)))))

(deftest "user block matches the composer and hover lifts its surface"
  (each colors [;(map |(themes/theme-colors-for-name $) (themes/theme-catalog :user false))
                ;(map (fn [k] @{k [240 245 250] :background-faded [1 2 3]})
                      [:background-input :background-inset :background-surface])
                @{}]
    (def p (themes/palette-from-theme-colors colors))
    (check (= (bg p :user-block) (bg p :composer)))
    (check (= (tuple ;(map |(min 255 (+ $ 26)) (bg p :user-block))) (bg p :user-block-hover)))
    (check (= (fg p :user-block) (fg p :user-block-hover))))
  (def p (themes/palette-from-theme-colors (themes/theme-colors-for-name "Tungstene")))
  (check (= [85 83 81] (bg p :user-block-hover))))

(deftest "a transparent theme turns onto a paper terminal"
  (set themes/terminal-canvas [250 246 238])
  (def p (theme-palette "Tungstene"))
  (check (>= (theme/contrast-ratio-x100 (fg p :foreground) [250 246 238]) 450) "ink reads on the paper")
  (set themes/terminal-canvas nil))

(deftest "the ansi256 cube round-trips"
  (check (= 196 (theme/rgb-to-ansi256 [255 0 0])))
  (check (= [255 0 0] (theme/ansi256-rgb 196)))
  (check (= [8 8 8] (theme/ansi256-rgb 232)))
  (check (nil? (theme/ansi256-rgb 256))))

(deftest "every bundled theme: the chosen row's text reads, and context's free swatch shows"
  (each name ["Tungstene" "Hello Kitty Lo-Fi" "Komorebi" "Blueprint Daylight"]
    (def p (themes/palette-from-theme-colors (themes/theme-colors-for-name name)))
    (defn c [t g] (theme/contrast-ratio ((p t) :fg) ((p g) :bg)))
    (check (>= (c :muted :panel-lift) 4.5) (string name ": a description on the chosen row"))
    (check (>= (c :dialog-accent :panel-lift) 4.5) (string name ": the accent on the chosen row"))
    (check (>= (c :context-free :composer) 3) (string name ": the free swatch on its panel"))
    (check (>= (theme/contrast-ratio-x100 ((p :sheet-undone) :fg) ((p :panel-lift) :bg)) 450)
           (string name ": /tree's quiet text on the chosen row"))
    (check (>= (theme/contrast-ratio-x100 ((p :rail-on) :fg) ((p :panel-lift) :bg)) 450)
           (string name ": a rail's on/now on the chosen row"))
    (check (>= (theme/contrast-ratio-x100 ((p :syntax-string) :fg) ((p :slab) :bg)) 450)
           (string name ": a code block's strings on its slab"))
    (each t [:context-history :context-prompt :context-tools]
      (check (>= (c t :composer) 3) (string name ": /context's " t " swatch on its panel")))
    # A transparent theme's header stands on the terminal's own canvas.
    (when-let [ground ((p :background) :bg)]
      (check (>= (theme/contrast-ratio-x100 ((p :session-title) :fg) ground) 450)
             (string name ": the session title in the header")))))

(deftest "a key's chip never sits on its sheet's own ground, light themes too"
  (each name ["Blueprint Daylight" "Tungstene"]
    (def colors (themes/theme-colors-for-name name))
    (def p (themes/palette-from-theme-colors colors))
    (def chip (get (p :key-chip) :bg))
    (check (not= chip (tuple ;(colors :background-surface))) (string name ": chip " (string/format "%q" chip)))
    (check (not= chip (get (p :composer) :bg)) (string name ": not the sheet's ground either"))))

(finish)
