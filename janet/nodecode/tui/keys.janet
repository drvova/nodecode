# keys.janet -- input material: dialog search, keybinds, the workspace file
# catalog, and paste normalization.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/keys.lisp.  A key code is what term/message gives: a
# keyword for a named key, the character's string for a typed one.  A chord
# keeps a letter lowercase.

(import ../term/message :as msg)
(import ../paths)
(import ../util)
(import ../json)
(import ./theme)
(import ../ui/list)

# ---------------------------------------------------------------- dialog search

(def max-dialog-search-chars "Bound on one dialog's search buffer, in characters." 128)
(def max-dialog-field-chars
  "Bound on one dialog's text field, in characters: past any key, name or
  path, and far short of the wrong clipboard pasted into it."
  4096)

# The matcher is the UI library's list query (ui/list).

(defn- upper? [b] (and b (<= 65 b 90)))

(def search-word-start?
  "Whether TEXT's byte at INDEX opens a word (ui/list)."
  list/word-start?)

(def search-subsequence?
  "Whether NEEDLE's bytes appear in HAYSTACK in order (ui/list)."
  list/subsequence?)

(def search-score
  "How well a row exposing FIELDS (priority order) answers SEARCH: a number
  to rank by, or nil when some query token answers no field (ui/list)."
  list/match-score)

# ---------------------------------------------------------------------- keybinds

(defn key-chord "One configured key." [code &named ctrl alt shift]
  {:code code :ctrl (truthy? ctrl) :alt (truthy? alt) :shift (truthy? shift)})

(def key-names
  "The named keys: [code label & config-spellings]."
  [[:enter "Enter"] [:tab "Tab"] [:escape "Esc" "escape"]
   [:backspace "Backspace"] [:delete "Delete" "del"]
   [:up "Up"] [:down "Down"] [:left "Left"] [:right "Right"] [" " "Space"]
   [:page-up "PgUp" "pageup"] [:page-down "PgDn" "pagedown" "pgdown"]
   [:home "Home"] [:end "End"]
   [:f1 "F1"] [:f2 "F2"] [:f3 "F3"] [:f4 "F4"] [:f5 "F5"] [:f6 "F6"] [:f7 "F7"] [:f8 "F8"]
   [:f9 "F9"] [:f10 "F10"] [:f11 "F11"] [:f12 "F12"]])

(defn- spelled? [part row]
  (def p (string/ascii-lower part))
  (some |(= p (string/ascii-lower $)) (array/slice row 1)))

(defn parse-key-chord
  "The `+`-joined chord grammar (ctrl/mod, alt, shift around one key part):
  a chord, :none for \"none\", nil when malformed."
  [text]
  (def trimmed (string/trim (or text "")))
  (if (= "none" (string/ascii-lower trimmed))
    :none
    (do
      (var ctrl false) (var alt false) (var shift false) (var code nil) (var bad false)
      (each raw (string/split "+" trimmed)
        (def part (string/trim raw " \t"))
        (def low (string/ascii-lower part))
        (cond bad nil
              (or (= low "ctrl") (= low "mod")) (set ctrl true)
              (= low "alt") (set alt true)
              (= low "shift") (set shift true)
              (nil? code)
              (set code (or (when-let [row (find |(spelled? part $) key-names)] (row 0))
                            (and (= 1 (length part)) (string/ascii-lower part))
                            (do (set bad true) nil)))
              (set bad true)))
      (when (and code (not bad)) (key-chord code :ctrl ctrl :alt alt :shift shift)))))

(def hint-arrow-keys "The arrow glyphs a key hint names." {"←" :left "→" :right "↑" :up "↓" :down})

(defn hint-key-press
  "The key press the hint LABEL names, as a fresh message, the first where it
  names two (`esc/←'); nil for a label naming none.  A capital names no key."
  [text]
  (def whole (string/trim (or text "")))
  (def lbl (or (find |(not (empty? $)) (string/split "/" whole)) whole))
  (def chord (if-let [a (hint-arrow-keys lbl)] (key-chord a)
               (and (= lbl (string/ascii-lower lbl)) (parse-key-chord lbl))))
  (when (and (dictionary? chord)
             (or (keyword? (chord :code)) (and (= 1 (length (chord :code))) (< (in (chord :code) 0) 128))))
    (msg/key (chord :code)
             :mod (bor (if (chord :ctrl) msg/mod-ctrl 0) (if (chord :alt) msg/mod-alt 0)
                       (if (chord :shift) msg/mod-shift 0))
             :text (if (and (string? (chord :code)) (not (chord :ctrl)) (not (chord :alt))) (chord :code) ""))))

(defn hint-key-label?
  "Whether WORD, a key hint's first word, is a cap's."
  [word]
  (defn key? [part]
    (and (pos? (length part))
         (or (do (var rest part) (var ok true)
               (while (and ok (pos? (length rest)))
                 (if-let [g (find |(string/has-prefix? $ rest) (keys hint-arrow-keys))]
                   (set rest (string/slice rest (length g)))
                   (set ok false)))
               ok)
             (truthy? (hint-key-press part)))))
  (or (= word "type") (all key? (string/split "/" (or word "")))))

(def keybind-actions
  "The declarative default keymap: [action label default-chord-strings]."
  [[:quit "Quit" ["ctrl+q" "ctrl+d"]]
   [:interrupt "Clear the draft, else stop the turn; twice quits" ["ctrl+c"]]
   [:submit "Submit message" ["enter"]]
   [:submit-turn-queue "While a turn runs, queue the prompt behind it" ["tab"]]
   [:insert-newline "Insert newline" ["shift+enter" "alt+enter" "ctrl+j"]]
   [:accept-suggestion "Accept the highlighted suggestion in the menu" ["tab"]]
   [:history-previous "Previous prompt / suggestion" ["up"]]
   [:history-next "Next prompt / suggestion" ["down"]]
   [:history-dialog "Browse every past prompt" ["ctrl+r"]]
   [:sessions-dialog "Open or close the sessions picker" ["ctrl+s"]]
   [:rename "Rename the highlighted session in the sessions picker" ["f2"]]
   [:toggle-viewport "Switch Developer / Standard view" ["ctrl+o"]]
   [:toggle-dialog-fullscreen "Full screen for the open dialog, again to restore" ["ctrl+f"]]
   [:page-up "Scroll transcript up" ["pgup"]]
   [:page-down "Scroll transcript down" ["pgdn"]]
   [:scroll-home "Jump to transcript top (empty prompt)" ["home"]]
   [:scroll-end "Jump to transcript bottom (empty prompt)" ["end"]]
   [:help "Open keyboard help (empty prompt)" ["?"]]
   [:open-command-palette "Open command palette (empty prompt)" ["ctrl+p"]]
   [:cycle-effort "Cycle reasoning effort" ["shift+tab"]]
   [:paste-image "Paste image from clipboard" ["ctrl+v" "ctrl+alt+v"]]
   [:external-editor "Edit the prompt in $VISUAL/$EDITOR" ["ctrl+g"]]
   [:copy-selection "Copy selection" ["ctrl+shift+c"]]
   [:select-transcript "Select transcript text with the keyboard" ["ctrl+y"]]
   [:redraw "Paint the screen again" ["ctrl+l"]]])

(defn keybinds-path
  "Where user keybind overrides live: ~/.nodecode/keybinds.json, a JSON object
  of snake_case action name (or a slash line) to one chord string."
  []
  (paths/home "keybinds.json"))

(defn load-keybind-overrides
  "The override document as [[action chord-string] ...], a slash line's key
  riding as its string; nil when unreadable."
  [&opt path]
  (try
    (let [document (json/decode (slurp (or path (keybinds-path))))]
      (when (dictionary? document)
        (array/concat
          (seq [[action] :in keybind-actions
                        :let [v (document (string/replace-all "-" "_" (string action)))]
                :when (string? v)]
            [action v])
          (seq [[line v] :pairs document :when (and (string? v) (string/has-prefix? "/" line))]
            [(string/trim line) v]))))
    ([_] nil)))

(defn function-key? "Whether CODE is one of F1-F12." [code]
  (and (keyword? code) (truthy? (peg/match ~(* "f" (some :d) -1) (string code)))))

(defn- alpha? [s] (and (string? s) (= 1 (length s)) (let [b (in s 0)] (or (<= 65 b 90) (<= 97 b 122)))))

(defn key-chords-overlap?
  "Whether one key press could match both chords A and B."
  [a b]
  (defn same [k] (= (truthy? (a k)) (truthy? (b k))))
  (def code (a :code)) (def other (b :code))
  (and (same :ctrl) (same :alt)
       (if (string? code)
         (and (string? other) (= (string/ascii-lower code) (string/ascii-lower other))
              (or (and (alpha? code) (not (a :ctrl))) (same :shift)))
         (and (= code other) (same :shift)))))

(defn resolve-keybinds
  "The resolved keymap: action -> chords, and :keybind-slash-lines ->
  [[chord line] ...].  An override replaces an action's chords, \"none\"
  unbinds it, a malformed one keeps the defaults; a slash line binds only a
  parsing chord with ctrl, alt or an F-key that no action holds."
  [&opt overrides]
  (default overrides (load-keybind-overrides))
  (def keymap @{})
  (each [action _ defaults] keybind-actions
    (put keymap action (filter dictionary? (map parse-key-chord defaults))))
  (each [action spec] (or overrides [])
    (def chord (parse-key-chord spec))
    (when (keyword? action)
      (cond (= chord :none) (put keymap action @[])
            (dictionary? chord) (put keymap action @[chord]))))
  (put keymap :keybind-slash-lines
       (seq [[line spec] :in (or overrides [])
             :let [chord (and (string? line) (parse-key-chord spec))]
             :when (and (dictionary? chord)
                        (or (chord :ctrl) (chord :alt) (function-key? (chord :code)))
                        (not (some (fn [[action]] (find |(key-chords-overlap? chord $) (keymap action)))
                                   keybind-actions)))]
         [chord line]))
  keymap)

(defn key-chord-matches?
  "Whether the pressed CODE+MOD is CHORD; a letter's case stands in for shift."
  [chord code mod]
  (defn agrees [bit flag] (= (not (msg/mod-contains mod bit)) (not flag)))
  (def shifted (agrees msg/mod-shift (chord :shift)))
  (def spec (chord :code))
  (and (agrees msg/mod-ctrl (chord :ctrl))
       (agrees msg/mod-alt (chord :alt))
       (if (string? spec)
         (and (string? code) (= (string/ascii-lower spec) (string/ascii-lower code))
              (or (not (alpha? code)) (upper? (in code 0)) shifted))
         (and (= spec code) shifted))))

(defn keybind-matches?
  "Whether the pressed key dispatches ACTION under KEYMAP."
  [keymap action code mod]
  (truthy? (find |(key-chord-matches? $ code (or mod 0)) (or (keymap action) []))))

(defn keybind-slash-line
  "The slash line KEYMAP binds to the pressed CODE+MOD, else nil."
  [keymap code mod]
  (when-let [r (find |(key-chord-matches? ($ 0) code (or mod 0)) (or (keymap :keybind-slash-lines) []))]
    (r 1)))

(defn key-chord-label
  "The display label: Ctrl+Alt+Shift prefixes, then the key name."
  [chord]
  (def code (chord :code))
  (def row (find |(= ($ 0) code) key-names))
  (string (if (chord :ctrl) "Ctrl+" "") (if (chord :alt) "Alt+" "") (if (chord :shift) "Shift+" "")
          (cond row (row 1)
                (string? code) (string/ascii-upper code)
                (let [n (string code)] (util/capitalized n)))))

(defn keybind-line-label
  "Every chord KEYMAP binds to the slash LINE joined with \" / \", or nil."
  [keymap line]
  (def chords (seq [[c l] :in (or (keymap :keybind-slash-lines) []) :when (= l line)] c))
  (unless (empty? chords) (string/join (map key-chord-label chords) " / ")))

(defn keybind-chords-label
  "Every bound chord for ACTION joined with \" / \", UNBOUND (default
  \"Unbound\") when none."
  [keymap action &named unbound]
  (def chords (keymap action))
  (if (and chords (not (empty? chords)))
    (string/join (map key-chord-label chords) " / ")
    (if (nil? unbound) "Unbound" unbound)))

# ------------------------------------------------------- workspace file catalog

(defn file-catalog-skip-name?
  "Hidden entries and the fixed build/vendor directories."
  [name]
  (or (zero? (length name)) (string/has-prefix? "." name)
      (index-of name ["bazel-bin" "bazel-out" "bazel-testlogs" "node_modules" "target" "zig-cache" "zig-out"])))

(def file-catalog-max-entries "The most workspace files the @ catalog holds." 2048)

(defn- ci< [a b] (< (string/ascii-lower a) (string/ascii-lower b)))

(defn workspace-file-catalog
  "Relative paths of the workspace files @-mentions complete against,
  breadth first, hidden and vendored names skipped, bounded, sorted
  case-insensitively."
  [root &named max-entries max-depth]
  (default max-entries file-catalog-max-entries)
  (default max-depth 10)
  (def entries @[])
  (var level @[[root nil]])
  (var depth 0)
  (var full false)
  (while (and (<= depth max-depth) (not (empty? level)) (not full))
    (def next @[])
    (each [dir rel] level
      (def names (sort (try (os/dir dir) ([_] @[]))))
      (each name names
        (def path (string dir "/" name))
        (def kind (try (os/stat path :mode) ([_] nil)))
        (cond full nil
              (file-catalog-skip-name? name) nil
              (= kind :directory) (when (< depth max-depth) (array/push next [path (if rel (string rel "/" name) name)]))
              (>= (length entries) max-entries) (set full true)
              (array/push entries (if rel (string rel "/" name) name)))))
    (set level next)
    (++ depth))
  (sort entries ci<))

(def path-listing-max-entries "The most entries one folder's listing keeps." 4096)

(defn path-listing
  "FOLDER's own entries for an @ path token as [name folder?] sorted
  case-insensitively, hidden names kept; nil when unreadable."
  [folder]
  (when-let [names (try (os/dir folder) ([_] nil))]
    (def out @[])
    (each name (array/slice names 0 (min (length names) path-listing-max-entries))
      (array/push out [name (= :directory (try (os/stat (string folder "/" name) :mode) ([_] nil)))]))
    (sort out (fn [a b] (ci< (a 0) (b 0))))))

# -------------------------------------------------------------- paste normalization

(def paste-collapse-max-lines 10)
(def paste-collapse-max-chars 1000)

(defn pictured-text
  "TEXT as the composer takes it in: CR and CRLF collapse to LF, every other
  control codepoint its Control Picture."
  [text]
  (def t (string/replace-all "\r" "\n" (string/replace-all "\r\n" "\n" text)))
  (string/join (map theme/display-text (string/split "\n" t)) "\n"))

(defn normalize-pasted-text
  "Pictured text less the newlines it ends on: its first line's indent and
  its outer blanks are part of what was pasted."
  [text]
  (string/trimr (pictured-text text) "\n"))
