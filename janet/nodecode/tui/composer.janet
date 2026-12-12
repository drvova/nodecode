# composer.janet -- the composer: its status, pastes, the @file lane and
# the painted box.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/composer.lisp's core (composer status, paste capture and
# expansion, the @ workspace-path suggestions with their ghost and
# dropdown) and frame.lisp's composer-rows (the boxed composer, its steer
# rail and key chips, the single-line mode of short windows).
#
# The dropdown carries the lanes (composer.lisp composer-suggestions-for):
# the slash catalog (tui/slash.janet) owns a `/` draft, a cell's sigil lane
# (tui/composer-lanes.janet) its own sigil, the @ workspace path lane the
# rest.  An image pasted -- the clipboard's picture on an empty paste or
# the paste-image key, or a paste that is only an image file's path -- is
# staged behind an `[Image #N] ' marker and goes with the next submit as
# start_turn's image content.

(import ../util)
(import ../term/program)
(import ../image/facts)
(import ./theme)
(import ./format)
(import ./editor)
(import ./keys)
(import ./model :as m)
(import ./slash)
(import ./composer-lanes :as lanes)
(import ./prompt-highlight :as hl)
(import ./select)
(import ./transcript/layout :as lay)
(import ../ui/layout)
(import ../ui/bar)
(import ../ui/panel)

(def seg lay/seg)

# --------------------------------------------------------------- the status

(def selection-copy-failed-hint
  "Copy failed: no clipboard path worked here. Shift+drag selects with the terminal's own selection")

(defn composer-draft "The composer's text." [model] (editor/value (model :editor)))

(defn status-text-lines "TEXT's lines at WIDTH, each wrapped, a blank line kept." [text width]
  (mapcat |(let [w (theme/wrapped-lines $ (max 1 width))] (if (empty? w) @[""] w))
          (string/split "\n" text)))

(var answer-list-hook
  "(fn [model text title]) opening TEXT too tall for the composer as a list
  (tui/dialog.janet's Answer picker)."
  nil)

(defn show-status
  "Say TEXT in the composer status (a failure with ERROR-P); nil or empty
  takes it down.  A failure or a several-line answer is held until the
  composer moves off the draft it was said over; news stands 5 seconds.
  Text taller than the composer may grow opens as a searchable list titled
  TITLE (the Answer picker) while no dialog is open; under one it is cut to
  what fits, the last line saying how many lines were cut.  A several-line
  failure says its one-line summary in the Standard viewport (` · N more
  lines' after it), every line in Developer."
  [model text &named error-p title]
  (def text (and (bytes? text) (string/trimr text)))
  (def text (if (and text error-p (not= :developer (model :tool-detail)))
              (let [[said hidden] (format/error-summary text)]
                (if (pos? hidden) (string said (lay/hidden-lines-text hidden)) text))
              text))
  (def width (m/composer-text-width (model :term-width)))
  (def lines (and text (pos? (length text)) (status-text-lines text width)))
  (cond
    (not lines)
    (put model :composer-status nil)
    # Taller than the composer may grow, while no dialog is open: a list
    # titled TITLE, the Answer picker.
    (and answer-list-hook (nil? (model :dialog))
         (> (length lines) (m/composer-max-rows (model :term-height))))
    (do (put model :composer-status nil)
      (answer-list-hook model text (or title "Answer")))
    (let [cap (max 1 (m/composer-max-rows (model :term-height)))
          shown (if (> (length lines) cap)
                  (string (string/join (array/slice lines 0 (dec cap)) "\n")
                          "\n… " (- (length lines) cap -1) " more lines")
                  text)]
      (put model :composer-status
           @{:text shown :error-p (truthy? error-p) :held (truthy? (or error-p (> (length lines) 1)))
             :draft (composer-draft model) :born (os/clock :monotonic)})))
  nil)

(defn active-status
  "The composer status while it stands, else nil: news stands its :for
  seconds (5 unless said)."
  [model]
  (when-let [s (model :composer-status)]
    (if (if (s :held) (= (s :draft) (composer-draft model)) (< (- (os/clock :monotonic) (s :born)) (or (s :for) 5)))
      s
      (do (put model :composer-status nil) nil))))

(defn composer-status-lines
  "[lines under status] of the status at WIDTH, or nil: every status over an
  empty composer, under a draft only a held one."
  [model width]
  (def s (active-status model))
  (def empty (= "" (composer-draft model)))
  (when (and s (or empty (s :held)))
    [(status-text-lines (s :text) width) (not empty) s]))

(defn note-status-rows
  "Record on MODEL the composer rows its status asks for this frame (read
  by model/composer-visible-rows): the status's lines over an empty
  composer, the draft plus them under one."
  [model]
  (def columns (if (m/shell-footer? (model :term-height)) (m/composer-text-width (model :term-width)) (max 1 (- (model :term-width) 2))))
  (put model :status-rows
       (when-let [[lines under] (composer-status-lines model columns)]
         (if under (+ (editor/height (model :editor)) (length lines)) (length lines)))))

# --------------------------------------------------------------- pastes

(defn attach-composer-paste
  "Insert pasted TEXT: verbatim when small, else a `[Paste #N] ' marker
  whose content is expanded at submit.  True when anything landed."
  [model text]
  (def normalized (keys/normalize-pasted-text (or text "")))
  (when (pos? (length normalized))
    (if (or (> (length normalized) keys/paste-collapse-max-chars)
            (> (inc (length (string/find-all "\n" normalized))) keys/paste-collapse-max-lines))
      (let [id (inc (model :paste-counter))]
        (put model :paste-counter id)
        (editor/insert (model :editor) (string "[Paste #" id "] "))
        (array/push (model :pastes) [id normalized]))
      (editor/insert (model :editor) normalized))
    true))

(defn attach-composer-prompt
  "Put TEXT, a prompt the command line gave, in the composer exactly:
  verbatim when a paste would land unchanged, else a `[Paste #N]' marker
  whose stash is TEXT itself."
  [model text]
  (if (and (= text (keys/normalize-pasted-text text))
           (<= (length text) keys/paste-collapse-max-chars)
           (<= (inc (length (string/find-all "\n" text))) keys/paste-collapse-max-lines))
    (editor/insert (model :editor) text)
    (let [id (inc (model :paste-counter))]
      (put model :paste-counter id)
      (editor/insert (model :editor) (string "[Paste #" id "]"))
      (array/push (model :pastes) [id text]))))

(defn expand-composer-pastes
  "TEXT with every stored `[Paste #N]' marker replaced by its content."
  [model text]
  (def stash (model :pastes))
  (def peg (peg/compile ~(% (any (+ (/ (<- (* "[Paste #" (some :d) "]"))
                                       ,(fn [marker] (or (when-let [p (find |(= marker (string "[Paste #" ($ 0) "]")) stash)] (p 1))
                                                         marker)))
                                    (<- 1))))))
  (in (peg/match peg text) 0))

(defn clear-composer-attachments "Drop stored pastes and staged images after a submit consumed them." [model]
  (array/clear (model :pastes))
  (array/clear (or (model :pending-images) @[])))

# --------------------------------------------------------------- images

(def image-media-types
  "The picture types the clipboard is asked for, in order (Zig image_media_types)."
  ["image/png" "image/jpeg" "image/webp" "image/gif"])

(def image-max-bytes "The bytes one pasted picture may take: a provider's ceiling." (* 5 1024 1024))

(def mac-clipboard-png
  "The Mac pasteboard's image as base64 PNG, through osascript's JavaScript:
  a screenshot lands there as PNG, an image copied from Preview or a page
  as TIFF, which is re-encoded."
  `ObjC.import('AppKit'); var p = $.NSPasteboard.generalPasteboard; var d = p.dataForType('public.png');
if (d.isNil()) { var t = p.dataForType('public.tiff');
  if (!t.isNil()) d = $.NSBitmapImageRep.imageRepWithData(t).representationUsingTypeProperties($.NSBitmapImageFileTypePNG, $({})); }
d.isNil() ? '' : d.base64EncodedStringWithOptions(0).js`)

(def windows-clipboard-image
  "The Windows clipboard's image as one `MEDIA-TYPE BASE64' line, through
  Windows PowerShell: the PNG a browser or the snipping tool puts there, else
  the first image file copied in Explorer, else the bitmap a screenshot key
  leaves, re-encoded as PNG.  Nothing is printed, and the exit is 1, when the
  clipboard holds no image.  No cmdlet runs, so no module loads: a cold run
  is the .NET start alone, about a fifth of a second."
  ``$ProgressPreference = 'SilentlyContinue'
$ErrorActionPreference = 'Stop'
[void][Reflection.Assembly]::LoadWithPartialName('System.Windows.Forms')
[void][Reflection.Assembly]::LoadWithPartialName('System.Drawing')
$types = @{ '.png' = 'image/png'; '.jpg' = 'image/jpeg'; '.jpeg' = 'image/jpeg'; '.gif' = 'image/gif'; '.webp' = 'image/webp' }
$d = [Windows.Forms.Clipboard]::GetDataObject()
if ($d -eq $null) { exit 1 }
$png = $d.GetData('PNG')
if ($png -is [IO.MemoryStream]) { 'image/png ' + [Convert]::ToBase64String($png.ToArray()); exit 0 }
if ($d.GetDataPresent([Windows.Forms.DataFormats]::FileDrop)) {
  foreach ($f in $d.GetData([Windows.Forms.DataFormats]::FileDrop)) {
    $t = $types[[IO.Path]::GetExtension($f).ToLowerInvariant()]
    if ($t) { $t + ' ' + [Convert]::ToBase64String([IO.File]::ReadAllBytes($f)); exit 0 }
  }
}
$i = [Windows.Forms.Clipboard]::GetImage()
if ($i -ne $null) { $m = [IO.MemoryStream]::new(); $i.Save($m, [Drawing.Imaging.ImageFormat]::Png); 'image/png ' + [Convert]::ToBase64String($m.ToArray()); exit 0 }
exit 1``)

(defn windows-clipboard-image-argv
  "The argv that runs `windows-clipboard-image': Windows PowerShell, which
  every Windows box carries, single-threaded as the clipboard requires, the
  script passed as -EncodedCommand (UTF-16LE base64) so no quote of it meets
  the command line.  The script is ASCII, so each byte is one UTF-16 unit."
  []
  (def utf16le (buffer/new (* 2 (length windows-clipboard-image))))
  (each b windows-clipboard-image (buffer/push-byte utf16le b 0))
  ["powershell.exe" "-NoProfile" "-NonInteractive" "-STA" "-EncodedCommand"
   (util/base64-encode utf16le)])

(defn clipboard-image-line
  "LINE as `windows-clipboard-image' prints it => [MEDIA-TYPE BASE64], or nil
  when it names no image type or carries no payload."
  [line]
  (when-let [space (and line (string/find " " line))]
    (def media-type (string/slice line 0 space))
    (def base64 (string/slice line (inc space)))
    (when (and (index-of media-type image-media-types) (pos? (length base64)))
      [media-type base64])))

(defn- command-output
  "The output of the first of ARGVS that exits 0 with some, trimmed; nil."
  [argvs]
  (var out nil)
  (each argv argvs
    (unless out
      (def r (try (util/run argv) ([_] nil)))
      (when (and r (zero? (r :code)))
        (def text (string/trim (string (r :out))))
        (unless (empty? text) (set out text)))))
  out)

(defn read-clipboard-image-base64
  "[MEDIA-TYPE BASE64] for the system clipboard's picture, or nil: a Mac
  answers PNG from its pasteboard; Windows answers the type and the payload
  together, in one PowerShell run; elsewhere wl-paste, then xclip, are
  asked for each type in turn, captured through base64."
  []
  (when (= :windows (os/which))
    (break (clipboard-image-line (command-output [(windows-clipboard-image-argv)]))))
  (var found nil)
  (each media-type image-media-types
    (unless found
      (when-let [out (if (= :macos (os/which))
                       (and (= media-type "image/png")
                            (command-output [["osascript" "-l" "JavaScript" "-e" mac-clipboard-png]]))
                       (command-output [["sh" "-c" (string "wl-paste --type " media-type " 2>/dev/null | base64 -w0")]
                                        ["sh" "-c" (string "xclip -selection clipboard -t " media-type " -o 2>/dev/null | base64 -w0")]]))]
        (set found [media-type out]))))
  found)

(defn stage-composer-image
  "Stage one picture as a pending attachment of MODEL's next submit, behind
  an `[Image #N] ' marker typed where the caret is.  True."
  [model media-type base64]
  (unless (model :pending-images) (put model :pending-images @[]))
  (editor/insert (model :editor) (string "[Image #" (inc (length (model :pending-images))) "] "))
  (array/push (model :pending-images) [media-type base64])
  true)

(defn paste-clipboard-image
  "Stage the system clipboard's picture in MODEL's composer, read off the
  loop (a model no loop runs reads it at once); says so when there is none."
  [model]
  (def then (fn [model found]
              (if (and (indexed? found) (= 2 (length found)))
                (stage-composer-image model ;found)
                (show-status model "No image on the clipboard"))
              [model nil]))
  (if-let [prog (model :program)]
    (ev/go (fn [] (program/send prog @{:type :off-loop :then then
                                       :value (try (read-clipboard-image-base64) ([_] nil))})))
    (then model (read-clipboard-image-base64)))
  true)

(defn pasted-image-file
  "TEXT, a paste, when it is nothing but the path of an image file:
  [MEDIA-TYPE BASE64], else nil (image/facts's pasted-image-file)."
  [text]
  (facts/pasted-image-file text image-max-bytes))

(defn composer-content
  "The start_turn content for TEXT with MODEL's staged pictures: the text
  item, then an image item each; nil while none is staged."
  [model text]
  (def images (or (model :pending-images) []))
  (unless (empty? images)
    @[@{"type" "text" "text" text}
      ;(map (fn [[media-type data]] @{"type" "image" "source" @{"type" "base64" "media_type" media-type "data" data}})
            images)]))

# ---------------------------------------------------------- the @ file lane

(def dropdown-max-rows "Suggestion rows the dropdown shows." 8)

(defn composer-token
  "[start filter] of the @ token the caret ends, or nil."
  [model]
  (def ed (model :editor))
  (def line ((ed :lines) (ed :row)))
  (def col (ed :col))
  (var s col)
  (while (and (pos? s) (not (theme/blank-byte? (in line (dec s))))) (-- s))
  (def sigil (lanes/composer-sigil model "file"))
  (when (and sigil (< s col) (= (sigil 0) (in line s)))
    [s (string/slice line (inc s) col)]))

(defn file-suggestions
  "The @ lane's rows for FILTER: [path ...] ranked by the search score,
  the catalog walked once per token."
  [model filter]
  (unless (model :file-catalog)
    (put model :file-catalog (try (keys/workspace-file-catalog (os/cwd)) ([_] @[]))))
  (def scored (seq [p :in (model :file-catalog)
                    :let [s (if (empty? filter) 0 (keys/search-score filter [p]))]
                    :when s]
                [s p]))
  (map |($ 1) (array/slice (sort-by |(- ($ 0)) scored) 0 (min dropdown-max-rows (length scored)))))

(defn- editor-at-end? [ed]
  (and (= (ed :row) (dec (length (ed :lines)))) (= (ed :col) (length (last (ed :lines))))))

(defn slash-suggestion-rows
  "The slash lane's rows for the composer's TEXT: one per catalog entry
  whose name or alias the typed /prefix starts, nil when none."
  [model text]
  (when-let [entries (slash/suggestions text)]
    (def typed (string/slice text 1))
    (unless (empty? entries)
      (seq [e :in entries]
        (def alias (find |(string/has-prefix? (string/ascii-lower typed) $) (e :aliases)))
        (def via (if (and alias (not (string/has-prefix? (string/ascii-lower typed) (e :name)))) alias nil))
        @{:source :slash :entry e :text (slash/command-label e)
          :alias (if (empty? (e :aliases)) "" (string/join (map |(string "/" $) (e :aliases)) ", "))
          :detail (e :description)
          :remainder (let [n (or via (e :name))]
                       (if (string/has-prefix? (string/ascii-lower typed) n) (string/slice n (length typed)) ""))}))))

(defn composer-suggestions
  "The dropdown's rows for the composer's live text, or nil: the slash
  catalog owns a `/` draft outright, the @ file lane takes the rest."
  [model]
  (def text (composer-draft model))
  (unless (or (= (model :suggestion-dismissed) text) (model :dialog))
    (or (slash-suggestion-rows model text)
        (when-let [[lane token] (and (editor-at-end? (model :editor)) (lanes/composer-active-lane model text))]
          (def rows (lanes/lane-token-suggestions model lane token text))
          (unless (empty? rows) (array/slice rows 0 (min (length rows) 64))))
        (when-let [[_ filter] (composer-token model)]
          (def rows (file-suggestions model filter))
          (unless (empty? rows)
            (seq [p :in rows]
              @{:source :file :text (string (lanes/composer-sigil model "file") p) :path p :detail "" :alias ""
                :remainder (if (string/has-prefix? filter p) (string/slice p (length filter)) "")}))))))

(defn selected-suggestion "The highlighted row of the live lane, else nil." [model]
  (when-let [rows (composer-suggestions model)]
    (rows (% (or (model :suggestion-selection) 0) (length rows)))))

(defn accept-suggestion
  "Complete the highlighted row: a slash row rewrites the composer with the
  canonical /name alone, an @ row replaces the token with its path and a
  space.  True when one was accepted."
  [model]
  (when-let [pick (selected-suggestion model)]
    (def ed (model :editor))
    (case (pick :source)
      :slash (do (editor/reset ed) (editor/insert ed (pick :text)))
      # A lane row replaces the token after its sigil with its text and a space.
      :lane (let [line ((ed :lines) (ed :row))
                  start (max 0 (- (ed :col) (length (pick :replace))))]
              (put (ed :lines) (ed :row) (string (string/slice line 0 start) (string/slice line (ed :col))))
              (put ed :col start)
              (put ed :epoch (inc (ed :epoch)))
              (editor/insert ed (string (pick :text) " ")))
      (when-let [[start _] (composer-token model)]
        (def line ((ed :lines) (ed :row)))
        (put (ed :lines) (ed :row) (string (string/slice line 0 (inc start)) (string/slice line (ed :col))))
        (put ed :col (inc start))
        (put ed :epoch (inc (ed :epoch)))
        (editor/insert ed (string (pick :path) " "))))
    (put model :suggestion-selection 0)
    true))

(defn composer-dropdown-key
  "Move the dropdown's selection for :up / :down, accept for :tab.  True
  when the key was the dropdown's."
  [model key]
  (when-let [rows (composer-suggestions model)]
    (def n (length rows))
    (def sel (or (model :suggestion-selection) 0))
    (case key
      :up (do (put model :suggestion-selection (% (+ sel n -1) n)) true)
      :down (do (put model :suggestion-selection (% (inc sel) n)) true)
      :tab (accept-suggestion model))))

(defn composer-ghost-remainder
  "The selected row's remainder past the typed text, dim after the caret
  while it sits at the end of the text, or nil."
  [model]
  (def ed (model :editor))
  (when (and (pos? (length (composer-draft model))) (editor-at-end? ed))
    (when-let [pick (selected-suggestion model)]
      (def r (pick :remainder))
      (when (pos? (length r)) r))))

(defn suggestion-hotkey
  "The chord ROW's command also answers to, or nil."
  [model row]
  (when-let [e (row :entry)]
    (or (when-let [action (e :keybind)
                   chord (first (get (model :keymap) action []))]
          (keys/key-chord-label chord))
        (keys/keybind-line-label (model :keymap) (string "/" (e :name))))))

(defn dropdown-rows
  "The suggestion panel docked under the composer: the windowed rows (eight
  at most) on the composer's surface, the completion target in the
  command-word tone, the selected row's description brightened, a hotkey
  lane at the right, then one padding row."
  [model width bg]
  (when-let [rows (composer-suggestions model)]
    (def height (model :term-height))
    (def count (length rows))
    (def room (max 0 (- height (m/shell-overhead height (m/composer-visible-rows model)) 1)))
    (def panel (min (inc (min count dropdown-max-rows)) room))
    (when (>= panel 2)
      (def visible (dec panel))
      (def sel (% (or (model :suggestion-selection) 0) count))
      (def top (max 0 (min (- count visible) (inc (- sel visible)))))
      (def window (array/slice rows top (+ top visible)))
      (def margin (m/composer-left-margin height))
      (def indent (m/composer-text-indent height))
      (def box (m/composer-box-width width))
      (def surface (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone :user-block) :bg)))
      (defn label-width [r] (+ (theme/text-display-width (r :text))
                               (if (pos? (length (r :alias))) (+ 3 (theme/text-display-width (r :alias))) 0)))
      (def widest (max 0 ;(map label-width window)))
      (def hotkeys (map |(suggestion-hotkey model $) window))
      (def key-width (max 0 ;(map |(if $ (theme/text-display-width $) 0) hotkeys)))
      (def scrolls (> count visible))
      (def body
        (seq [[i r] :pairs window]
          (def selected (= (+ top i) sel))
          (def target [:suggestion (+ top i)])
          (def gap (+ 2 (- widest (label-width r))))
          (def h (get hotkeys i))
          (layout/row {}
            (bar/node {:left [(seg :text (string (lay/spaces (max 0 (- indent 2))) (if (and (nil? surface) selected) "> " "  ")) :tone :user-block :target target)
                              (seg :text (r :text) :tone :syntax-command :target target)
                              ;(if (pos? (length (r :alias))) [(seg :text (string " (" (r :alias) ")") :tone :muted :target target)] [])
                              (seg :text (lay/spaces gap) :tone :user-block :target target)
                              (seg :text (r :detail) :tone (if selected :user-block :muted) :target target)]})
            ;(if h [(bar/node {:left [(seg :text (string (lay/spaces (- key-width (theme/text-display-width h))) h) :tone :muted)]
                               :width key-width})] []))))
      # The rows on the composer's surface, under the box; the rail's lane
      # at their right while they scroll, then a padding row.
      (layout/strings
        (layout/row {:pad [0 0 0 margin]}
          (layout/row {:ground surface :width box}
            (layout/column {:width :grow} ;body (bar/node {:left []}))
            ;(if scrolls
               [(layout/row {:width 5 :pad [0 2 0 2]}
                  (panel/rail {:visible visible :total count :offset top :thumb (seg :text "▐" :tone :muted)}))]
               [])))
        width panel :pen (lay/pen bg)))))

# ------------------------------------------------------------- the todo tray

(def todo-tray-max-rows "Item rows the todo tray shows, its +N more row among them." 5)

(defn todo-tray-window
  "The items of ITEMS the tray shows in CAP rows, as [start end hidden]:
  all when they fit, else CAP - 1 of them from the one before the item in
  progress (else before the first not done), HIDDEN the rest, for the
  +N more row."
  [items cap]
  (def n (length items))
  (if (<= n cap) [0 n 0]
    (let [k (max 1 (dec cap))
          focus (or (find-index |(= :in-progress ($ :status)) items)
                    (find-index |(not= :done ($ :status)) items) 0)
          start (max 0 (min (- n k) (dec focus)))]
      [start (+ start k) (- n k)])))

(defn- todo-item-set "The texts of ITEMS, the set a fold of the tray holds for." [items]
  (sorted (map |($ :text) items)))

(defn todo-tray-folded?
  "Whether a click on the tray's heading folded MODEL's todo list to the
  heading.  The fold is the list's: one with a different item set lets it go."
  [model]
  (def folded (model :todos-folded))
  (def items (or (get-in model [:state :todos]) []))
  (cond (nil? folded) false
        (deep= folded (todo-item-set items)) true
        (do (put model :todos-folded nil) false)))

(defn toggle-todo-tray "Fold the todo tray to its heading, or unfold it." [model]
  (put model :todos-folded (unless (todo-tray-folded? model)
                             (todo-item-set (or (get-in model [:state :todos]) []))))
  model)

(defn todo-tray-rows
  "The session's todo list docked over the composer while an item is not
  done: a Todos done/total heading, then a row an item -- ✓ done muted, ▸
  in progress in the tool tone, ○ pending -- collapsed around the item in
  progress with +N more, in at most ROOM rows (none under 2, nor under 3
  for a list of more than one).  Folded (todo-tray-folded?) the heading
  alone, `Todos 1/4 ▸', in one row.  The heading lights in the disclosure
  hover tone while the pointer rests on it (:tray-hover).  Painted rows, or
  nil while nothing is left to do."
  [model width bg room]
  (def items (or (get-in model [:state :todos]) []))
  (def done (count |(= :done ($ :status)) items))
  (def folded (todo-tray-folded? model))
  (def cap (if folded 0 (min todo-tray-max-rows (dec room))))
  # One row under the heading holds a one-item list, not a row and +N more.
  (when (and (< done (length items))
             (if folded (pos? room) (and (pos? cap) (or (<= (length items) cap) (>= cap 2)))))
    (def height (model :term-height))
    (def [start end hidden] (if folded [0 0 0] (todo-tray-window items cap)))
    (def lead (max 0 (- (+ (m/composer-left-margin height) (m/composer-text-indent height)) 2)))
    (defn item-bar [it]
      (def [glyph glyph-tone text-tone]
        (case (it :status) :done ["✓ " :muted :muted] :in-progress ["▸ " :tool :tool] ["○ " :muted :foreground]))
      (bar/node {:left [(seg :text glyph :tone glyph-tone) (seg :text (it :text) :tone text-tone)]}))
    (def body @[;(map item-bar (array/slice items start end))])
    (when (pos? hidden) (array/push body (bar/node {:left [(seg :text (string "  +" hidden " more") :tone :muted)]})))
    (layout/strings
      (panel/panel {:pad [0 (max 0 (- width (m/composer-left-margin height) (m/composer-box-width width))) 0 lead]
                    :heading (let [lit (model :tray-hover)]
                               (bar/node {:left [(seg :text "Todos" :tone (if lit :disclosure-hover :title))
                                                 (seg :text (string " " done "/" (length items)) :tone (if lit :disclosure-hover :muted))
                                                 (seg :text (if folded " ▸" " ▾") :tone (if lit :disclosure-hover :muted))]}))}
        ;body)
      width (inc (length body)) :pen (lay/pen bg))))

# ------------------------------------------------------------- the box

(defn steer-key-segs "Enter steers, the queue key queues: filled caps before their verbs." [model]
  (mapcat (fn [[action verb]]
            (if-let [chord (first (get (model :keymap) action []))]
              [(seg :text (string " " (string/ascii-lower (keys/key-chord-label chord)) " ") :tone :key-chip)
               (seg :text (string " " verb "  ") :tone :muted)]
              []))
          [[:submit "steer"] [:submit-turn-queue "queue"]]))

(defn view-key-segs
  "An empty draft's reminder of the viewport key: `ctrl+o developer view'
  in Standard, `ctrl+o standard view' in Developer; none without a chord."
  [model]
  (if-let [chord (first (get (model :keymap) :toggle-viewport []))]
    [(seg :text (string (string/ascii-lower (keys/key-chord-label chord)) " ") :tone :muted)
     (seg :text (if (= :developer (model :tool-detail)) "standard view  " "developer view  ") :tone :muted :dim true)]
    []))

(defn draft-token-spans
  "Each visible row of ED's draft, its prompt tokens (prompt-highlight.janet)
  as [START END TONE] on the row's bytes: found on the whole logical line
  and cut to the row, so a token a wrap splits colours on both rows."
  [ed]
  (seq [r :in (editor/visible-ranges ed)]
    (if-let [[line from to row] r] (hl/clip-spans (hl/prompt-spans line :command (zero? row)) from to) [])))

(defn composer-rows
  "The composer band: on 12+ rows the box (a pad row, the text rows, a pad
  row naming the keys while steering, the lines scrolled out of view
  counted on the pads), else one full-width row.  Returns painted rows."
  [model width height bg]
  (def ed (model :editor))
  (def value (editor/value ed))
  (def typed (pos? (length value)))
  (def steering (and typed (model :turn-in-flight)))
  (def tone (cond steering :composer-steer typed :user-block :composer))
  (def surface (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone tone) :bg)))
  (def columns (if (m/shell-footer? height) (m/composer-text-width width) (max 1 (- width 2))))
  (def status-info (composer-status-lines model columns))
  (def [status-lines under status] (or status-info [nil nil nil]))
  (def hint-tone (if (and status (status :error-p)) :danger :muted))
  (def ta-lines (editor/visible-lines ed))
  (def ta-lines (if (and status (not under)) status-lines ta-lines))
  (def under-lines (if under (array/slice status-lines 0 (min (length status-lines)
                                                              (max 1 (- (m/composer-max-rows height) (max 1 (editor/height ed))))))
                     @[]))
  (def ghost (composer-ghost-remainder model))
  (def indent (m/composer-text-indent height))
  (defn run [line &opt run-tone] (seg :text (string (lay/spaces indent) line) :tone (or run-tone tone)))
  # A lane token paints recognised or unresolved (composer-lanes.janet).
  (def lane-spans (if (and (not status) (not (model :dialog))) (lanes/visible-lane-spans model ta-lines) []))
  # A lane's own span wins where it meets a prompt token.
  (def token-spans (if (and status (not under)) [] (draft-token-spans ed)))
  (defn text-run [i line]
    (def spans (hl/merge-spans (get lane-spans i []) (get token-spans i [])))
    (if (empty? spans) [(run line)]
      [(seg :text (lay/spaces indent) :tone tone)
       ;(lanes/lane-span-segs line spans (fn [t tn] (seg :text t :tone (or tn tone))))]))
  (def rows @[])
  (if (m/shell-footer? height)
    (let [keys (cond (model :select) (map |(seg :text ($ :text) :tone ($ :tone)) (select/select-key-segs (model :select)))
                     steering (steer-key-segs model)
                     (and (not typed) (not (model :dialog))) (let [k (view-key-segs model)] (unless (empty? k) k)))
          visible-count (min (length ta-lines) (- (m/composer-visible-rows model) (length under-lines)))
          [above below] (editor/hidden-lines ed)
          pad (fn [n where] (if (pos? n) [(run (string "+" n " line" (if (= n 1) "" "s") " " where) :muted)] []))]
      (array/push rows (pad above "above"))
      (for i 0 (max 1 visible-count)
        (def line (get ta-lines i ""))
        (array/push rows
                    (cond (and status (not under)) [(run line hint-tone)]
                          (and ghost (= i (dec visible-count))) [;(text-run i line) (seg :text ghost :tone :muted :dim true)]
                          (text-run i line))))
      (each l under-lines (array/push rows [(run l hint-tone)]))
      (array/push rows (pad below "below"))
      # The prompt's mark: a `>' two columns before the first text row.
      (def first-text 1)
      (when-let [segs (get rows first-text)
                 s (first segs)]
        (when (and (>= indent 2) (string/has-prefix? (lay/spaces indent) (s :text)))
          (put rows first-text
               [(seg :text (string (lay/spaces (- indent 2)) "> ") :tone (if steering :tool :muted))
                (merge s {:text (string/slice (s :text) indent)})
                ;(array/slice segs 1)])))
      # The box on its surface, the steer rail left of it; the last row
      # names the keys at its right while they fit.
      (def last-row (dec (length rows)))
      (def side (if steering (lay/seg-render (seg :text "▐" :tone :tool) bg) (lay/blank-frame-row 1 bg)))
      (layout/strings
        (layout/row {}
          (layout/row {:width 2 :pad [0 0 0 1]} (layout/block (array/new-filled (length rows) side) :width 1))
          (panel/panel {:ground surface :width (m/composer-box-width width)}
            ;(seq [[i segs] :pairs rows]
               (if (and keys (= i last-row))
                 (layout/row {}
                   (bar/node {:left segs :min-width (+ 2 (lay/segs-display-width segs))})
                   (bar/node {:left keys :width (lay/segs-display-width keys) :priority 0
                              :pen (lay/pen surface :lines true)}))
                 (bar/node {:left segs})))))
        width (length rows) :pen (lay/pen bg)))
    (layout/strings (panel/panel {:ground surface}
                      (bar/node {:left (if (and status (not under)) [(run (first ta-lines) hint-tone)] (text-run 0 (first ta-lines)))}))
                    width 1 :pen (lay/pen bg))))
