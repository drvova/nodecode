# mouse.janet -- the pointer: wheel scrolling, the scroll rail, clicks that
# open and close cards, links, the drag selection and its copy.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/mouse.lisp's core: three rows a wheel notch over the
# transcript; a press on the rail grabs the thumb and a drag moves it; a
# click on a tool card or a run opens it (one at a time, the accordion) and
# on an open one closes it; a click on a fold -- a thought, a failed
# turn's notice, a failed call's error -- flips it (each on its own,
# ./transcript/layout); a click on a link opens it;
# a drag marks frame cells, washed in reverse video, and the release copies
# what is marked (both ends inclusive, rows joined by newlines, trailing
# blanks dropped); hovering lights the row under the pointer.
#
# A press on the transcript's words marks transcript points (./select): the
# mark holds its words while the window scrolls, a second press on the
# same cell within 400 ms marks the word, and a drag held past the band's
# edge scrolls it (every 50 ms, a row per row past, up to three, on the
# tick while the pointer holds still).  The wash blends the theme's
# :selection ground over each cell.  Elsewhere -- the header, the composer,
# a panel -- a drag marks frame cells as before.  Hovering a message's
# clock shows its tooltip (./timestamps).
#
# The draft marks under the pointer as the transcript's words do: a press
# on its text puts the caret there, a drag marks from the press to the
# pointer (both ends inclusive), a double click marks the word, and the
# release copies what is marked.  The mark is the editor's own, so the
# Shift keys go on from it and typing replaces it; it washes as a drag's
# does, and so does a mark the keys made.
#
# The footer's links answer a click: the model runs /models, the effort
# /think, the sessions action /sessions and the nodecode.ai badge /account;
# the badge lights under the pointer.

(import ../term/message :as msg)
(import ../term/screen)
(import ../sys)
(import ./theme)
(import ./model :as m)
(import ./frame)
(import ./composer)
(import ../ui/hit)
(import ./toast)
(import ./transcript/layout :as lay)
(import ./select)
(import ./paint)
(import ./timestamps)
(import ./editor)
(import ./dialog)

(def wheel-rows "Transcript rows one wheel notch moves." 3)

(def plain-frame-row "ROW with its escape sequences removed (layout.janet's)." lay/plain-frame-row)

(defn band-line-at
  "The band content index under frame cell Y (1-based mouse row), or nil."
  [model y]
  (def row (- (dec y) (m/band-top model)))
  (def w (model :band))
  (when (and (>= row 0) (< row (w :height)))
    (m/band-window-row-index w row true)))

(defn- home-row-at
  "The landing screen's row (as paint laid it out) under frame row Y
  (1-based), or nil.  A panel docked over the landing scrolls its band, so
  the drawn rows are the band window's, not the layout's."
  [model y]
  (when (model :home)
    (def row (- (dec y) (m/band-top model)))
    (def w (model :band))
    (when (and (>= row 0) (< row (w :height)))
      (m/band-window-row-index w row))))

(defn mark-at?
  "Whether frame row Y (1-based) is one of the home screen's mark rows."
  [model y]
  (def first-row (model :home-mark-row))
  (def row (home-row-at model y))
  (truthy? (and first-row row (<= first-row row (+ first-row (length paint/home-mark) -1)))))

(defn home-link-at
  "The landing screen's link on frame row Y (1-based) -- a fact row's
  command, or the one the tip names -- as [:command NAME], or nil."
  [model y]
  (when-let [row (home-row-at model y)
             hit (find |(= ($ 0) row) (or (model :home-links) []))]
    [:command (hit 1)]))

(defn item-at "The transcript item (row or run) owning frame row Y, or nil." [model y]
  (when-let [i (band-line-at model y)]
    (def entry (m/band-window-row (model :band) i))
    (def ref (and entry (entry 2)))
    (when (dictionary? ref) ref)))

(defn link-at "The link target under frame cell X, Y, or nil." [model x y]
  (when-let [i (band-line-at model y)]
    (def [_ plain _ facts] (m/band-window-row (model :band) i))
    (def col (- (dec x) 2))
    (when (>= col 0)
      (def byte (length (theme/take-display-prefix plain col)))
      (when-let [hit (find (fn [[s e]] (and (<= s byte) (< byte e))) (get facts :links []))]
        (hit 2)))))

(defn expand-key "The accordion key a click on ITEM toggles, or nil." [item]
  (cond (item :diff-key) (item :diff-key)
        (item :group) (item :key)
        (= :tool-call (item :kind)) (lay/tool-row-expand-key item)
        (lay/row-notice-summary item) [:notice item]))

(defn clickable?
  "Whether a click on ITEM does something: opens or closes it, or flips its
  fold."
  [item]
  (truthy? (or (expand-key item) (lay/fold-block item))))

(defn rail-at? "Whether frame cell X, Y is on the band's scroll rail." [model x y]
  (and (= x (model :term-width)) (band-line-at model y) true))

(defn- scroll-to-rail [model y]
  (def w (model :band))
  (def track (w :height))
  (def max-off (m/band-window-max-offset w))
  (when (pos? max-off)
    (def row (max 0 (min (dec track) (- (dec y) (m/band-top model)))))
    # A drag is a scroll: it spends the pin as a key's scroll does.
    (put model :transcript-pin nil)
    (m/set-band-window-offset w (math/round (/ (* row max-off) (max 1 (dec track)))))
    (put model :follow-bottom (m/band-window-at-bottom? w))))

(defn open-target
  "A command opening TARGET, a web URL or file URI, with the desktop's
  opener (sys/open-target: the shell's open verb on Windows, open or
  xdg-open elsewhere)."
  [target]
  (fn [] (sys/open-target target)))

(var openable?
  "(fn [] -> truthy) whether this machine has an opener for a link or a
  file: a display to show it on (sys/open-argv), or Windows."
  (fn [] (or (= :windows (os/which)) (sys/open-argv "file:///"))))

(defn- open-link
  "A click on LINK, a web URL or file URI: [model cmd quiet].  With an
  opener it opens; with none (an ssh session) the link is copied and the
  composer says so, as a click must not pass without a word: the link
  early in the note and wrapped whole, as it is what the note is for."
  [model link]
  (if (openable?)
    [model (open-target link) true]
    (do (composer/show-status model (string "Copied (no display here to open it): " link) :wrap true)
      (frame/render-state model)
      [model (frame/copy-command link) false])))

(defn footer-link-at
  "The footer's (or the status line's, or the header's) link under frame cell X, Y
  (1-based), or nil: a
  [:command NAME] runs /NAME, a string opens."
  [model x y]
  (defn on [row links]
    (when (and row (= (dec y) row))
      (when-let [hit (find |(and (<= ($ 0) (dec x)) (< (dec x) ($ 1))) (or links []))]
        (hit 2))))
  (or (on (model :footer-y) (model :footer-links))
      (on (model :status-line-y) (model :status-line-links))
      (on (model :header-y) (model :header-links))
      (on (model :composer-links-y) (model :composer-key-links))
      (home-link-at model y)))

# ------------------------------------------------------------- selection

(defn- ordered [a b]
  (if (or (< (a 1) (b 1)) (and (= (a 1) (b 1)) (<= (a 0) (b 0)))) [a b] [b a]))

(defn selection-text
  "The text of the marked cells of the last frame: rows joined by newlines,
  each row's trailing blanks dropped."
  [model]
  (when-let [[anchor point] (model :selection)]
    (def [[x1 y1] [x2 y2]] (ordered anchor point))
    (def rows (or (model :frame-rows) @[]))
    (def out @[])
    (for y y1 (inc y2)
      (def plain (plain-frame-row (get rows y "")))
      (def from (if (= y y1) x1 0))
      (def to (if (= y y2) (inc x2) (theme/text-display-width plain)))
      (def a (length (theme/take-display-prefix plain from)))
      (def b (length (theme/take-display-prefix plain to)))
      (array/push out (string/trimr (string/slice plain a (max a b)))))
    (string/join out "\n")))

# ------------------------------------------------------- the draft's mark

(defn composer-place-at
  "The draft place [row col] under frame cell X, Y (1-based), or nil off the
  draft's rows -- unless CLAMP, which takes the nearest."
  [model x y &opt clamp]
  (when-let [[orow ocol] (model :composer-origin)]
    (def e (model :editor))
    (def row (- (dec y) orow))
    (when (or clamp
              (and (not (editor/empty-editor? e))
                   (< -1 row (min (editor/height e) (m/composer-visible-rows model)))))
      (editor/position-at e (max 0 (- (dec x) ocol)) row))))

(defn composer-press
  "A left press on the draft at X, Y puts the caret there and arms a drag
  from it; the second click of a double click marks the word there instead.
  DOUBLE says the press is one.  Whether the press was the draft's."
  [model x y double]
  (when-let [place (composer-place-at model x y)]
    (def e (model :editor))
    (if-let [[from to] (and double (editor/word-at e place))]
      (editor/select e from to)
      (do (put e :row (place 0)) (put e :col (place 1))))
    (put model :composer-drag place)
    true))

(defn composer-drag-to
  "The press on the draft held and moved to X, Y: mark from the press to
  the place under the pointer, both inclusive, the caret at the pointer's
  end.  Whether the mark moved."
  [model x y]
  (def e (model :editor))
  (def from (model :composer-drag))
  (defn past [[row col]]
    # The place after PLACE's character, its line's end the last.
    (def line ((e :lines) row))
    [row (if (< col (length line)) (+ col (max 1 ((theme/char-width-at line col) 1))) (length line))])
  (defn before? [a b] (or (< (a 0) (b 0)) (and (= (a 0) (b 0)) (< (a 1) (b 1)))))
  (def to (composer-place-at model x y true))
  (def was [(e :mark) (e :row) (e :col)])
  # A press that has not left its character is not yet a drag.
  (when (and to (or (e :mark) (not (deep= to from))))
    (if (before? to from)
      (editor/select e (past from) to)
      (editor/select e from (past to)))
    (not (deep= was [(e :mark) (e :row) (e :col)]))))

(defn composer-mark-cells
  "[[row first last] ...]: the frame cells the draft's mark washes."
  [model]
  (when-let [[orow ocol] (model :composer-origin)]
    (def shown (m/composer-visible-rows model))
    (seq [[y first last] :in (or (editor/visible-marks (model :editor)) []) :when (< y shown)]
      [(+ orow y) (+ ocol first) (+ ocol last)])))

(defn selection-overlay
  "The frame overlay washing the marked cells -- the transcript's mark held
  on its points, or a frame mark dragged elsewhere -- and the draft's mark;
  or nil."
  [model]
  (def cells @[;(or (select/mark-cells model)
                    (when-let [[anchor point] (and (model :selection-dragged) (model :selection))]
                      (def [[x1 y1] [x2 y2]] (ordered anchor point))
                      (seq [y :range [y1 (inc y2)]] [y (if (= y y1) x1 0) (if (= y y2) x2 (dec (model :term-width)))]))
                    [])
               ;(or (composer-mark-cells model) [])])
  (when (not (empty? cells)) (select/wash-cells cells)))

# --------------------------------------------------------------- handlers

(defn dropdown-index-at
  "The suggestion index of the slash or @ menu's row at frame row Y
  (1-based), or nil."
  [model y]
  (when-let [dy (model :dropdown-y)
             [top visible] (model :dropdown-window)]
    (def r (- (dec y) dy))
    (when (and (>= r 0) (< r visible)) (+ top r))))

(defn- hold-follow
  "While the button is down on the transcript, a reply still being written
  does not scroll it from under the pointer."
  [model]
  (when (model :follow-bottom)
    (put model :follow-bottom false)
    (put model :held-follow true)))

(defn- handle-pointer [model mm x y]
  (case (mm :kind)
    :wheel
    (let [delta (* wheel-rows (max 1 (or (mm :count) 1)))]
      (frame/scroll-transcript model (if (= :up (mm :direction)) :line-up :line-down) delta)
      [model nil false])
    :click
    (if (not= :left (mm :button))
      [model nil true]
      (cond
        (toast/toast-at model x y)
        (let [t (toast/toast-at model x y)]
          (put model :toasts (array ;(filter |(not= $ t) (model :toasts))))
          [model nil false])
        # The todo tray's heading folds it to that row and back.
        (= :toggle-todo-tray (hit/at (or (model :tray-hits) []) (dec x) (dec y)))
        (do (composer/toggle-todo-tray model) (frame/render-state model) [model nil false])
        # The footer's model, effort, sessions and account badge run their
        # commands.
        (footer-link-at model x y)
        (let [link (footer-link-at model x y)]
          (if (and (indexed? link) (= :command (first link)))
            (let [_ (dialog/dismiss-chain model)
                  [_ cmd] (frame/run-slash model (string "/" (link 1)))]
              (frame/render-state model)
              [model cmd false])
            (open-link model link)))
        # A cut composer status's last row (its count of more lines, or a
        # note's …) opens it whole.
        (and (= (dec y) (model :composer-more-y)) (composer/read-status-whole model))
        (do (frame/render-state model) [model nil false])
        (rail-at? model x y)
        (do (put model :scrollbar-drag true) (scroll-to-rail model y) [model nil false])
        # A click on the home screen's mark plays its glint again.
        (mark-at? model y)
        (do (paint/play-mark-glow model :shine) (frame/render-state model) [model nil false])
        (let [[_ _ left right] (select/transcript-lane model)
              # Beside the words, a row is pressed at its nearer end.
              pos (select/transcript-position model (max (inc left) (min (inc right) x)) y)
              last-press (model :last-press)
              now (select/now-ms)
              again (and last-press (= [x y] (last-press 0)) (< (- now (last-press 1)) select/double-click-ms))
              double (and pos again)]
          (put model :last-press [[x y] now])
          # Every left press lets the draft's mark go; one on the draft's
          # own text marks it anew.
          (editor/forget-mark (model :editor))
          (put model :select nil)
          (put model :pressed-link (link-at model x y))
          (put model :pressed-row (item-at model y))
          (put model :selection nil) (put model :selection-dragged false)
          (cond
            (composer-press model x y again)
            (do (put model :mark nil) (put model :pressed-link nil) (put model :pressed-row nil)
              (frame/render-state model))
            pos
            # A press on the transcript's words anchors a mark on its points; a
            # second press on the cell within 400 ms marks the word.
            (let [text (select/line-text model (pos 0))
                  armed (or (model :pressed-link) (and (model :pressed-row) (clickable? (model :pressed-row))))
              word (and double (not armed) (select/word-span-at text (select/plain-column-index text (pos 1))))]
              (hold-follow model)
              (if word
                (do (put model :mark @{:anchor [(pos 0) (theme/text-display-width (string/slice text 0 (word 0)))]
                                       :point [(pos 0) (dec (theme/text-display-width (string/slice text 0 (word 1))))]
                                       :apart (select/apart? model (pos 0))})
                  (put model :mark-dragging true)
                  (put model :pressed-row nil) (put model :pressed-link nil))
                (do (put model :mark @{:anchor pos :point pos :pending true :apart (select/apart? model (pos 0))})
                  (put model :mark-dragging false))))
            (do (put model :mark nil)
              (put model :selection @[[(dec x) (dec y)] [(dec x) (dec y)]])))
          [model nil false])))
    :motion
    (cond
      (and (model :scrollbar-drag) (= :left (mm :button)))
      (do (scroll-to-rail model y) [model nil false])
      (and (model :composer-drag) (= :left (mm :button)))
      (if (composer-drag-to model x y) (do (frame/render-state model) [model nil false]) [model nil true])
      (and (model :mark) (= :left (mm :button)))
      (do (select/extend-mark-to model x y)
        (put (model :mark) :pending nil)
        (put model :mark-dragging true)
        (put model :pressed-row nil) (put model :pressed-link nil)
        (select/note-drag-edge model x y)
        (unless (model :drag-edge) (hold-follow model))
        (select/drag-scroll-step model)
        [model nil false])
      (and (model :selection) (= :left (mm :button)))
      (do (put (model :selection) 1 [(max 0 (dec x)) (max 0 (dec y))])
        (put model :selection-dragged true)
        (put model :pressed-row nil) (put model :pressed-link nil)
        [model nil false])
      (let [rail (rail-at? model x y)
            item (and (not rail) (item-at model y))
            target (and item (link-at model x y))
            clock (timestamps/note-message-timestamp-hover model mm)
            foot (footer-link-at model x y)
            tray (= :toggle-todo-tray (hit/at (or (model :tray-hits) []) (dec x) (dec y)))
            moved (or clock (not= rail (model :rail-hover)) (not= item (model :hover-row)) (not= target (model :hover-target))
                      (not (deep= foot (model :footer-hover))) (not= tray (model :tray-hover)))]
        (put model :footer-hover foot)
        (put model :tray-hover tray)
        (put model :rail-hover rail)
        (put model :hover-row (and item (clickable? item) item))
        (put model :hover-target target)
        (when moved (frame/render-state model))
        [model nil (not moved)]))
    :release
    (cond
      (model :scrollbar-drag) (do (put model :scrollbar-drag nil) [model nil false])
      # A press on the draft let go: what it marked is copied.
      (model :composer-drag)
      (let [text (editor/selected-text (model :editor))]
        (put model :composer-drag nil)
        (when text (put model :selection-text text))
        [model (and text (pos? (length text)) (frame/copy-command text)) false])
      (and (model :mark) (model :mark-dragging))
      # The release copies what the drag marked; the wash stays on it.
      (let [text (select/mark-text model)]
        (put model :selection-text text)
        (put model :mark-dragging false) (put model :drag-edge nil)
        # Said, as the keyboard's copy is.
        (when (and text (pos? (length text))) (composer/show-status model (select/copied-text text)))
        [model (and text (pos? (length text)) (frame/copy-command text)) false])
      (model :selection-dragged)
      (let [text (selection-text model)]
        (put model :selection-text text)
        (put model :selection nil) (put model :selection-dragged false)
        (when (and text (pos? (length text))) (composer/show-status model (select/copied-text text)))
        [model (and text (pos? (length text)) (frame/copy-command text)) false])
      (let [link (model :pressed-link)
            item (model :pressed-row)]
        (put model :selection nil)
        (put model :mark nil) (put model :mark-dragging false)
        (put model :pressed-link nil) (put model :pressed-row nil)
        (cond
          link (open-link model link)
          # A click on a fold's header flips that block alone.
          (and item (lay/fold-block item))
          (do (lay/toggle-fold (model :folds) (lay/fold-block item))
            (put model :follow-bottom false)
            (frame/render-state model)
            [model nil false])
          (and item (expand-key item))
          (let [k (expand-key item)]
            (put model :expanded-tool-call (if (deep= k (model :expanded-tool-call)) nil k))
            (put model :follow-bottom false)
            (frame/render-state model)
            [model nil false])
          [model nil true])))
    [model nil true]))

(defn handle
  "One pointer message: [model cmd quiet]."
  [model mm]
  (def x (mm :x))
  (def y (mm :y))
  # The button is up, or down anew: the end is followed again.
  (when (and (model :held-follow) (not= :wheel (mm :kind)) (not (and (= :motion (mm :kind)) (= :left (mm :button)))))
    (put model :held-follow nil)
    (frame/pin-transcript-bottom model))
  (def menu-row (and (composer/composer-suggestions model) (dropdown-index-at model y)))
  (cond
    # The wheel over the menu moves its highlight, not the transcript behind.
    (and menu-row (= :wheel (mm :kind)))
    # A fast burst arrives folded, its notches in :count: one row each.
    (do (repeat (max 1 (or (mm :count) 1))
          (composer/composer-dropdown-key model (if (= :up (mm :direction)) :up :down)))
      [model nil false])
    # A click on a menu row takes it, as Tab does.
    (and menu-row (= :click (mm :kind)) (= :left (mm :button)))
    (do (put model :suggestion-selection menu-row)
      (composer/accept-suggestion model)
      [model nil false])
    (handle-pointer model mm x y)))

(set frame/mouse-handler handle)
(set select/scroll-hook (fn [model action count] (frame/scroll-transcript model action count)))
(array/push frame/tick-hooks select/drag-scroll-step)
