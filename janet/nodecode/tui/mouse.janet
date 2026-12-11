# mouse.janet -- the pointer: wheel scrolling, the scroll rail, clicks that
# open and close cards, links, the drag selection and its copy.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/mouse.lisp's core: three rows a wheel notch over the
# transcript; a press on the rail grabs the thumb and a drag moves it; a
# click on a tool card, a run or a folded thought opens it (one at a time,
# the accordion) and on an open one closes it; a click on a link opens it;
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
# Narrowed, said here: the composer's own pointer marks (a press placing
# the caret, a drag marking the draft) are not ported.

(import ../term/message :as msg)
(import ../term/screen)
(import ../util)
(import ./theme)
(import ./model :as m)
(import ./frame)
(import ./toast)
(import ./transcript/layout :as lay)
(import ./select)
(import ./paint)
(import ./timestamps)

(def wheel-rows "Transcript rows one wheel notch moves." 3)
(def band-top "The frame row (0-based) the transcript band starts on." 3)

(defn plain-frame-row "ROW with its escape sequences removed." [row]
  (def out @"")
  (var i 0)
  (def n (length row))
  (while (< i n)
    (def b (in row i))
    (if (= b 27)
      (let [nb (get row (inc i))]
        (cond
          (= nb (chr "["))
          (do (+= i 2) (while (and (< i n) (not (<= 64 (in row i) 126))) (++ i)) (++ i))
          (= nb (chr "]"))
          (do (+= i 2)
            (while (and (< i n) (not= 7 (in row i)) (not (and (= 27 (in row i)) (= (chr "\\") (get row (inc i))))))
              (++ i))
            (if (and (< i n) (= 7 (in row i))) (++ i) (+= i 2)))
          (+= i 2)))
      (do (buffer/push-byte out b) (++ i))))
  (string out))

(defn band-line-at
  "The band content index under frame cell Y (1-based mouse row), or nil."
  [model y]
  (def row (- (dec y) band-top))
  (def w (model :band))
  (when (and (>= row 0) (< row (w :height)))
    (m/band-window-row-index w row true)))

(defn mark-at?
  "Whether frame row Y (1-based) is one of the home screen's mark rows."
  [model y]
  (def first-row (model :home-mark-row))
  (truthy? (and (model :home) first-row
                (<= first-row (- y 1 select/band-top) (+ first-row (length paint/home-mark) -1)))))

(defn item-at "The transcript item (row or run) owning frame row Y, or nil." [model y]
  (when-let [i (band-line-at model y)]
    (def entry (m/band-window-row (model :band) i))
    (def ref (and entry (entry 2)))
    (when (dictionary? ref) ref)))

(defn link-at "The link target under frame cell X, Y, or nil." [model x y]
  (when-let [i (band-line-at model y)]
    (def [_ plain] (m/band-window-row (model :band) i))
    (def col (- (dec x) 2))
    (when (>= col 0)
      (def byte (length (theme/take-display-prefix plain col)))
      (when-let [hit (find (fn [[s e]] (and (<= s byte) (< byte e))) (get lay/plain-row-links plain []))]
        (hit 2)))))

(defn expand-key "The accordion key a click on ITEM toggles, or nil." [item]
  (cond (item :group) (item :key)
        (= :tool-call (item :kind)) (lay/tool-row-expand-key item)
        (= :reasoning (item :kind)) [:thought item]
        (lay/row-notice-summary item) [:notice item]))

(defn rail-at? "Whether frame cell X, Y is on the band's scroll rail." [model x y]
  (and (= x (model :term-width)) (band-line-at model y) true))

(defn- scroll-to-rail [model y]
  (def w (model :band))
  (def track (w :height))
  (def max-off (m/band-window-max-offset w))
  (when (pos? max-off)
    (def row (max 0 (min (dec track) (- (dec y) band-top))))
    (m/set-band-window-offset w (math/round (/ (* row max-off) (max 1 (dec track)))))
    (put model :follow-bottom (m/band-window-at-bottom? w))))

(defn open-target
  "Open TARGET, a web URL or file URI, with the desktop's opener."
  [target]
  (fn []
    (def opener (if (= :macos (os/which)) "open" "xdg-open"))
    (when (and (bytes? target) (util/which opener))
      (try (os/spawn [opener target] :p {:out (file/open "/dev/null" :w) :err (file/open "/dev/null" :w)})
        ([_] nil)))
    nil))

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

(defn selection-overlay
  "The frame overlay washing the marked cells -- the transcript's mark held
  on its points, or a frame mark dragged elsewhere -- or nil."
  [model]
  (def cells (or (select/mark-cells model)
                 (when-let [[anchor point] (and (model :selection-dragged) (model :selection))]
                   (def [[x1 y1] [x2 y2]] (ordered anchor point))
                   (seq [y :range [y1 (inc y2)]] [y (if (= y y1) x1 0) (if (= y y2) x2 (dec (model :term-width)))]))))
  (when (and cells (not (empty? cells))) (select/wash-cells cells)))

# --------------------------------------------------------------- handlers

(defn handle
  "One pointer message: [model cmd quiet]."
  [model mm]
  (def x (mm :x))
  (def y (mm :y))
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
        (rail-at? model x y)
        (do (put model :scrollbar-drag true) (scroll-to-rail model y) [model nil false])
        # A click on the home screen's mark plays its glint again.
        (mark-at? model y)
        (do (paint/play-mark-glow model :shine) (frame/render-state model) [model nil false])
        (let [pos (select/transcript-position model x y)
              last-press (model :last-press)
              now (select/now-ms)
              double (and pos last-press (= [x y] (last-press 0)) (< (- now (last-press 1)) select/double-click-ms))]
          (put model :last-press [[x y] now])
          (put model :select nil)
          (put model :pressed-link (link-at model x y))
          (put model :pressed-row (item-at model y))
          (put model :selection nil) (put model :selection-dragged false)
          (if pos
            # A press on the transcript's words anchors a mark on its points; a
            # second press on the cell within 400 ms marks the word.
            (let [text (select/line-text model (pos 0))
                  armed (or (model :pressed-link) (and (model :pressed-row) (expand-key (model :pressed-row))))
              word (and double (not armed) (select/word-span-at text (select/plain-column-index text (pos 1))))]
              (if word
                (do (put model :mark @{:anchor [(pos 0) (theme/text-display-width (string/slice text 0 (word 0)))]
                                       :point [(pos 0) (dec (theme/text-display-width (string/slice text 0 (word 1))))]})
                  (put model :mark-dragging true)
                  (put model :pressed-row nil) (put model :pressed-link nil))
                (do (put model :mark @{:anchor pos :point pos :pending true})
                  (put model :mark-dragging false))))
            (do (put model :mark nil)
              (put model :selection [[(dec x) (dec y)] [(dec x) (dec y)]])))
          [model nil false])))
    :motion
    (cond
      (and (model :scrollbar-drag) (= :left (mm :button)))
      (do (scroll-to-rail model y) [model nil false])
      (and (model :mark) (= :left (mm :button)))
      (do (select/extend-mark-to model x y)
        (put (model :mark) :pending nil)
        (put model :mark-dragging true)
        (put model :pressed-row nil) (put model :pressed-link nil)
        (select/note-drag-edge model x y)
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
            moved (or clock (not= rail (model :rail-hover)) (not= item (model :hover-row)) (not= target (model :hover-target)))]
        (put model :rail-hover rail)
        (put model :hover-row (and item (expand-key item) item))
        (put model :hover-target target)
        (when moved (frame/render-state model))
        [model nil (not moved)]))
    :release
    (cond
      (model :scrollbar-drag) (do (put model :scrollbar-drag nil) [model nil false])
      (and (model :mark) (model :mark-dragging))
      # The release copies what the drag marked; the wash stays on it.
      (let [text (select/mark-text model)]
        (put model :selection-text text)
        (put model :mark-dragging false) (put model :drag-edge nil)
        [model (and text (pos? (length text)) (frame/copy-command text)) false])
      (model :selection-dragged)
      (let [text (selection-text model)]
        (put model :selection-text text)
        (put model :selection nil) (put model :selection-dragged false)
        [model (and text (pos? (length text)) (frame/copy-command text)) false])
      (let [link (model :pressed-link)
            item (model :pressed-row)]
        (put model :selection nil)
        (put model :mark nil) (put model :mark-dragging false)
        (put model :pressed-link nil) (put model :pressed-row nil)
        (cond
          link [model (open-target link) true]
          (and item (expand-key item))
          (let [k (expand-key item)]
            (put model :expanded-tool-call (if (deep= k (model :expanded-tool-call)) nil k))
            (put model :follow-bottom false)
            (frame/render-state model)
            [model nil false])
          [model nil true])))
    [model nil true]))

(set frame/mouse-handler handle)
(set select/scroll-hook (fn [model action count] (frame/scroll-transcript model action count)))
(array/push frame/tick-hooks select/drag-scroll-step)
