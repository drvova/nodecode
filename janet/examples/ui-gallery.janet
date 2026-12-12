# ui-gallery.janet -- the UI library's widgets on one screen, live.
#
#   janet examples/ui-gallery.janet               (from janet/) interactive
#   janet examples/ui-gallery.janet --dump 100x30 one frame as ANSI, no tty
#
# SPDX-License-Identifier: MIT
#
# A tour of nodecode/ui (docs/ui.md): a layout of bordered panels, a list
# with a selection that wraps and scroll marks, a search field with a
# caret that filters it, progress bars and a spinner, a table, toasts and a
# key-hint bar, all drawn on one canvas each frame and run by term/program
# in the alternate screen.  Tab moves the focus between the list, the field
# and the table; Enter raises a toast; the mouse picks rows and presses the
# hints; q (or Ctrl+C) quits.

(import /nodecode/term/message :as msg)
(import /nodecode/term/program)
(import /nodecode/ui/text)
(import /nodecode/ui/style)
(import /nodecode/ui/canvas)
(import /nodecode/ui/layout)
(import /nodecode/ui/list)
(import /nodecode/ui/field)
(import /nodecode/ui/hints)
(import /nodecode/ui/hit)
(import /nodecode/ui/toast)
(import /nodecode/ui/progress)
(import /nodecode/ui/table)

# ------------------------------------------------------------ the look

(def bg [24 26 32])
(def panel-bg [30 33 41])
(def ink
  {:base (style/vstyle :fg [220 224 232] :bg bg)
   :panel (style/vstyle :fg [220 224 232] :bg panel-bg)
   :edge (style/vstyle :fg [88 96 112] :bg panel-bg)
   :edge-focus (style/vstyle :fg [246 192 117] :bg panel-bg)
   :title (style/vstyle :fg [242 244 248] :bg panel-bg :bold true)
   :header (style/vstyle :fg [242 244 248] :bg bg :bold true)
   :muted (style/vstyle :fg [142 150 164] :bg panel-bg)
   :muted-base (style/vstyle :fg [142 150 164] :bg bg)
   :chosen (style/vstyle :fg [242 244 248] :bg [58 63 76] :bold true)
   :heading (style/vstyle :fg [145 196 238] :bg panel-bg :bold true)
   :field (style/vstyle :fg [235 238 244] :bg [61 65 74])
   :field-quiet (style/vstyle :fg [142 150 164] :bg [61 65 74])
   :cap (style/vstyle :fg [242 244 248] :bg [87 91 100])
   :bar (style/vstyle :fg [130 214 176] :bg [45 49 58])
   :bar-warm (style/vstyle :fg [246 192 117] :bg [45 49 58])
   :rule (style/vstyle :fg [58 63 76] :bg panel-bg)
   :toast (style/vstyle :fg [210 214 222] :bg [45 49 58])
   :toast-edge (style/vstyle :fg [130 214 176] :bg [45 49 58])
   :spin (style/vstyle :fg [130 214 176] :bg bg)})

(def files
  [@{:heading true :label "src"}
   @{:label "main.janet" :size "12 KB" :kind "entry"}
   @{:label "layout.janet" :size "9 KB" :kind "module"}
   @{:label "canvas.janet" :size "7 KB" :kind "module"}
   @{:label "日本語.txt" :size "1 KB" :kind "text"}
   @{:label "notes 🙂.md" :size "3 KB" :kind "markdown"}
   @{:heading true :label "test"}
   @{:label "test-ui.janet" :size "18 KB" :kind "test"}
   @{:label "test-term.janet" :size "11 KB" :kind "test"}
   @{:label "harness.janet" :size "4 KB" :kind "test"}
   @{:heading true :label "docs"}
   @{:label "ui.md" :size "6 KB" :kind "markdown"}
   @{:label "PORTING.md" :size "40 KB" :kind "markdown"}
   @{:label "README.md" :size "8 KB" :kind "markdown"}])

(def columns [{:title "Module" :width :fit} {:title "What it does" :width :grow} {:title "In the TUI" :width :fit}])
(def table-rows
  [["ui/text" "measure, cut, pad, wrap" "theme, layout"]
   ["ui/style" "colours, styles, SGR" "theme, select"]
   ["ui/canvas" "cells, borders, washes" "sheet, select"]
   ["ui/layout" "rows, columns, stacks" "-"]
   ["ui/list" "selection, window, query" "dialog, sheet"]
   ["ui/field" "one-line input" "dialog, sheet"]
   ["ui/hints" "key-hint bar" "dialog, sheet"]
   ["ui/hit" "pointer regions" "dialog, sheet"]
   ["ui/toast" "notices in a corner" "toast"]
   ["ui/progress" "bars, spinners" "theme"]
   ["ui/table" "columns of cells" "-"]])

(def key-hints [["tab" "focus"] ["↑↓" "move"] ["enter" "toast"] ["type" "filter"] ["q" "quit"]])

# ------------------------------------------------------------ the model

(defn new-model [w h]
  (def t0 (os/clock :monotonic))
  @{:width w :height h :focus :list :sel 1 :offset 0 :query (field/make) :table-sel 0
    :toasts @[] :hits @[] :started t0 :now t0 :caret nil})

(defn visible [model]
  (def q ((model :query) :text))
  (if (empty? q) files (list/rank files q |(unless ($ :heading) [($ :label) ($ :kind)]))))

(defn say [model text]
  (toast/raise (model :toasts) @{:text text :born (os/clock :monotonic)} 3))

(defn move [model delta]
  (case (model :focus)
    :table (put model :table-sel (list/wrap-selection (model :table-sel) (length table-rows) delta))
    (let [v (visible model)]
      (put model :sel (list/past-headings v (list/wrap-selection (model :sel) (length v) delta) (if (neg? delta) -1 1))))))

(defn choose [model]
  (case (model :focus)
    :table (say model (string "Table row: " ((table-rows (model :table-sel)) 0)))
    (when-let [item (list/selected-of (visible model) (model :sel))]
      (unless (item :heading) (say model (string "Opened " (item :label) " (" (item :size) ")"))))))

# ------------------------------------------------------------ the frame

(defn panel [model id title props & children]
  (layout/column (merge @{:border :rounded :title title :fill (ink :panel) :pad [0 1] :id id
                          :ink (ink (if (= id (model :focus)) :edge-focus :edge)) :title-ink (ink :title)}
                        props)
                 ;children))

(defn list-leaf [model]
  (layout/leaf
    @{:height :grow
      :paint (fn [c [x y w h] _]
               (def v (visible model))
               (def sel (min (model :sel) (dec (length v))))
               (if (empty? v)
                 (canvas/write c x y "No match" (ink :muted))
                 (put model :offset
                      (list/paint c x y w h (length v) sel (model :offset)
                                  (fn [i r chosen]
                                    (def item (v i))
                                    (if (item :heading)
                                      (canvas/write c x r (string/ascii-upper (item :label)) (ink :heading) (+ x w))
                                      (do
                                        (def tone (if chosen (ink :chosen) (ink :panel)))
                                        (canvas/fill c x r w 1 tone)
                                        (canvas/write c (inc x) r (text/clip (item :label) (- w 9)) tone (+ x w))
                                        (canvas/write c (- (+ x w) 7) r (text/pad (item :size) 6 :right)
                                                      (if chosen tone (ink :muted)) (+ x w -1)))))
                                  :marks-ink (ink :muted) :hits (model :hits)
                                  :on-click (fn [i] (put model :focus :list) (put model :sel i))))))}))

(defn field-leaf [model]
  (layout/leaf
    @{:height 1
      :paint (fn [c [x y w h] _]
               (def caret (field/paint c x y w (model :query) (ink :field)
                                       :placeholder "Type to filter the list" :placeholder-ink (ink :field-quiet)))
               (hit/add (model :hits) y x (+ x w) (fn [& _] (put model :focus :field)))
               (put model :caret (and (= :field (model :focus)) caret)))}))

(defn progress-leaf [model]
  (layout/leaf
    @{:height 3
      :paint (fn [c [x y w h] _]
               (def t (- (model :now) (model :started)))
               (each [i [name speed inkk]] (pairs [["build" 0.11 :bar] ["tests" 0.07 :bar-warm] ["sync" 0.23 :bar]])
                 (def f (% (* t speed) 1))
                 (canvas/write c x (+ y i) name (ink :muted))
                 (progress/paint c (+ x 7) (+ y i) (- w 7) f :ink (ink inkk)
                                 :note (string/format "%3d%%" (math/floor (* 100 f))) :note-ink (ink :panel))))}))

(defn table-leaf [model]
  (layout/leaf
    @{:height :grow
      :paint (fn [c [x y w h] _]
               (def [first count] (table/paint c x y w h columns table-rows
                                               :header-ink (ink :title) :ink (ink :panel) :rule-ink (ink :rule)
                                               :selected (model :table-sel) :selected-ink (ink :chosen)
                                               :offset (max 0 (- (model :table-sel) (- h 3)))))
               (for k 0 count
                 (def r (+ first k))
                 (hit/add (model :hits) (+ y 2 k) x (+ x w) (fn [& _] (put model :focus :table) (put model :table-sel r)))))}))

(defn header-leaf [model]
  (layout/leaf
    @{:height 1
      :paint (fn [c [x y w h] _]
               (canvas/write c (inc x) y "UI gallery" (ink :header))
               (canvas/write c (+ x 12) y "· nodecode/ui widgets on one canvas" (ink :muted-base))
               (def spin (progress/spinner (progress/spinners :dots) (* 1000 (- (model :now) (model :started))) 80))
               (canvas/write c (- (+ x w) 10) y (string spin " live") (ink :spin)))}))

(defn hints-leaf [model]
  (layout/leaf
    @{:height 1
      :paint (fn [c [x y w h] _]
               (def said (get-in model [:toasts 0 :text]))
               (hints/paint c y (inc x) (+ x w -1) key-hints
                            :cap-ink (ink :cap) :word-ink (ink :muted-base)
                            :flash (and said [(text/clip said 30) (ink :spin)])
                            :on-key (fn [key start end]
                                      (hit/add (model :hits) y start end
                                               (fn [& _] (case key
                                                           "q" (put model :quit true)
                                                           "tab" (put model :focus ({:list :field :field :table :table :list} (model :focus)))
                                                           "enter" (choose model)
                                                           "↑↓" (move model 1)
                                                           nil))))))}))

(defn frame
  "MODEL's frame as a canvas, its hit regions recorded."
  [model]
  (def w (model :width))
  (def h (model :height))
  (put model :hits @[])
  (def tree
    (layout/column @{:fill (ink :base)}
      (header-leaf model)
      (layout/row @{:height :grow :gap 1 :pad [0 1]}
        (panel model :list "Files" {:width (max 24 (min 40 (div w 3)))} (list-leaf model))
        (layout/column @{:width :grow}
          (panel model :field "Search" {} (field-leaf model))
          (panel model :progress "Progress" {} (progress-leaf model))
          (panel model :table "Table" {:height :grow} (table-leaf model))))
      (hints-leaf model)))
  (def c (layout/render tree w h))
  # Toasts over the rest, top right.
  (each [t tx ty rows] (toast/stack (model :toasts) w (- h 2) (fn [t] [;(toast/lines (t :text) 28 3) "" ""])
                                    :top (max 2 (- h 12)) :item-width 32 :margin 2)
    (toast/paint c tx ty 32 t :ink (ink :toast) :edge-ink (ink :toast-edge) :most 3))
  c)

(defn view [model]
  (def c (frame model))
  (msg/make-view (canvas/rows c :profile (model :profile)) :alt-screen true :mouse-mode :cell-motion
                 :cursor (model :caret)))

# ------------------------------------------------------------ the loop

(defn tick-cmd [] (fn [] (ev/sleep 0.08) @{:type :gallery-tick}))

(defn on-key [model k]
  (def code (k :code))
  (def ctrl (msg/mod-contains (k :mod) msg/mod-ctrl))
  (def alt (msg/mod-contains (k :mod) msg/mod-alt))
  (def shift (msg/mod-contains (k :mod) msg/mod-shift))
  (cond
    (and ctrl (= code "c")) (put model :quit true)
    (= code :tab) (put model :focus ((if shift {:list :table :field :list :table :field}
                                       {:list :field :field :table :table :list}) (model :focus)))
    (= code :up) (move model -1)
    (= code :down) (move model 1)
    (= code :enter) (choose model)
    (= :field (model :focus))
    (cond (= code :escape) (put model :focus :list)
          (field/key (model :query) code :ctrl ctrl :alt alt :max 64)
          (do (put model :sel (list/past-headings (visible model) 0 1)) (put model :offset 0)))
    (= code "q") (put model :quit true)
    (and (string? code) (not ctrl) (not alt) (not= code " "))
    (do (put model :focus :field) (field/insert (model :query) code)
      (put model :sel (list/past-headings (visible model) 0 1)) (put model :offset 0))))

(defn update [model m]
  (case (m :type)
    :window-size (do (put model :width (m :width)) (put model :height (m :height)) [model nil])
    :gallery-tick (do (put model :now (os/clock :monotonic))
                    (put model :toasts ((toast/expire (model :toasts) (model :now) 4000) 0))
                    [model (tick-cmd)])
    :key (do (on-key model m) [model (when (model :quit) (msg/quit-cmd))])
    :mouse (do
             (def x (dec (m :x)))
             (def y (dec (m :y)))
             (case (m :kind)
               :release (when-let [action (hit/at (model :hits) x y)] (action))
               :wheel (move model (if (= :up (m :direction)) -1 1)))
             [model (when (model :quit) (msg/quit-cmd))])
    [model nil true]))

(defn- dump [size]
  (def wh (peg/match ~(* (number :d+) "x" (number :d+) -1) size))
  (unless (and wh (pos? (wh 0)) (pos? (wh 1)))
    (eprint "ui-gallery: --dump takes COLSxROWS, such as 100x30")
    (os/exit 2))
  (def model (new-model ;wh))
  (put model :profile :truecolor)
  # A frame a few seconds in, so the bars have filled some way.
  (put model :now (+ (model :started) 4.2))
  (put model :table-sel 2)
  (say model "Saved ui.md: 6 KB")
  (say model "Build finished in 2.1 s")
  (def c (frame model))
  (each r (canvas/rows c :profile :truecolor) (prin r "\n"))
  (flush))

(defn main [_ & args]
  (if (= "--dump" (get args 0))
    (dump (or (get args 1) ""))
    (do
      (def model (new-model 80 24))
      (put model :profile (style/color-profile))
      (say model "Welcome: Tab moves the focus, q quits")
      (def prog (program/make-program model :init (fn [_] (tick-cmd)) :update update :view view))
      (program/run prog))))
