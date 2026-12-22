# view.janet -- the view: the composed frame as a view-state, with the
# overlays laid over it (toasts, the selection wash) and the window title.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/view.lisp's shell-view and the window title; the toasts
# are tui/toast.janet's.
#
# An open sheet (tui/sheet.janet) is painted over the frame, the rest of it
# dimmed behind.
#
# Over the frame, in order: the light (tui/animate.janet: the fades, the
# ember, the glints), a sheet, the toasts, the selection wash, a message
# clock's tooltip (tui/timestamps.janet).  The transcript's pictures are
# the view's placements (tui/images.janet).

(import ../term/message :as msg)
(import ../term/screen)
(import ../term/width)
(import ./theme)
(import ./frame)
(import ./mouse)
(import ./toast)
(import ./sheet)
(import ./timestamps)
(import ./images)
(import ./animate)
(import ./paint)

# The window title carries the session's state, so a background tab reads
# it at a glance: `TITLE · nodecode' idle, the live bar's mark in front
# while a turn runs, `!' when an organism question waits on the user.  It
# is recomposed every frame and written only when its text moves
# (term/terminal's transitions), so it ticks with the live bar's repaints
# and never while idle.

(def- title-controls
  "C0, DEL and C1 (UTF-8 encoded): what a title must never carry."
  (peg/compile ~(+ (range "\0\x1f") "\x7f" (* "\xc2" (range "\x80\x9f")))))

(defn sanitize-title
  "TEXT as a row paints it, for the terminal to draw: its control characters
  dropped, so a session title can never carry an escape sequence of its own,
  and what takes no column (a right-to-left mark would show it reversed)."
  [text]
  (string/join (filter |(pos? (first (width/glyph-at $ 0)))
                       (width/glyphs (peg/replace-all title-controls "" (or text ""))))))

(defn title-state
  "What the title says of MODEL: :waiting while an organism question is
  open (it outranks a running turn), [:working GLYPH] while a turn runs,
  GLYPH the live bar's mark, else :idle."
  [model]
  (cond (pos? (length (or (model :questions) []))) :waiting
        (model :turn-in-flight) [:working (paint/live-mark model)]
        :idle))

(defn compose-window-title
  "The title text: SESSION (sanitized; blank names just `nodecode') behind
  STATE's lead."
  [session state]
  (def session (sanitize-title session))
  (def base (if (empty? (string/trim session)) "nodecode" (string session " · nodecode")))
  (match state
    :waiting (string "! " base)
    [:working glyph] (string glyph " " base)
    _ base))

(defn shell-window-title "The terminal window's title." [model]
  (compose-window-title (model :session-title) (title-state model)))

(defn view
  "MODEL's view-state: the frame, the parked cursor, the alt screen with
  all-motion mouse and the kitty keyboard, the title, the overlays."
  [model]
  (def rows (frame/compose-frame model))
  (def placed (toast/place-toasts model (model :term-width) (- (model :term-height) 6)))
  (def wash (mouse/selection-overlay model))
  (def lifted (sheet/sheet-overlay model))
  (def clock (timestamps/message-timestamp-overlay model))
  (def light (animate/animation-overlay model))
  (msg/make-view rows
                 :alt-screen true :mouse-mode :all-motion :keyboard-enhancements true
                 :cursor (model :parked-cursor) :title (shell-window-title model)
                 :images (or (images/image-placements model) @[])
                 :overlay (when (or light wash lifted clock (not (empty? placed)))
                            (fn [buf]
                              (when light (light buf))
                              (when lifted (lifted buf))
                              (each [_ x y trows] placed (screen/paint-rows buf trows :x x :y y :width toast/toast-width))
                              (when wash (wash buf))
                              (when clock (clock buf))))))
