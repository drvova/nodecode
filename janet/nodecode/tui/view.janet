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
(import ./theme)
(import ./frame)
(import ./mouse)
(import ./toast)
(import ./sheet)
(import ./timestamps)
(import ./images)
(import ./animate)

(defn shell-window-title "The terminal window's title." [model]
  (def title (or (model :session-title) ""))
  (if (pos? (length title)) (string "nodecode · " title) "nodecode"))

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
