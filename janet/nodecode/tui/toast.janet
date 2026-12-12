# toast.janet -- the toasts: notices raised over the frame's top right.
#
# SPDX-License-Identifier: MIT
#
# Port of the toast half of src/tui/view.lisp: news stands 5 seconds, three
# are kept, each 44 columns and 4 text lines, a failure stays until clicked.
# Narrowed: the strip that counts a toast's time down is not drawn.
#
# `tui.notification_popups' (default false) shows them: off, the toasts are
# kept and expire as ever but none is placed or painted, so the notices
# stand on /cells alone (upstream's notification-popups-p).

(import ../config)
(import ./theme)
(import ./transcript/layout :as lay)

(def toast-news-ms "How long news stands." 5000)
(def toasts-kept "Toasts on screen at once." 3)
(def toast-width "A toast's columns." 44)
(def toast-text-lines "Text lines a toast shows." 4)

(defn toast
  "Raise a toast saying TEXT; ERROR-P keeps it until clicked; KEY toasts
  once for the same words."
  [model text &named error-p key]
  (def seen (or (model :toasts-seen) (let [v @{}] (put model :toasts-seen v) v)))
  (unless (and key (= (seen key) text))
    (when key (put seen key text))
    (array/insert (model :toasts) 0 @{:text text :error-p error-p :born (os/clock :monotonic)})
    (while (> (length (model :toasts)) toasts-kept) (array/pop (model :toasts)))))

(defn expire-toasts "Drop news past its time; true when any went." [model]
  (def now (os/clock :monotonic))
  (def before (length (model :toasts)))
  (def kept (filter |(or ($ :error-p) (< (* 1000 (- now ($ :born))) toast-news-ms)) (model :toasts)))
  (put model :toasts (array ;kept))
  (not= before (length kept)))

(defn toast-rows "A toast's painted rows, TOAST-WIDTH wide." [t]
  (def tone (if (t :error-p) :toast-danger :toast))
  (def bg ((theme/style-for-tone :toast) :bg))
  (def lines (theme/cap-lines (mapcat |(theme/wrapped-lines $ (- toast-width 4)) (string/split "\n" (t :text))) toast-text-lines (- toast-width 4)))
  [(lay/blank-frame-row toast-width bg)
   ;(map |(lay/render-row [(lay/seg :text "  ")] [(lay/seg :text $ :tone tone)] bg toast-width) lines)
   (lay/blank-frame-row toast-width bg)])

(defn notification-popups?
  "Whether this shell shows notification popups (`tui.notification_popups');
  off by default, the notices remaining on /cells."
  []
  (= true (config/get-in ["tui" "notification_popups"])))

(defn place-toasts
  "Where the toasts stand: [[toast x y rows] ...], top right under the
  header, stacked down, none past FLOOR; none while notification popups
  are off."
  [model width floor]
  (var y 3)
  (def out @[])
  (when (and (not (empty? (model :toasts))) (not (notification-popups?)))
    (put model :toast-layout out)
    (break out))
  (each t (model :toasts)
    (def rows (toast-rows t))
    (when (and (>= width (+ toast-width 4)) (<= (+ y (length rows)) floor))
      (array/push out [t (- width toast-width 3) y rows])
      (+= y (inc (length rows)))))
  (put model :toast-layout out)
  out)

(defn toast-at "The toast under frame cell X, Y (1-based), or nil." [model x y]
  (when-let [hit (find (fn [[_ tx ty rows]] (and (<= tx (dec x) (+ tx toast-width -1)) (<= ty (dec y) (+ ty (length rows) -1))))
                       (or (model :toast-layout) []))]
    (hit 0)))

