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
(import ../ui/toast :as ui-toast)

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
    (ui-toast/raise (model :toasts) @{:text text :error-p error-p :born (os/clock :monotonic)} toasts-kept)))

(defn expire-toasts "Drop news past its time; true when any went." [model]
  (def [kept went] (ui-toast/expire (model :toasts) (os/clock :monotonic) toast-news-ms |($ :error-p)))
  (put model :toasts kept)
  went)

(defn toast-rows "A toast's painted rows, TOAST-WIDTH wide." [t]
  (def tone (if (t :error-p) :toast-danger :toast))
  (def bg ((theme/style-for-tone :toast) :bg))
  (def lines (ui-toast/lines (t :text) (- toast-width 4) toast-text-lines))
  [(lay/blank-frame-row toast-width bg)
   ;(map |(lay/render-row [(lay/seg :text "  ")] [(lay/seg :text $ :tone tone)] bg toast-width) lines)
   (lay/blank-frame-row toast-width bg)])

(defn notification-popups?
  "Whether this shell shows notification popups (`tui.notification_popups');
  off by default, the notices remaining on /cells."
  []
  (= true (try (config/get-in ["tui" "notification_popups"]) ([_] nil))))

(defn place-toasts
  "Where the toasts stand: [[toast x y rows] ...], top right under the
  header, stacked down, none past FLOOR; none while notification popups
  are off."
  [model width floor]
  (def out (if (and (not (empty? (model :toasts))) (not (notification-popups?)))
             @[]
             (ui-toast/stack (model :toasts) width floor toast-rows :top 3 :item-width toast-width :margin 3)))
  (put model :toast-layout out)
  out)

(defn toast-at "The toast under frame cell X, Y (1-based), or nil." [model x y]
  (ui-toast/at (or (model :toast-layout) []) (dec x) (dec y) toast-width))

