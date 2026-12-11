# channel-kit/dialogs.janet -- a command's dialog as a card: what a slash
# command answers a shell with beside its words, drawn in a room as text
# and controls, and the card that asks before a drafted line runs.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (operator.lisp: +card-said-rows+,
# dialog-row-press, +card-row-buttons+, first-capital, card-columns,
# dialog-card, confirm-card). A command answers a shell with a dialog
# (cells/list-dialog) beside its words, and a room takes the words alone;
# where the platform's messages carry choices, the room gets the dialog
# too, as a card: its title and what it says, its rows -- each with its
# button when few run a line, else a menu of them a page at a time --
# Refresh, and Back to the card it was opened from. A row's press says the
# line the shell's Enter runs, so a card needs no handler of its own; a
# row that runs nothing is said in the card's words.
#
# This port's dialogs carry rows that run a line (cells/run-row) or ask for
# one line of text first (cells/ask-row), with a label, a detail and a
# mark; upstream's tabs, per-row option menus, pictures and tones have no
# counterpart in them, so the card draws none. A lined row -- upstream's
# line-choice, drawn as one line with its button where the platform can --
# is said in the card's words with its button below.

(def card-said-rows "The most rows that run nothing a dialog's card says in its words." 12)
(def card-row-buttons "The most rows that run a line a dialog's card gives a button each." 6)

(defn- trimmed [x] (if (string? x) (string/trim x) ""))
(defn- words [text] (unless (empty? text) text))

(defn dialog-row-press
  "[LINE ASK]: the line a press on ROW says -- its run line, else the line
  of its ask, ASK then (the JSON the press carries), since the press asks
  for the one line of text the line runs with -- or nil for a row that runs
  nothing."
  [row]
  (def line (trimmed (row :line)))
  (cond (empty? line) nil
        (= :ask (row :kind)) [line @{"label" (or (row :label) "") "line" line
                                     "placeholder" (or (row :placeholder) (row :what) "")}]
        [line nil]))

(defn first-capital
  "WORDS with their first letter capital."
  [w]
  (if (empty? w) w (string (string/ascii-upper (string/slice w 0 1)) (string/slice w 1))))

(defn card-columns
  "TEXT, a row's detail laid out in a shell's columns, as words: its runs
  of spaces one ` · '."
  [text]
  (def parts (filter |(not (empty? $)) (string/split "  " (trimmed text))))
  (string/join (map string/trim parts) " · "))

(defn dialog-card
  "[TEXT CONTROLS]: DIALOG -- what a command answers beside its words -- as
  the card answering LINE: the PAGEth run of its pressable rows; BACK, the
  line of the card it was opened from, the way back to it, on BACK-PAGE."
  [dialog line &named page back back-page]
  (def page (or page 1))
  (def rows (or (dialog :rows) []))
  (def pressable (filter dialog-row-press rows))
  (def said (filter |(and (not (dialog-row-press $))
                          (not (and (empty? (trimmed ($ :label))) (empty? (trimmed ($ :detail))))))
                    rows))
  (def lined (and (<= (length pressable) card-row-buttons)
                  (<= (+ (length pressable) (length said)) (* 2 card-row-buttons))))
  (def [shown page pages] (if lined [pressable 1 1] (picker-page pressable page)))
  (defn label-of [row] (words (trimmed (row :label))))
  (defn detail [row] (words (card-columns (row :detail))))
  (defn mark [row] (words (trimmed (row :mark))))
  (defn row-line [row]
    (if (label-of row)
      (string "- " (if (mark row) (string (mark row) " ") "") (label-of row) (if (detail row) (string " · " (detail row)) ""))
      (string "  " (trimmed (row :detail)))))
  (defn press [row]
    (def [press-line ask] (dialog-row-press row))
    (choice (string (or (label-of row) press-line) (if ask "…" "")) press-line
            :ask ask :back line :back-page page))
  (def title (or (words (trimmed (dialog :title))) line))
  (def summary (words (trimmed (dialog :summary))))
  (def shown-lines (if lined
                     (map row-line (filter |(or (index-of $ pressable) (index-of $ said)) rows))
                     [;(map row-line (array/slice said 0 (min (length said) card-said-rows)))
                      ;(if (> (length said) card-said-rows) [(string "- +" (- (length said) card-said-rows) " more")] [])]))
  (def empty (when (empty? rows) "Nothing here."))
  (def text (string/join (filter truthy? [(string "## " title) summary ;shown-lines empty]) "\n"))
  (def buttons (map press shown))
  (def controls
    [;(if lined
        (seq [i :range [0 (length buttons) 3]] (array/slice buttons i (min (length buttons) (+ i 3))))
        (if (empty? shown) []
          [[:menu (string "Pick one of " (length pressable))
            (seq [row :in shown]
              (def [press-line ask] (dialog-row-press row))
              (menu-choice (string (or (label-of row) press-line) (if ask "…" "")) press-line
                           :description (words (string (if (mark row) (string (mark row) " ") "") (or (detail row) "")))
                           :back line :back-page page))]]))
     ;(if (> pages 1)
        [[(choice "Prev" line :disabled (= page 1) :page (- page 1) :back back :back-page back-page)
          [(string "Page " page "/" pages) "nck:page" :secondary true]
          (choice "Next" line :disabled (= page pages) :page (+ page 1) :back back :back-page back-page)]]
        [])
     [;(if back [(choice "Back" back :page back-page)] [])
      (choice "Refresh" line :page page :back back :back-page back-page)]])
  [text controls])

(defn confirm-card
  "[TEXT CONTROLS]: the card that asks before LINE runs, with Run, and Back
  to the card it was picked on, PRESS saying which."
  [line press]
  (def back (press "back"))
  (def page (press "back_page"))
  [(string "## Run this?\n" line)
   [[(choice "Run" line :style :primary :back back :back-page page)
     ;(if back [(choice "Back" back :page page)] [])]]])
