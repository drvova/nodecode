# channel-kit/controls.janet -- the controls a card or an answer carries:
# buttons, menus and pickers, and the presses they mint.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (host.lisp: press-token, choice,
# menu-choice, picker, said-line, line-controls; answer-controls lives in
# answers.janet).
# The kit names controls as data and every platform draws them its own way:
#
#   CONTROLS  a list of rows, or :clear (the message keeps none). A row is
#     [LABEL DATA STYLE DISABLED]             one button
#     [[LABEL DATA STYLE DISABLED] ...]       a row of buttons
#     [:menu PLACEHOLDER OPTIONS]             a menu; each option
#                                             [LABEL DATA DESCRIPTION CURRENT]
#     [:pick KIND PLACEHOLDER DATA CURRENT MAX] a native picker
#   STYLE is :primary, :secondary, :success or :danger.
#
# DATA is either a fixed press ("nck:stop:<session>", "nck:lift", ...) the
# kit answers itself (presses.janet), or a press token "nck:p:<id>" for a
# choice that says a line: the id is the digest of its action, kept in the
# store's state under "channel-presses" so a card outlives a restart.

(def press-prefix "What a choice's press data begins with." "nck:p:")
(def press-state "The state namespace presses are kept in, one key a slot." "channel-presses")
(def press-slots "How many presses the store keeps: a ring of slots." 500)

(def presses "Press id -> its action, read through from the store." @{})

(defn press-slot
  "The store key press ID is kept under: its digest folded onto the ring of
  press-slots, or nil for an id that is no digest."
  [id]
  (when (and (string? id) (not (empty? id)) (peg/match ~(* (some (range "09" "af")) -1) id))
    (string (mod (scan-number (string "0x" (string/slice id (max 0 (- (length id) 12))))) press-slots))))

(defn- json-field [buf key value]
  (buffer/push buf (if (= 1 (length buf)) "" ",") (json/encode key) ":" (json/encode value)))

(defn press-token
  "The data a choice carries: the id of its press, saying LINE -- TAB and
  PAGE the view of the dialog its answer opens on, BACK the line of the
  dialog it was pressed on at BACK-TAB and BACK-PAGE, CONFIRM a line asked
  about before it runs, ASK the ask of a row that asks for its text first."
  [line &named tab page back back-tab back-page confirm ask]
  # The JSON is written in one fixed order: the same press is the same id
  # on every card and every boot.
  (def buf @"{")
  (json-field buf "line" line)
  (when tab (json-field buf "tab" tab))
  (when page (json-field buf "page" page))
  (when back (json-field buf "back" back))
  (when back-tab (json-field buf "back_tab" back-tab))
  (when back-page (json-field buf "back_page" back-page))
  (when confirm (json-field buf "confirm" true))
  (when ask (json-field buf "ask" ask))
  (buffer/push buf "}")
  (def text (string buf))
  (def id (string/slice (util/sha256-hex text) 0 12))
  (unless (presses id)
    (def action (json/decode text))
    (put presses id action)
    (try (store/state-put (organism/store) press-state (press-slot id) @{"id" id "action" action})
      ([_] nil)))
  (string press-prefix id))

(defn press-action
  "The action the press DATA carries (press-token's), or nil for data that
  is no press, or a press this home never made."
  [data]
  (def id (and (string? data) (string/has-prefix? press-prefix data) (string/slice data (length press-prefix))))
  (when (and id (not (empty? id)))
    (or (presses id)
        (when-let [slot (press-slot id)
                   kept (try (store/state-get (organism/store) press-state slot) ([_] nil))]
          # A slot a later press took reads as none, never as its line.
          (when (and (dictionary? kept) (= id (kept "id")) (dictionary? (kept "action")))
            (put presses id (kept "action"))
            (kept "action"))))))

(defn choice
  "A button that says LINE when pressed, showing LABEL; STYLE its weight."
  [label line &named style disabled tab page back back-tab back-page confirm ask]
  [label (press-token line :tab tab :page page :back back :back-tab back-tab :back-page back-page
                      :confirm confirm :ask ask)
   (or style :secondary) disabled])

(defn menu-choice
  "A menu option that says LINE when picked, showing LABEL -- DESCRIPTION
  under it, CURRENT shown as the one picked."
  [label line &named description current tab page back back-tab back-page]
  [label (press-token line :tab tab :page page :back back :back-tab back-tab :back-page back-page)
   description current])

(defn picker
  "A native picker of KIND -- :channel, :user or :role -- whose picks say
  LINE followed by the picked ids, PLACEHOLDER shown while none is picked,
  CURRENT the ids it opens on, at most MAX picks."
  [kind placeholder line &named current max]
  [:pick kind placeholder (press-token line) current (or max 25)])

(defn said-line
  "The line a press carrying DATA says, or nil when DATA is no choice's."
  [data]
  (when-let [action (press-action data)] (action "line")))

(defn candidate-press
  "The action of the press CANDIDATE is (its source's press_data), or nil
  for words typed."
  [candidate]
  (press-action (get (get candidate "source" {}) "press_data")))

(defn control-row?
  "Whether ROW is one button [LABEL DATA ...] rather than a row of them."
  [row]
  (and (indexed? row) (string? (first row))))

(defn control-rows
  "CONTROLS as rows of buttons and menus: a single button its own row."
  [controls]
  (if (indexed? controls)
    (seq [row :in controls]
      (cond (control-row? row) [row]
            (and (indexed? row) (keyword? (first row))) row
            row))
    @[]))

(defn control-buttons
  "Every button in CONTROLS, menus' options and pickers left out."
  [controls]
  (def out @[])
  (each row (control-rows controls)
    (unless (keyword? (first row))
      (each b row (array/push out b))))
  out)

(defn line-controls
  "The controls LANE's card carries for digest D's turn: while it waits,
  Raise limit; while it runs, Stop beside Details on one row; once it
  settled, Details alone, the card staying as the turn's record."
  [lane d]
  (def details ["Details" (string "nck:details:" (lane :session-id)) :secondary])
  (case (d :phase)
    :queued [[["Raise limit" "nck:lift" :primary]]]
    :running [[["Stop" (string "nck:stop:" (lane :session-id)) :danger] details]]
    :completed [details]
    :failed [details]
    :cancelled [details]
    :paused [details]
    nil))

(defn controls-text
  "CONTROLS as plain lines, for a platform that draws no buttons: a menu's
  options and a row's labels, the line each says."
  [controls]
  (def out @[])
  (each row (control-rows controls)
    (if (= :menu (first row))
      (each [label data description] (row 2)
        (array/push out (string "• " label (if description (string " — " description) ""))))
      (unless (keyword? (first row))
        (def labels (seq [[label _ _ disabled] :in row :unless disabled] label))
        (unless (empty? labels) (array/push out (string "[" (string/join labels "] [") "]"))))))
  (string/join out "\n"))
