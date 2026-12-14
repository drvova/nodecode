# message.janet -- what the program loop moves: messages, commands, the view.
#
# SPDX-License-Identifier: MIT
#
# Port of src/term/message.lisp (derived from cl-tuition's protocol.lisp),
# reduced, as upstream reduced it, to the vocabulary the shells speak.  The
# Elm shape: a model, an init answering an optional first command, an update
# folding one message into the model and answering [model cmd quiet], a
# view answering a view-state.  Upstream's messages are CLOS instances; here
# each is a table with a :type, and the constructor below is the one place a
# message's fields are named.
#
# A command is a function the program runs in a fiber of its own; the
# message it returns, if any, is sent back to the loop.  A list of commands
# runs each.

# Modifiers: a bitmask laid out as the kitty keyboard protocol lays its own
# out -- shift 1, alt 2, ctrl 4 -- so a decoder keeps a report's bits as
# they arrive.
(def mod-shift 1)
(def mod-alt 2)
(def mod-ctrl 4)

(defn mod-contains
  "Whether bitmask MOD carries FLAG."
  [mod flag]
  (not= 0 (band (or mod 0) flag)))

(defn key
  "A key press.  CODE is a string (one character) for a printable key, a
  keyword for a special key (:enter :escape :tab :backspace :delete :insert
  :up :down :left :right :home :end :page-up :page-down :f1 ... :unknown);
  MOD the modifier bitmask; TEXT what the key typed."
  [code &named mod text]
  @{:type :key :code code :mod (or mod 0) :text (or text "")})

(defn paste "One bracketed paste (ESC [ 200 ~ ... ESC [ 201 ~)." [text] @{:type :paste :text text})

(defn window-size "The terminal's size in cells." [width height] @{:type :window-size :width width :height height})

(defn mouse
  "A mouse event of KIND (:click :release :motion :wheel) at 1-based cell X,
  Y.  BUTTON is :left :middle :right or :button-8 .. :button-11 (nil for a
  bare motion and a wheel turn); a wheel carries its DIRECTION and COUNT."
  [kind x y &named button mod direction]
  @{:type :mouse :kind kind :x x :y y :button button :mod (or mod 0)
    :direction direction :count 1})

(defn tick "A frame clock tick." [] @{:type :tick :time (os/clock :monotonic)})
(defn quit "Stop the program loop." [] @{:type :quit})
(defn kitty-graphics "The terminal's answer to the kitty graphics query." [ok] @{:type :kitty-graphics :ok ok})
(defn truecolor "The terminal's answer to the truecolor probe." [ok] @{:type :truecolor :ok ok})
(defn background "The terminal's background colour (OSC 11): [r g b]." [rgb] @{:type :background :rgb rgb})
(defn device-attributes "The terminal's DA1 answer: the numbers it listed." [attributes] @{:type :device-attributes :attributes attributes})
(defn cell-size "The cell size in pixels (XTWINOPS 16)." [width height] @{:type :cell-size :width width :height height})
(defn terminal-version "The terminal's name and version (XTVERSION)." [name] @{:type :terminal-version :name name})
(defn focus "The terminal window gained (IN true) or lost focus (DEC 1004)." [in] @{:type :focus :in in})
(defn color-scheme "The terminal turned :dark or :light (DEC 2031)." [scheme] @{:type :color-scheme :scheme scheme})
(defn terminal-io
  "Have the loop call THUNK with the terminal's output buffer, so a write is
  serialized with rendering."
  [thunk]
  @{:type :terminal-io :thunk thunk})
(defn hand-over
  "Have the loop lend the terminal to THUNK (program/hand-over): every mode
  undone while it runs, and the message it answers, if any, sent on."
  [thunk]
  @{:type :hand-over :thunk thunk})

(defn repaint
  "Have the loop paint the next frame whole, the screen cleared first (a
  terminal's own idea of a glyph's width may have left cells astray)."
  []
  @{:type :repaint})
(defn is? "Whether MSG is a message of TYPE." [msg type] (and (dictionary? msg) (= type (msg :type))))

# --- the declarative view --------------------------------------------------

(defn make-view
  "What one frame declares: ROWS (the rendered rows, top to bottom, each
  styled and cut to the width), whether the ALT-SCREEN is on, the
  MOUSE-MODE (:cell-motion, :all-motion or nil), whether the kitty
  keyboard's disambiguation is on (KEYBOARD-ENHANCEMENTS), the CURSOR ([x y]
  zero-based, nil hides it), IMAGES (placements over the content), the
  window TITLE, and the OVERLAY: nil, or a function the painter calls with
  the frame's screen buffer once the rows are laid into it."
  [rows &named alt-screen mouse-mode keyboard-enhancements cursor images title overlay]
  @{:rows rows :alt-screen alt-screen :mouse-mode mouse-mode
    :keyboard-enhancements keyboard-enhancements :cursor cursor
    :images (or images @[]) :title title :overlay overlay})

# --- commands --------------------------------------------------------------

(def- immediates (table/weak-keys 8))

(defn immediate
  "Mark the command F to run at once on its own fiber, not queued behind
  the worker's commands (a clipboard write the person waits on).  F."
  [f]
  (put immediates f true)
  f)

(defn immediate? "Whether F was marked to run at once." [f] (truthy? (get immediates f)))

(defn quit-cmd "A command that stops the program." [] (fn [] (quit)))

(defn terminal-io-cmd
  "A command that has the loop call WRITE with the terminal output buffer."
  [write]
  (fn [] (terminal-io write)))

(defn repaint-cmd "A command that has the loop paint the screen whole again." [] (fn [] (repaint)))

(defn hand-over-cmd
  "A command that has the loop lend the terminal to THUNK (`hand-over`)."
  [thunk]
  (fn [] (hand-over thunk)))
