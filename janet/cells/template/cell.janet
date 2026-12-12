# template -- the cell a new one is copied from.
#
# SPDX-License-Identifier: MIT
# Derived from template/ in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT).
#
# Copy this folder to ~/.nodecode/cells/<name>/, rename the cell in
# cell.jdn and in the define-cell form below, and start Nodecode (or
# (reload-cell "<name>")).  One define-cell form declares the config
# section, what the folder contributes, and how it starts; the loader
# derives the exact inverse, so stop takes back exactly what start put in, a
# second start leaves one of everything, and a start that fails halfway
# leaves nothing.  A present section is enabled; "enabled": false in it
# vetoes the cell, and then nothing below installs.

(def greeting
  "Data over code: what a layer would rebind lives in a def."
  "hello from the template")

(var times 1)

(defn greet
  "One /template invocation => the answer's text, and typed alone the
  dialog every command answers then: a row for each thing it does, here one
  that asks for a name and runs /template with it."
  [args session-id]
  (def name (string/trim (or args "")))
  (def text (string greeting (if (empty? name) "" (string " (" name ")")) ", " times " times"))
  (if (not (empty? name))
    text
    [text (list-dialog :title "Template" :summary text
                       :rows [(ask-row "Greet someone" "Name" "/template"
                                       :placeholder "who to greet" :verb "greet")])]))

(defn observe-tool
  "A tool-point hook: OP is @{:name :arguments :call-id :session-id :turn-id}."
  [next op]
  # Rewrite it by passing another op to NEXT, veto it by answering
  # [text true] without calling NEXT, or observe it like this.  The around
  # shape is the whole interception vocabulary.
  (next op))

(define-cell template
  :section ["template"]
  :hook ['tool-call "template" observe-tool]
  :command ["template" greet "The template cell says hello"]
  # Everything no clause covers -- a directory, a worker -- with its own
  # inverse: the function :start returns runs at stop.  Something worth
  # saying that is not a refusal is (notice text :key "template"): every
  # shell renders it, and with a key it stands until replaced or cleared.
  :start (fn [cfg]
           (def n (get cfg "times"))
           (when (and (not (nil? n)) (not (and (int? n) (>= n 1))))
             (error (string "template.times is " (string/format "%j" n) "; a whole number of at least 1")))
           (set times (or n 1))
           (notice (string "template: " greeting) :key "template")
           (fn [] (notice nil :key "template"))))
