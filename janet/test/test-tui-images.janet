# test-tui-images.janet -- pictures in the transcript: the facts an answer's
# `![alt](path)' and a prompt's pasted images become, the bands they
# reserve, the placements that draw them (kitty, sixel, blocks) as the band
# scrolls, the terminal's answers that pick the protocol, and the composer's
# `[Image #N]' staging that sends them as start_turn content.  Ports the
# image cases of upstream test/tui/view-test.lisp, cards-test.lisp and
# composer-test.lisp, and test/engine/answer-images-test.lisp.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/image/fit)
(import /nodecode/image/facts)
(import /nodecode/term/message :as msg)
(import /nodecode/term/render)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/view)
(import /nodecode/tui/images)
(import /nodecode/tui/composer)
(import /nodecode/tui/editor)
(import /nodecode/tui/transcript/ingest :as ig)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/tui/transcript/pictures)

(def home (scratch-home "tui-images"))
(os/setenv "XDG_CACHE_HOME" (string home "/cache"))
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)

(defn png-file
  "A W x H RGB PNG at NAME under the scratch home."
  [name w h]
  (def px (fit/pixels w h 3))
  (for i 0 (* w h 3) (put (px :data) i (% (* i 7) 256)))
  (def path (string home "/" name))
  (spit path (fit/pixels-png px))
  path)

(def shot (png-file "shot.png" 64 48))

(deftest "facts: an answer's named pictures become image facts"
  (check (deep= @["a.png" "b c.png"] (facts/markdown-image-targets "![x](a.png) and ![y](<b c.png>)\n```\n![z](z.png)\n```\n`![q](q.png)`"))
         "fences and code spans are code")
  (def found (facts/answer-images (string "Here: ![shot](" shot ") and ![gone](missing.png) and ![web](https://x/y.png)") home))
  (check (= 1 (length found)) "only a file that opens an image")
  (def f (first found))
  (check (= "answer" (f "source")))
  (check (= shot (f "target")))
  (check (= 64 (f "width")))
  (check (= 48 (f "height")))
  (check (util/file? (f "copy_path")) "the bytes are kept in the cache")
  (check (deep= (slurp shot) (slurp (f "copy_path"))))
  (check (nil? (facts/answer-images "no pictures here" home)))
  (check (= 1 (length (facts/answer-images "![rel](shot.png)" home))) "a relative name is the session's folder's")
  (def pasted (facts/prompt-images [{"type" "text" "text" "see"} {"type" "image" "media_type" "image/png" "data" (util/base64-encode (slurp shot))}]))
  (check (= "prompt" ((first pasted) "source")) "a prompt's picture is kept with no path")
  (check (nil? ((first pasted) "path"))))

(defn answer-model [protocol]
  (def model (m/make-model :session-id "s-img"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (case protocol
    :kitty (put model :kitty-graphics true)
    :sixel (put model :terminal-graphics :sixel)
    :blocks (put model :terminal-graphics :none))
  (put model :cell-pixels [10 20])
  (def st (model :state))
  (def facts (facts/answer-images (string "Look ![shot](" shot ")") home))
  (ig/apply-event st {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "draw"}] "disposition" "started" "role" "user"}
                      "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (ig/apply-event st {"type" "turn.assistant_message_completed"
                      "payload" {"message" {"content" (string "Look ![shot](" shot ")\n\nmore words\n\n" (string/join (seq [i :range [0 40]] (string "line " i)) "\n\n"))} "metadata" {"images" facts}}
                      "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:01.000Z"}})
  (frame/update model (msg/window-size 80 30))
  (put model :follow-bottom false)
  (m/band-window-goto-top (model :band))
  (frame/render-state model)
  model)

(deftest "bands: an answer's picture reserves rows under the line naming it"
  (def model (answer-model :kitty))
  (def w (model :band))
  (check (= 1 (length (w :image-bands))) "one band")
  (def [opens fact] (first (w :image-bands)))
  (check (= (pictures/image-preview-rows fact 76) (pictures/image-preview-rows fact (w :width))))
  (check (string/find "Look" ((m/band-window-row w (dec opens)) 1)) "the band stands under the line naming it")
  # The caption opens under the band; a long path (a Windows temporary
  # folder's) wraps it, its kind and size on the row after.
  (def caption-at (+ opens (pictures/image-preview-rows fact (w :width))))
  (def under (seq [i :range [caption-at (+ caption-at 2)]]
               (get (try (m/band-window-row w i) ([_] nil)) 1 "")))
  (check (string/find "⎿" (first under)) (string "the caption opens under the band: " (string/format "%j" under)))
  (check (some |(string/find "image/png · 64x48" $) under)
         (string "the caption under the band: " (string/format "%j" under)))
  (def plain (map |((m/band-window-row w $) 1) (range (w :count))))
  (check (find |(string/find "more words" $) plain) "the words after it follow"))

(deftest "placements: kitty transmits once and places the band"
  (def model (answer-model :kitty))
  (def ps (images/image-placements model))
  (check (= 1 (length ps)))
  (def p (first ps))
  (check (= :kitty (get-in p [:image :protocol])))
  (check (string/has-prefix? "\e_G" (get-in p [:image :transmit])) "the transmission rides the first placement")
  (check (= 5 (p :x)) "at the body column")
  (def out @"")
  (def r (render/make-renderer :width 80 :height 30))
  (render/render r (view/view model) out)
  (check (string/find "\e_Gf=100" out) "the frame writes the transmission")
  (check (string/find "\e_Ga=p" out) "and the placement")
  (check (nil? (get-in p [:image :transmit])) "sent once")
  (def again @"")
  (render/render r (view/view model) again)
  (check (not (string/find "\e_G" again)) "an unchanged frame sends no image traffic")
  # Scrolled so the band's head is above the window: a source rectangle.
  (def w (model :band))
  (def [opens fact] (first (w :image-bands)))
  (put model :follow-bottom false)
  (var cut nil)
  (loop [offset :range [0 (+ opens 4)] :until cut]
    (m/set-band-window-offset w offset)
    (def p (first (or (images/image-placements model) [])))
    (when (and p (p :crop-y) (pos? (p :crop-y))) (set cut p)))
  (check cut "a band scrolled partly away is cut at the rows above")
  (check (and cut (< (cut :rows) 3)) "only the rows that show"))

(deftest "placements: sixel and blocks draw the rows that show"
  (def model (answer-model :sixel))
  (check (= :sixel (images/image-protocol model)))
  (def p (first (images/image-placements model)))
  (check (string/has-prefix? "\eP" (get-in p [:image :data])) "a sixel DCS string")
  (def out @"")
  (render/render (render/make-renderer :width 80 :height 30) (view/view model) out)
  (check (string/find "\eP0;1;0q" out) "the frame writes it")
  (theme/set-color-profile! :truecolor)
  (def blocks (answer-model :blocks))
  (check (= :blocks (images/image-protocol blocks)))
  (def b (first (images/image-placements blocks)))
  (check (= :blocks (get-in b [:image :protocol])))
  (check (indexed? (get-in b [:image :data])) "a block picture is a grid of cells")
  (theme/set-color-profile! :none)
  (check (nil? (images/image-protocol blocks)) "no colour, no blocks"))

(deftest "terminal answers: the protocol follows what the terminal said"
  (def model (m/make-model :session-id "s-t"))
  (check (nil? (images/image-protocol model)) "nothing said, nothing drawn")
  (images/fold-terminal-answer model (msg/device-attributes [62 4 22]))
  (check (= :sixel (images/image-protocol model)) "DA1 listing 4 draws sixel")
  (images/fold-terminal-answer model (msg/kitty-graphics true))
  (check (= :kitty (images/image-protocol model)) "a kitty OK wins")
  (images/fold-terminal-answer model (msg/cell-size 9 18))
  (check (deep= [9 18] (model :cell-pixels)))
  (images/fold-terminal-answer model (msg/terminal-version "VTE(8401)"))
  (check (= "VTE(8401)" (model :terminal-name)))
  (check (= :terminal-io ((images/probe-terminal) :type)) "the boot asks through the loop"))

(deftest "paste: an image file's path stages an [Image #N] marker sent as content"
  (def model (m/make-model :session-id "s-p"))
  (frame/update model (msg/window-size 80 24))
  (frame/update model @{:type :paste :text (string "'" shot "'")})
  (check (= "[Image #1] " (editor/value (model :editor))) "the marker lands where the caret is")
  (check (= 1 (length (model :pending-images))))
  (editor/insert (model :editor) "what is this?")
  (def content (composer/composer-content model "[Image #1] what is this?"))
  (check (= "text" ((content 0) "type")) "the text item first")
  (check (= "image" ((content 1) "type")))
  (check (= "image/png" (get-in content [1 "source" "media_type"])))
  (check (deep= (slurp shot) (util/base64-decode (get-in content [1 "source" "data"]))))
  (composer/clear-composer-attachments model)
  (check (empty? (model :pending-images)) "a submit takes them")
  (check (nil? (composer/composer-content model "x")) "nothing staged, no content")
  (frame/update model @{:type :paste :text "/no/such/file.png"})
  (check (string/find "/no/such/file.png" (editor/value (model :editor))) "a path that opens nothing pastes as words"))

(deftest "bands: a prompt's pasted picture stands under its marker"
  (def model (m/make-model :session-id "s-pp"))
  (put model :kitty-graphics true)
  (def st (model :state))
  (def data (util/base64-encode (slurp shot)))
  (def images (facts/prompt-images [{"type" "image" "media_type" "image/png" "data" data}]))
  (ig/apply-event st {"type" "turn.input_committed"
                      "payload" {"content" [{"type" "text" "text" "[Image #1] what is it"} {"type" "image" "media_type" "image/png" "data" data}]
                                 "disposition" "started" "role" "user" "metadata" {"images" images}}
                      "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (frame/update model (msg/window-size 80 30))
  (frame/render-state model)
  (def w (model :band))
  (check (= 1 (length (w :image-bands))) "the prompt reserves a band")
  (def [opens] (first (w :image-bands)))
  (check (string/find "[Image #1]" ((m/band-window-row w (dec opens)) 1)) "under the marker's line")
  (check (string/find "pasted image" ((m/band-window-row w (+ opens (pictures/image-preview-rows (get-in w [:image-bands 0 1]) (w :width)))) 1)))
  (check (= 1 (length (images/image-placements model))) "and it is drawn"))

(finish)
