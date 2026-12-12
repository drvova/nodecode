# test-made-cells.janet -- the cells the organism makes: new-cell writes,
# commits and loads a folder and makes it the session's current cell; an
# eval there is a try, never kept; a write to its file reloads and commits
# it; a name a made cell holds is never copied into the layer; leave-cell,
# enter-cell, move-to-cell, fold-cell and cell-drift.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/paths)
(import /nodecode/store)
(import /nodecode/registry)
(import /nodecode/evolve)
(import /nodecode/layer)
(import /nodecode/git)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/made-cells)

(def home (scratch-home "made-cells"))
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn run
  "Evaluate TEXT as session SID's eval would. => [ctx printed]."
  [sid text]
  (def ctx @{:session-id sid :strings {} :receipts @[] :calls @[]})
  (def out @"")
  (with-dyns [:nc/ctx ctx :out out]
    (each f (evolve/read-cell text)
      (evolve/eval-form (evolve/rewrite (f :form) (f :text) ctx))))
  [ctx (string out)])

(defn value [form] (with-dyns [:nc/ctx @{}] (evolve/eval-form form)))
(defn refusal [sid text] (try (do (run sid text) nil) ([e] (string e))))
(def prefix (string (paths/identity-name) "-"))
(def dir (util/path-join (paths/cells-dir) (string prefix "tokyo-time")))

(deftest "a made cell's name is checked"
  (check (string/find "lowercase letters" (refusal "s-M" `(new-cell "Tokyo_Time")`)))
  (check (string/find "memory names" (refusal "s-M" `(new-cell "memory")`)))
  (check (string/find "no cell" (refusal "s-M" `(enter-cell "never-made")`))))

(deftest "new-cell writes, commits and loads a folder, and makes it current"
  (def [ctx out] (run "s-M" `(new-cell "tokyo-time" :description "the hour in Tokyo")`))
  (check (string/find "tokyo-time: made" out) out)
  (check (util/file? (util/path-join dir "cell.jdn")))
  (check (util/file? (util/path-join dir "tokyo-time.janet")))
  (check (util/file? (util/path-join dir "README.md")))
  (def m (cells/read-manifest dir))
  (check (m :made) "the manifest marks it made")
  (check (deep= ["tokyo-time.janet"] (tuple ;(m :entry))))
  (check (= 1 (length (git/log-lines dir))) "one commit")
  (check (get-in cells/state [:cells (string prefix "tokyo-time")]) "the cell is loaded")
  (check (= (string prefix "tokyo-time") (made-cells/current-cell "s-M")))
  (check (string/find "there already" (refusal "s-M" `(new-cell "tokyo-time")`)) "made once"))

(deftest "an eval in the cell's session is a try, live and never kept"
  (def [ctx out] (run "s-M" "(defn tokyo-hour [] 9)"))
  (check (= 9 (value '(tokyo-hour))) "it is live")
  (check (some |(string/find "is live in this image and not kept" $) (ctx :receipts)) (string/format "%j" (ctx :receipts)))
  (check (not (util/file? (layer/path-for 'tokyo-hour))) "the layer keeps nothing")
  (def d (made-cells/cell-drift "tokyo-time"))
  (check (deep= @["tokyo-hour"] (d :live-only)) (string/format "%j" d))
  (check (not (d :clean))))

(deftest "a write to the cell's file reloads it and commits the folder"
  (def file (util/path-join dir "tokyo-time.janet"))
  (def [ctx out] (run "s-M" (string "(write-file " (string/format "%j" file) " \"(defn tokyo-hour [] 10)\\n(defn tokyo-minute [] 30)\\n\")")))
  (check (= 2 (length (git/log-lines dir))) "the write is committed")
  (check (string/find "committed" out) out)
  (def d (made-cells/cell-drift "tokyo-time"))
  (check (empty? (d :live-only)) (string/format "%j" d))
  (check (d :clean) "the files hold what the image runs"))

(deftest "a name a made cell holds is never copied into the layer"
  (def [ctx out] (run "s-other" "(defn tokyo-minute [] 31)"))
  (check (some |(string/find "holds it, so edit it there" $) (ctx :receipts)) (string/format "%j" (ctx :receipts)))
  (check (not (util/file? (layer/path-for 'tokyo-minute)))))

(deftest "leave-cell sends definitions to the layer again; enter-cell takes the cell up"
  (def [_ out] (run "s-M" "(leave-cell)"))
  (check (nil? (made-cells/current-cell "s-M")))
  (run "s-M" "(defn layer-helper [] :helped)")
  (check (util/file? (layer/path-for 'layer-helper)) "kept in the layer")
  (run "s-M" `(enter-cell "tokyo-time")`)
  (check (= (string prefix "tokyo-time") (made-cells/current-cell "s-M")))
  (run "s-M" "(leave-cell)"))

(deftest "move-to-cell carries a layer file into a made cell"
  (def [ctx out] (run "s-M" `(move-to-cell "tokyo-time" 'layer-helper)`))
  (check (string/find "moved layer-helper" out) out)
  (check (not (util/file? (layer/path-for 'layer-helper))) "gone from the layer")
  (def m (cells/read-manifest dir))
  (check (= 2 (length (m :entry))) (string/format "%j" m))
  (check (string/find "move-to-cell" (or (refusal "s-M" `(move-to-cell "tokyo-time")`) "")) "names are needed"))

(deftest "fold-cell folds the cell's files into one"
  (def r (made-cells/fold-cell "tokyo-time" :drop ['tokyo-minute]))
  (check (deep= @["tokyo-hour" "layer-helper"] (r :kept)) (string/format "%j" r))
  (check (deep= @["tokyo-minute"] (r :dropped)))
  (def text (slurp (util/path-join dir "tokyo-time.janet")))
  (check (string/find "layer-helper" text))
  (check (not (string/find "tokyo-minute" text)))
  (check (deep= ["tokyo-time.janet"] (tuple ;((cells/read-manifest dir) :entry))))
  (check (string/find "fold: 2 definitions" (first (git/log-lines dir))) (first (git/log-lines dir)))
  (check (string/find "is the layer" (try (made-cells/fold-cell (paths/identity-name)) ([e] e)))))

(finish)
