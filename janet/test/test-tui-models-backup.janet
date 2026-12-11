# test-tui-models-backup.janet -- /models' Backup tab over the failover
# route: the chain in the order a failing turn tries it, Enter taking one
# out, Add picking a model that goes last; and the route itself.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream's tui/commands/models.lisp (models-backup-rows,
# models-backup-act) as far as this port's provider layer reads a chain.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/config)
(import /nodecode/paths)
(import /nodecode/boot)
(import /nodecode/cells)
(import /nodecode/api)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/models)
(import /nodecode/tui/commands)

(def home (scratch-home "tui-models-backup"))
(os/setenv "HOME" home)
(spit (paths/config-path) `{"general": {"default_model": {"provider": "acme", "model": "m1"}},
  "providers": {"acme": {"sdk": "openai-completions", "base_url": "https://a.example.invalid/v1", "models": ["m1", "m2"]}}}`)
(config/invalidate)
(boot/start (util/path-join home "history.jsonl"))
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)

(defn caught [f] (try (do (f) nil) ([e] (string e))))

(deftest "route: /api/gateway/failover reads and writes the chain"
  (check (deep= @{"chain" @[] "triggers" @[]} (cells/api "GET" "/api/gateway/failover")))
  (def r (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}]}))
  (check (= "m2" (get-in r ["chain" 0 "model"])))
  (check (= "m2" (get-in (config/get-in ["failover" "chain"]) [0 "model"])) "the provider layer's key")
  (check (string/find "chain must be" (caught |(cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" 1}]})))))

# The TUI over the in-process control surface.
(set models/api-call (fn [model method path body then]
                       (then model (try (cells/api method path body) ([e] @{:error (string e)})))))

(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn visible [model] (map |($ :label) (dialog/picker-visible-rows (dialog/current model))))

(deftest "/models: a Backup tab beside Main; Enter takes a backup out; Add puts one last"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}]})
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 30))
  (models/open-models-picker model)
  (def d (dialog/current model))
  (check (deep= @["Main" "Backup"] (map |($ :label) (d :tabs))))
  (check (find |(= "m1" $) (visible model)) "Main lists the models")
  (check (not (find |(= "1. m2" $) (visible model))) "not the chain")
  (dialog/picker-tab-pick model 1)
  (check (deep= @["Tried in order · enter takes one out" "1. m2" "Add a backup…"] (visible model)))
  # Add: pick m1, it goes last.
  (press model :down)
  (check (= "Add a backup…" ((dialog/picker-highlighted-row d) :label)))
  (press model :enter)
  (def picker (dialog/current model))
  (check (= "Add a backup" (picker :title)))
  (check (nil? (picker :tabs)) "the add picker is the models alone")
  (put picker :selection (find-index |(= "m1" ($ :label)) (dialog/picker-visible-rows picker)))
  (press model :enter)
  (check (deep= @["m2" "m1"] (map |($ "model") (config/get-in ["failover" "chain"]))) "it goes last")
  (def again (dialog/current model))
  (check (= 1 (again :tab)) "back on the Backup tab")
  (check (deep= @["Tried in order · enter takes one out" "1. m2" "2. m1" "Add a backup…"] (visible model)))
  (press model :down)
  (press model :enter)
  (check (deep= @["m1"] (map |($ "model") (config/get-in ["failover" "chain"]))) "Enter takes one out"))

(finish)
