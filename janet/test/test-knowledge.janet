# test-knowledge.janet -- the use ledger and the index it ranks: a sighting
# moves a rank, an import's rule waits to be vouched for, the ledger is
# folded incrementally and again when it changes under the fold, and the
# index route lists, reads, saves and forgets.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/layer)
(import /nodecode/knowledge)
(import /nodecode/evolve)
(import /nodecode/boot)
(import /nodecode/gateway)
(import /nodecode/api)

(def home (scratch-home "knowledge"))
(evolve/env)

(layer/keep-knowledge! "memory" "alpha" "the first memory" "alpha body")
(layer/keep-knowledge! "memory" "beta" "the second memory" "beta body")
(layer/keep-knowledge! "skill" "gamma" "a skill" "gamma steps")
(layer/keep-knowledge! "memory" "imported-rule" "a rule from elsewhere" "do X" :type :feedback
                       :extra [["origin" "claude-code"]])

(defn names [] (map |($ :name) (boot/index)))

(deftest "with no ledger, the organism's own memories are hot by name order of activity"
  (def ns (names))
  (check (= 4 (length ns)))
  (check (= "imported-rule" (last ns)) "an import's rule of the operator's word is cold until vouched for"))

(deftest "a helped sighting moves a rank"
  (knowledge/note-use "beta" "helped" :session "experience-s1")
  (knowledge/note-use "beta" "helped" :session "experience-s2")
  (knowledge/note-use "alpha" "harm" :session "experience-s3")
  (def ns (names))
  (check (= "beta" (first ns)) (string/format "%j" ns))
  (check (< (index-of "gamma" ns) (index-of "alpha" ns)) "harm sinks alpha below a skill with no lines")
  (def stats (knowledge/knowledge-stats))
  (check (= 2 (get-in stats ["beta" 0])))
  (check (= -1 (get-in stats ["alpha" 0]))))

(deftest "an import vouched for by this organism's own use is hot"
  (knowledge/note-use "imported-rule" "keep" :session "claude-code import")
  (check (not ((first (filter |(= "imported-rule" ($ :name)) (boot/index))) :hot)) "the import's own keep vouches nothing")
  (knowledge/note-use "imported-rule" "helped" :session "s9")
  (check ((first (filter |(= "imported-rule" ($ :name)) (boot/index))) :hot)))

(deftest "the ledger is folded from where it was read, and again when it changes under the fold"
  (def before (knowledge/totals :offset))
  (knowledge/note-use "gamma" "view" :session "s1")
  (knowledge/knowledge-stats)
  (check (> (knowledge/totals :offset) before) "only the new line is read")
  (check (= 1 (get-in (knowledge/knowledge-stats) ["gamma" 0])))
  (spit (knowledge/ledger-path) (string (json/encode {"at" "2026-01-01T00:00:00Z" "name" "gamma" "kind" "harm"}) "\n"))
  (check (nil? (get-in (knowledge/knowledge-stats 100000) ["beta"])) "a rewritten ledger is folded again")
  (check (= -1 (get-in (knowledge/knowledge-stats 100000) ["gamma" 0]))))

(deftest "the index route lists, reads, saves and forgets"
  (def all (gateway/api "GET" "/api/gateway/index"))
  (check (= 4 (+ (all "hot") (all "cold"))))
  (check (some |(= "gamma" ($ "name")) (all "definitions")))
  (def one (gateway/api "GET" "/api/gateway/index?name=gamma"))
  (check (string/find "gamma steps" (get-in one ["definition" "text"])))
  (check (= "skill" (get-in one ["definition" "kind"])))
  (def saved (gateway/api "POST" "/api/gateway/index"
                          {"op" "save" "name" "delta" "text" "(define-memory delta \"a fourth memory\" \"delta body\")"}))
  (check (string/find "kept memory delta" (saved "text")) (saved "text"))
  (check (some |(= "delta" ($ "name")) (saved "definitions")))
  (def lines (map json/decode (filter |(not (empty? $)) (string/split "\n" (slurp (knowledge/ledger-path))))))
  (check (= "keep" ((last (filter |(= "delta" ($ "name")) lines)) "kind")) "a keep is a ledger line")
  (def refused (try (gateway/api "POST" "/api/gateway/index" {"op" "save" "name" "delta" "text" "(define-memory other \"x\" \"y\")"})
                 ([e] (string e))))
  (check (string/find "a new name is a new definition" refused))
  (def gone (gateway/api "POST" "/api/gateway/index" {"op" "forget" "name" "delta"}))
  (check (not (some |(= "delta" ($ "name")) (gone "definitions"))))
  (check (not (util/file? (util/path-join (layer/memory-dir) "delta.md")))))

(finish)
