# textrules.janet -- deny rules over text, with span-scoped allows.
#
# SPDX-License-Identifier: MIT
#
# Upstream: src/lib/textrules.lisp.  A ruleset is deny rules (an id, a
# case-insensitive pattern, a reason) and allow patterns.  An allow exempts
# only the region it matches, never the whole text: a rule's match passes
# when one allow match covers all of it, so a risky command elsewhere in
# the same text is still refused.  A pattern that does not compile is
# skipped with one warning and the other rules keep working.

(import ./regex)
(import ./tasks)
(import ./evolve)

(defn- scanner [pattern what]
  (try (regex/compile pattern :icase true)
    ([e] (tasks/log what " skipped: bad pattern " (string/format "%j" pattern) ": " e) nil)))

(defn compile-rules
  "RULES (tables of :id :pattern :reason :gated), ALLOW patterns and the GATE
  pattern as a ruleset. Bad patterns are skipped with a warning."
  [&named rules allow gate]
  (def gate-scanner (and (string? gate) (scanner gate "gate pattern")))
  @{:rules (seq [[i spec] :pairs (or rules [])
                 :let [id (or (spec :id) (string "rule-" i))
                       pattern (spec :pattern)
                       gated (truthy? (spec :gated))
                       r (cond
                           (not (string? pattern)) (do (tasks/log "text rule " id " skipped: no pattern") nil)
                           (and gated (nil? gate-scanner))
                           (do (tasks/log "text rule " id " skipped: gated, but the ruleset has no gate") nil)
                           (when-let [sc (scanner pattern (string "text rule " id))]
                             @{:id id :scanner sc :reason (or (spec :reason) id) :gated gated}))]
                 :when r]
             r)
    :allow (seq [[i p] :pairs (or allow [])
                 :let [sc (if (string? p) (scanner p (string "allow pattern " i))
                            (do (tasks/log "allow pattern " i " skipped: not a string") nil))]
                 :when sc]
             sc)
    :gate gate-scanner})

(defn- clip [s n] (if (> (length s) n) (string (string/slice s 0 n) "...") s))

(defn refusal
  "The refusal the first matching rule of RULESET produces for TEXT --
  rule ID (REASON) matched \"EXCERPT\" -- or nil when TEXT is allowed."
  [ruleset text]
  (when (and (dictionary? ruleset) (string? text))
    (def spans (seq [sc :in (ruleset :allow) m :in (regex/find-all sc text)] m))
    (def armed (and (ruleset :gate) (regex/match? (ruleset :gate) text)))
    (var out nil)
    (each rule (ruleset :rules)
      (when (and (nil? out) (or armed (not (rule :gated))))
        (def hit (find (fn [[s e]] (not (some (fn [[as ae]] (and (<= as s) (<= e ae))) spans)))
                       (regex/find-all (rule :scanner) text)))
        (when hit
          (set out (string "rule " (rule :id) " (" (rule :reason) ") matched \""
                           (clip (string/slice text (hit 0) (hit 1)) 80) "\"")))))
    out))

(evolve/expose 'compile-text-rules (fn [&named rules allow gate] (compile-rules :rules rules :allow allow :gate gate))
               "(compile-text-rules :rules [{:id :pattern :reason :gated}] :allow [patterns] :gate pattern): a deny ruleset.")
(evolve/expose 'text-rules-refusal refusal "(text-rules-refusal ruleset text): the first rule's refusal, or nil.")
(evolve/expose 'regex-compile (fn [pattern &named icase] (regex/compile pattern :icase icase))
               "(regex-compile pattern :icase bool): a Perl-style regex.")
(evolve/expose 'regex-find regex/find "(regex-find re text &opt start): [start end captures] of the first match, or nil.")
(evolve/expose 'regex-groups regex/groups "(regex-groups re text): the capture groups' texts of the first match, or nil.")
