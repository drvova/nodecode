# context -- a standing skill, outside editable or ranked memory: when and
# how to edit the working context (nodecode/context.janet's editor).
#
# SPDX-License-Identifier: MIT
#
# Ported from nodecode-context in the cells hub (github.com/nodecode-ai/cells,
# tools/nodecode-context/cell.lisp, MIT).  The full rule rides in every
# session's harness block, never the ranked index, so neither the index's
# budget nor an edit of the history can prune it.  The wording is upstream's
# with the call written in Janet: a span is '(FROM .. TO), every block true.

(def skill
  "The rule, whole: when to edit the context and how."
  ``During substantial tool work, edit your context at useful checkpoints while substantial work remains: after settling a subproblem (a level cleared, a fix proved); not after every tool call, not while a subproblem is still open (if you must, :keep blocks you still use), not as the turn ends (that cache rewrite is never repaid). Every tool result ends with its seq, [seq 57]. Edit in one call, without exporting, reading or printing anything: (context :drop '(12 .. 56) :note "…") drops those blocks, (context :drop true :keep [57] :note "…") keeps only seq 57. The note is your own words, kept at the end: constraints, decisions, verified state, open work, evidence pointers. Window headroom is not the test: kept blocks ride every request, so drop settled ones you will not reread; a drop is lossless, (recall-entry 57) reads one back. Correctness outranks size. After an edit the final answer stands alone, never "see above".``)

(defn standing-skill
  "The compose-system point: the full skill in the session's harness block,
  once, after what the other layers put there."
  [next session &opt extra]
  (def section (string "\n\ncontext:\n" skill))
  (def extra (or extra ""))
  (next session (if (string/find section extra) extra (string extra section))))

(define-cell context
  :hook ['compose-system "context" standing-skill])
