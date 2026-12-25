// One standing rule: take settled work out of your context at checkpoints, while enough is left to do for that to pay.
//
// The calls it names are told of in eval's description; this says when to use them.
// `context` is a word of Odin's, so the package has another name than its cell.
package context_rule

import "core:strings"

RULE :: `During substantial tool work, edit your context at useful checkpoints while substantial work remains: after settling a subproblem (a level cleared, a fix proved); not after every tool call, not while a subproblem is still open (if you must, name what you still use in keep), not as the turn ends (that cache rewrite is never repaid). nc.window() lists each message with its seq, and one call edits: nc.window_drop(12, 56, keep = {31}, note = "...") drops 12 to 56 but for 31. The note is your own words, left in their place: constraints, decisions, verified state, open work, where the evidence is. Window headroom is not the test: what stays rides every request, so drop settled messages you will not reread; a drop is lossless, nc.recall_entry(40) reads one back. Correctness outranks size. After an edit the final answer stands alone, never "see above".`

@(on = "prompt")
with_the_rule :: proc(prompt: string) -> string {
	// A layer's hook or a fork's prompt may have it already.
	if strings.contains(prompt, RULE) {
		return prompt
	}
	return strings.concatenate({prompt, "\n\n", RULE}, context.temp_allocator)
}
