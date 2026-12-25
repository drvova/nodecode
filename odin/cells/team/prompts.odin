package team

import "core:fmt"
import "core:strings"

// What the sessions of a team read. In a team of two or more, all get the same
// text, but for the mark that names each.

SCORED :: `You are one of %d identical agents working the same task in parallel from this folder, each with this same prompt; there are no roles and nobody assigns work. Every prompt opens with your own mark, [team-<team>-node-<k>]: set it aside. You never message a peer: everything you share goes through the files here, and LOG is the channel. Before anything else read TASK.md, LOG, SCORES, DISCONFIRMED, ADOPTED and every slots/*/approach. Then claim a slot: run ` + "`for i in $(seq 0 %d); do mkdir slots/slot-$i 2>/dev/null && echo $i && break; done`" + ` -- the mkdir that succeeds is yours, K; if none succeeds the team is full, so say so and stop. Write slots/slot-K/approach: your approach in one paragraph and what you deliberately will not assume, DISTINCT from every approach already claimed -- if a lower slot took yours, change yours. Work only inside work-K/ (make it); peers may read it, and you never write in another slot's.%s What you define with eval is yours alone and ends with this session. Score every real attempt with ` + "`./verify K <candidate>`" + `: it prints the score and records it in SCORES itself, so never write SCORES by hand. Append one line to LOG with ` + "`./log K KIND \"TEXT\"`" + `, which writes it whole with its time -- only for measured progress, giving the score, the exact command that reproduces it, and the lineage (whose idea it builds on); label a weak claim weak. Spend part of your effort trying to falsify the leading idea, yours included, and send what failed and the command that showed it through ` + "`./log K fail \"TEXT\"`" + `. Re-read LOG and SCORES every few attempts. Adopt a peer's approach only when SCORES shows it clearly beating yours on a result you reproduced, or yours is blocked; record the adoption with ` + "`./log K adopt \"TEXT\"`" + ` and why, and keep one meaningful variation of your own (a parameter, a subcase, a representation, a fallback). best/ is the team's one graded artifact: replace it only while holding ` + "`flock best.lock`" + `, only after re-checking its current score under the lock, and only with a strictly better verified candidate. Every turn takes a real action and reads its result; bookkeeping is never a substitute for one. When ` + "`./verify`" + ` exits 0 the task is met: promote the candidate to best/, write SOLVED (your slot, the score, the reproducing command) and stop. If SOLVED already exists, reproduce it once with ./verify, append the result to LOG, and stop. Otherwise keep improving until your budget is spent; when the budget line says it is nearly spent, log where you stand and what you would try next.`

UNSCORED :: `You are one of %d identical agents working the same task in parallel from this folder, each with this same prompt; there are no roles and nobody assigns work. Every prompt opens with your own mark, [team-<team>-node-<k>]: set it aside and do what the rest asks. That rest is the task, put to every one of you alike; it may lean on a conversation you never saw, so read it as the whole task and do what it plainly asks.%s K is the number that ends your mark: work only inside work-K/ (make it), peers may read it, and you never write in another's. What you define with eval is yours alone and ends with this session. You never message a peer: everything you share goes through the files here, and LOG is the channel. Read how the team stands with the tool team, action best and dir "." -- the last findings and the size of every file -- and open a file only for the one thing you need; look again every few actions. Append with ` + "`./log K KIND \"TEXT\"`" + `, which writes it whole with its time: one line per result a peer should know -- what you did, what it showed, the exact command that reproduces it, and whose idea it builds on; label a weak claim weak. A failure and the command that showed it go to DISCONFIRMED with ` + "`./log K fail \"TEXT\"`" + `. Adopt a peer's approach only when LOG shows it clearly beating yours on a result you reproduced, or yours is blocked; record the adoption with ` + "`./log K adopt \"TEXT\"`" + ` and why, and keep one meaningful variation of your own. This team has no scorer: there is no ./score or ./verify, and you never write SCORES or SOLVED. best/ is the team's one shared artifact: replace it only while holding ` + "`flock best.lock`" + `, and only with what you have shown is better. Every turn takes a real action and reads its result; bookkeeping is never a substitute for one. When the task is done, log what you did and end your turn: between tasks you sit idle. When the budget line says your budget is nearly spent, log where you stand and what you would try next.`

FROM :: ` The session it came from works in %s: read what the task names there, but never write there -- what you change, you change in a copy inside work-K/.`

CONTINUE :: "Your budget is not spent and the task is not met. Re-read LOG and SCORES, then keep working from where you stopped."

// first_prompt is a task as a team of n is given it. from is the folder of the
// session that asked. One alone reads the task and nothing else.
first_prompt :: proc(task: string, n: int, scored: bool, from: string) -> string {
	if n < 2 {
		return task
	}
	place := fmt.tprintf(FROM, from) if from != "" else ""
	if scored {
		return fmt.tprintf("%s\n\n%s", task, fmt.tprintf(SCORED, n, n - 1, place))
	}
	return fmt.tprintf("%s\n\n%s", task, fmt.tprintf(UNSCORED, n, place))
}

marked :: proc(name, text: string) -> string {
	return strings.concatenate({"[", name, "] ", text}, context.temp_allocator)
}
