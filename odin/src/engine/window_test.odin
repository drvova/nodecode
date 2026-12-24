package engine

import "core:strings"
import "core:testing"

@(private = "file")
long: string : "................................................................................"

// Three turns of about 1000 tokens each, the last of three rounds and running.
@(private = "file")
history :: proc() -> (s: Session) {
	call :: proc(run: string) -> (m: Message) {
		m = {role = .Assistant, prefix = "p"}
		append(&m.calls, Tool_Call{"c", "eval", strings.concatenate({`{"run":"`, run, `"}`})})
		append(&m.thinking, Thinking{text = "t", signature = "s"})
		return
	}
	result := strings.repeat(long, 48)
	s.instructions = "RULES"
	for prompt in ([]string{"one", "two", "three"}) {
		add(&s, {role = .User, text = prompt, instructions = s.instructions if prompt == "one" else ""})
		add(&s, call("// reads the log\\nx"))
		add(&s, {role = .Tool, call_id = "c", text = result})
		if prompt != "three" {
			add(&s, {role = .Assistant, text = "answer"})
		}
	}
	add(&s, call("y"))
	add(&s, {role = .Tool, call_id = "c", text = result})
	add(&s, call("z"))
	add(&s, {role = .Tool, call_id = "c", text = result})
	return
}

@(test)
eviction_takes_whole_turns_then_rounds :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	s := history()
	full := occupancy(&s, "")
	base := standing(&s, "")

	// Room for four of the five results: the first turn goes, whole.
	moved, problem := evict_to(&s, "", full - 900, {})
	testing.expect(t, moved && problem == "")
	testing.expect_value(t, s.floor, 4)
	sent := window(&s)
	testing.expect_value(t, len(sent), len(s.messages) - 4)
	testing.expect(t, strings.has_prefix(sent[0].text, "RULES\n[history evicted: seq 1–4 · 1 turns · recall: nc.recall(match = \"text\", before = 5)]\n"), sent[0].text)
	testing.expect(t, strings.contains(sent[0].text, "seq 1 · asked: one\nseq 2 · // reads the log\n"), sent[0].text)
	testing.expect(t, strings.has_suffix(sent[0].text, "\ntwo"))
	testing.expect_value(t, len(sent[1].thinking), 0)
	testing.expect(t, occupancy(&s, "") < full - 900)

	// Room for less than one: the running turn keeps its prompt and its newest round.
	moved, _ = evict_to(&s, "", base, {})
	testing.expect(t, moved)
	sent = window(&s)
	testing.expect_value(t, len(sent), 3)
	testing.expect(t, strings.contains(sent[0].text, "2 turns, and the first 2 rounds of this one"), sent[0].text)
	testing.expect(t, strings.has_suffix(sent[0].text, "\nthree"))
	testing.expect(t, strings.contains(sent[1].calls[0].arguments, "z"))
	moved, _ = evict_to(&s, "", base, {})
	testing.expect(t, !moved, "there was nothing left to take")

	// By hand, only finished turns go.
	s = history()
	turns, _ := evict_share(&s, 100)
	testing.expect_value(t, turns, 2)
	testing.expect_value(t, s.floor, 8)
}

@(test)
occupancy_trusts_the_providers_count :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	s := history()
	s.messages[7].usage = {input = 50_000, cache_read = 100, output = 7}
	after := 0
	for m in s.messages[8:] {
		after += weight(m)
	}
	testing.expect_value(t, occupancy(&s, ""), 50_107 + after)
	// That count is of a window which is gone.
	raise_floor(&s, 4)
	testing.expect(t, occupancy(&s, "") < 10_000)
}

@(test)
only_a_length_refusal_reads_as_one :: proc(t: ^testing.T) {
	testing.expect(t, too_long(400, "anthropic answered HTTP 400: prompt is too long: 210000 tokens > 200000 maximum"))
	testing.expect(t, too_long(400, "This model's maximum context length is 128000 tokens"))
	testing.expect(t, too_long(413, ""))
	testing.expect(t, !too_long(400, "max_tokens is too large"))
	testing.expect(t, !too_long(500, "context length"))
}
