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
		append(&m.calls, Tool_Call{id = "c", name = "eval", arguments = strings.concatenate({`{"run":"`, run, `"}`})})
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

// What a person looks into is what the next request carries, not the whole log.
@(test)
what_fills_the_window_can_be_read :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	s := history()
	s.system, s.index = "You are.\n\nKept: a note", "Kept: a note"
	s.messages[0].instructions = "<harness kind=\"instructions\">\nFrom /p/AGENTS.md:\nRULES\n</harness>\n"
	evict_to(&s, "", occupancy(&s, "") - 900, {})

	prompt := held(&s, .Prompt)
	testing.expect_value(t, len(prompt), 3)
	for want, i in ([]string{"You are.", "Kept: a note", "RULES"}) {
		text, found := held_text(&s, prompt[i].id)
		testing.expect(t, found && text == want, text)
	}
	testing.expect_value(t, prompt[2].about, "/p/AGENTS.md")
	tools := held(&s, .Tools)
	testing.expect(t, len(tools) == 1 && tools[0].label == "eval")
	past := held(&s, .History)
	testing.expect_value(t, len(past), 1 + len(s.messages) - s.floor)
	testing.expect_value(t, past[0].label, "put away")
	testing.expect_value(t, past[1].about, "two")
	testing.expect(t, past[2].label == "call eval" && past[2].about == "// reads the log", past[2].about)
	code, _ := held_text(&s, past[2].id)
	testing.expect_value(t, code, "eval:\n// reads the log\nx")
	_, found := held_text(&s, "1")
	testing.expect(t, !found, "what was put away is still read")
	// A cell that rewrites the prompt leaves nothing to tell apart.
	s.system = "Rewritten."
	testing.expect_value(t, len(held(&s, .Prompt)), 2)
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
	sent := window(&s, {})
	testing.expect_value(t, len(sent), len(s.messages) - 4)
	testing.expect(t, strings.has_prefix(sent[0].text, "RULES\n[history evicted: seq 1–4 · 1 turns · recall: nc.recall(match = \"text\", before = 5)]\n"), sent[0].text)
	testing.expect(t, strings.contains(sent[0].text, "seq 1 · asked: one\nseq 2 · // reads the log\n"), sent[0].text)
	testing.expect(t, strings.has_suffix(sent[0].text, "\ntwo"))
	testing.expect_value(t, len(sent[1].thinking), 0)
	testing.expect(t, occupancy(&s, "") < full - 900)

	// Room for less than one: the running turn keeps its prompt and its newest round.
	moved, _ = evict_to(&s, "", base, {})
	testing.expect(t, moved)
	sent = window(&s, {})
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

@(test)
what_the_model_takes_out_leaves_whole_rounds :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	s := history()
	// 1 prompt, 2 call, 3 result, 4 answer; 5-8 the same; 9 prompt, 10-15 rounds.
	_, problem := drop(&s, 9, 99, nil, "")
	testing.expect_value(t, problem, "")
	s.asked = nil
	_, problem = drop(&s, 14, 99, nil, "")
	testing.expect(t, strings.contains(problem, "stay"), problem)
	_, problem = drop(&s, 90, 99, nil, "")
	testing.expect(t, strings.contains(problem, "nothing"), problem)

	// A result alone leaves a line; a call takes its result along, and what is kept stays.
	drop(&s, 1, 8, {5, 6, 8}, "the log says 42")
	drop(&s, 10, 10, nil, "")
	testing.expect_value(t, len(window(&s, {})), 15)
	testing.expect_value(t, take_edits(&s, "", {}), "")
	sent := window(&s, {})
	testing.expect_value(t, len(sent), 9)
	testing.expect_value(t, sent[0].role, Role.User)
	testing.expect(t, strings.has_prefix(sent[0].text, "RULES\n[you took 5 messages out"), sent[0].text)
	testing.expect(t, strings.has_suffix(sent[0].text, "the log says 42\ntwo"), sent[0].text)
	testing.expect(t, strings.contains(sent[2].text, "nc.recall_entry(7)"), sent[2].text)
	testing.expect_value(t, sent[4].text, "three")
	testing.expect(t, strings.contains(sent[6].text, "seq 10–11"), sent[6].text)
	testing.expect_value(t, len(sent[5].thinking), 0)
	testing.expect(t, strings.contains(listing(&s), "\n9 · prompt · ~9 · three · stays\n12 · call"), listing(&s))

	// With the prompts gone too, a conversation still opens with the person.
	drop(&s, 5, 5, nil, "")
	testing.expect_value(t, take_edits(&s, "", {}), "")
	testing.expect_value(t, window(&s, {})[0].role, Role.User)
	testing.expect_value(t, window(&s, {})[1].role, Role.Assistant)
}

@(test)
old_results_leave_and_all_else_stays :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	large, small := strings.repeat("x", LARGE_RESULT + 1), strings.repeat("x", LARGE_RESULT)
	turn :: proc(s: ^Session, prompt: string, results: ..string) {
		add(s, {role = .User, text = prompt})
		for text in results {
			m := Message{role = .Assistant}
			append(&m.calls, Tool_Call{id = "c", name = "eval", arguments = "{}"})
			add(s, m)
			add(s, {role = .Tool, call_id = "c", text = text})
		}
		add(s, {role = .Assistant, text = "answer"})
	}
	s: Session
	turn(&s, "one", large, small)
	seqs, _ := old_results(&s)
	testing.expect_value(t, len(seqs), 1)
	turn(&s, "two", large)
	turn(&s, "three", large)
	_, before := weights(&s)
	_, estimate := old_results(&s)
	count, tokens, problem := evict_results(&s)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, count, 2)
	testing.expect_value(t, tokens, estimate)
	_, after := weights(&s)
	testing.expect_value(t, before - after, tokens)

	sent := window(&s, {})
	testing.expect_value(t, len(sent), len(s.messages))
	for m, i in sent {
		testing.expect_value(t, m.role, s.messages[i].role)
		gone := i == 2 || i == 8
		if gone {
			testing.expect(t, strings.has_prefix(m.text, "[this result left your context to make room; nc.recall_entry("), m.text)
		} else {
			testing.expect_value(t, m.text, s.messages[i].text)
		}
	}
	count, _, _ = evict_results(&s)
	testing.expect_value(t, count, 0)
	// What the model takes out itself still says so.
	drop(&s, 13, 13, nil, "")
	add(&s, {role = .User, text = "four"})
	take_edits(&s, "", {})
	testing.expect(t, strings.has_prefix(window(&s, {})[12].text, "[you took this result out"), window(&s, {})[12].text)
}

@(test)
images_are_sent_while_their_turn_runs :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	s: Session
	image := []Image{{"/nowhere/a.png", "image/png"}}
	add(&s, {role = .User, text = "look", images = image})
	testing.expect_value(t, len(window(&s, {})[0].images), 1)
	testing.expect_value(t, len(window(&s, {images = .No})[0].images), 0)
	testing.expect(t, strings.contains(window(&s, {id = "p", model = "m", images = .No})[0].text, "p/m takes none"))
	m := Message{role = .Assistant, text = "seen", prefix = "p"}
	append(&m.thinking, Thinking{text = "t", signature = "s"})
	add(&s, m)
	testing.expect_value(t, len(window(&s, {})[1].thinking), 1)
	add(&s, {role = .User, text = "next"})
	sent := window(&s, {})
	testing.expect_value(t, len(sent[0].images), 0)
	testing.expect(t, strings.contains(sent[0].text, "/nowhere/a.png"), sent[0].text)
	testing.expect_value(t, len(sent[1].thinking), 0)
}

@(test)
a_question_beside_takes_whole_rounds_and_leaves_nothing :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	s := history()
	_, ok := beside(&s, "why?")
	testing.expect(t, !ok, "nothing was readied yet")
	ready(&s)
	count := len(s.messages)
	b: Beside
	b, ok = beside(&s, "why?")
	testing.expect(t, ok)
	testing.expect_value(t, len(b.messages), count + 1)
	testing.expect_value(t, len(s.messages), count)
	testing.expect_value(t, b.system, system_prompt(&s, {}))
	testing.expect_value(t, b.tools[0].name, "eval")
	last := b.messages[count]
	testing.expect(t, last.role == .User && strings.has_suffix(last.text, "\n\nwhy?"), last.text)

	// Two calls, of which one has its result: the round is not sent.
	m := Message{role = .Assistant}
	append(&m.calls, Tool_Call{id = "a", name = "eval"}, Tool_Call{id = "b", name = "eval"})
	add(&s, m)
	b, _ = beside(&s, "why?")
	testing.expect_value(t, len(b.messages), count + 1)
	add(&s, {role = .Tool, call_id = "a", text = "1"})
	b, _ = beside(&s, "why?")
	testing.expect_value(t, len(b.messages), count + 1)
	add(&s, {role = .Tool, call_id = "b", text = "2"})
	b, _ = beside(&s, "why?")
	testing.expect_value(t, len(b.messages), count + 4)

	// Ahead of a first prompt it brings the instructions itself.
	empty := Session{instructions = "RULES"}
	ready(&empty)
	b, _ = beside(&empty, "why?")
	testing.expect_value(t, len(b.messages), 1)
	testing.expect(t, strings.has_prefix(b.messages[0].text, "RULES\n"), b.messages[0].text)
}
