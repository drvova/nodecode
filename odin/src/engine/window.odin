package engine

import "../wire"
import "core:fmt"
import "core:strings"

// The window is the part of the history a request carries. Evicting never
// edits the history: it moves the session's floor, and the window is worked
// out from the floor each time, so a resumed session sends what this one did.

// Past this share of the model's window the oldest history leaves, down to EVICT_TO.
EVICT_AT :: 0.85
EVICT_TO :: 0.50

// How many lines a stub gives to what the evicted part was about.
@(private)
STUB_LINES :: 40

// window is what the next request carries: a stub for what the floor cut off,
// then the rest. A turn the floor cuts through keeps its prompt. The caller
// deletes the slice.
@(private)
window :: proc(s: ^Session) -> []Message {
	kept := make([dynamic]Message, 0, len(s.messages))
	stub := ""
	if s.floor > 0 {
		stub = stub_text(s)
	}
	for m, i in s.messages {
		if !carried(s, i) {
			continue
		}
		m := m
		if m.seq <= s.floor_seq {
			// The API takes signed thinking only behind the history it was made after.
			m.thinking = nil
		}
		if m.role == .User {
			parts := make([dynamic]string, context.temp_allocator)
			if len(kept) == 0 {
				append(&parts, s.messages[0].instructions, stub)
			}
			append(&parts, m.aside, m.text)
			m.text = joined(parts[:])
		}
		append(&kept, m)
	}
	return kept[:]
}

@(private)
joined :: proc(parts: []string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for part in parts {
		if part == "" {
			continue
		}
		if strings.builder_len(b) > 0 {
			strings.write_byte(&b, '\n')
		}
		strings.write_string(&b, part)
	}
	return strings.to_string(b)
}

// carried says whether the window has message i: it is past the floor, or it
// is the prompt of the turn the floor cuts through.
@(private)
carried :: proc(s: ^Session, i: int) -> bool {
	if s.messages[i].seq > s.floor {
		return true
	}
	if s.messages[i].role != .User {
		return false
	}
	for m in s.messages[i + 1:] {
		if m.role == .User {
			return false
		}
		if m.seq > s.floor {
			return true
		}
	}
	return false
}

// stub_text stands where the evicted part was: its place in the log, how to
// read it back, and one line for each prompt and each run that opened with a comment.
@(private)
stub_text :: proc(s: ^Session) -> string {
	first, turns, rounds := 0, 0, 0
	lines := make([dynamic]string, context.temp_allocator)
	for m, i in s.messages {
		if m.seq > s.floor {
			break
		}
		if carried(s, i) {
			// The prompt stays, so what went is this turn's rounds.
			rounds = 0
			continue
		}
		if first == 0 {
			first = m.seq
		}
		#partial switch m.role {
		case .User:
			turns += 1
			rounds = 0
			append(&lines, fmt.tprintf("seq %d · asked: %s", m.seq, first_line(m.text)))
		case .Assistant:
			rounds += 1
			for call in m.calls {
				arguments, _ := wire.parse(call.arguments, false, context.temp_allocator)
				if run := strings.trim_space(wire.str(arguments, "run")); strings.has_prefix(run, "//") {
					append(&lines, fmt.tprintf("seq %d · %s", m.seq, first_line(run)))
				}
			}
		}
	}
	cut := false
	for m, i in s.messages {
		cut |= m.role == .User && m.seq <= s.floor && carried(s, i)
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "[history evicted: seq %d–%d · %d turns", first, s.floor, turns)
	if cut {
		fmt.sbprintf(&b, ", and the first %d rounds of this one", rounds)
	}
	fmt.sbprintf(&b, " · recall: nc.recall(match = \"text\", before = %d)]", s.floor + 1)
	if hidden := len(lines) - STUB_LINES; hidden > 0 {
		fmt.sbprintf(&b, "\n%d older lines are in the log", hidden)
	}
	for line in lines[max(0, len(lines) - STUB_LINES):] {
		fmt.sbprintf(&b, "\n%s", line)
	}
	return strings.to_string(b)
}

@(private)
first_line :: proc(text: string) -> string {
	line, _, _ := strings.partition(strings.trim_space(text), "\n")
	return strings.cut(line, 0, 160)
}

// weight is a message's rough size in tokens, at four bytes to the token.
@(private)
weight :: proc(m: Message) -> int {
	size := len(m.text) + len(m.aside)
	for call in m.calls {
		size += len(call.name) + len(call.arguments)
	}
	return size / 4 + 8
}

@(private)
standing :: proc(s: ^Session, system: string) -> int {
	size := len(system) + len(EVAL_TOOL_TEXT) + len(EVAL_TOOL_SCHEMA)
	if len(s.messages) > 0 {
		size += len(s.messages[0].instructions)
	}
	return size / 4
}

// occupancy is about how many tokens the next request carries: what the
// provider last counted, plus an estimate of what came after it.
occupancy :: proc(s: ^Session, system: string) -> int {
	total := standing(s, system)
	for m, i in s.messages {
		if !carried(s, i) {
			continue
		}
		counted := m.usage.input + m.usage.cache_read + m.usage.cache_write + m.usage.output
		// A count from before the last eviction measured another window.
		if counted > 0 && m.seq > s.floor_seq {
			total = counted
		} else {
			total += weight(m)
		}
	}
	return total
}

// evict_to raises the floor until the window is about `target` tokens. Whole
// turns leave first, oldest first, then rounds of the running turn. The newest
// round and the running turn's prompt never do. moved is false when there was
// nothing more to take.
@(private)
evict_to :: proc(s: ^Session, system: string, target: int, observer: Observer) -> (moved: bool, problem: string) {
	before := occupancy(s, system)
	raw := standing(s, system)
	last_answer := -1
	for m, i in s.messages {
		if carried(s, i) {
			raw += weight(m)
		}
		if m.role == .Assistant {
			last_answer = i
		}
	}
	// The estimate leaves by weight, and the provider's own count is the truer total.
	scale := f64(before) / f64(max(raw, 1))
	floor := s.floor
	// left runs message by message; reached is what it was at the last place to cut.
	left, reached := raw, raw
	prompt := 0
	for m, i in s.messages[:max(0, len(s.messages) - 1)] {
		if f64(reached) * scale <= f64(target) {
			break
		}
		if m.role == .User {
			prompt = weight(m)
		} else if m.seq > s.floor {
			left -= weight(m)
		}
		next := s.messages[i + 1]
		switch {
		case m.seq <= s.floor:
		case next.role == .User:
			left -= prompt
			floor, reached = m.seq, left
		case m.role == .Tool && next.role == .Assistant && in_last_turn(s, i) && i < last_answer:
			floor, reached = m.seq, left
		}
	}
	if floor == s.floor {
		return false, ""
	}
	if problem = raise_floor(s, floor); problem != "" {
		return false, problem
	}
	if observer.notice != nil {
		observer.notice(observer.data, fmt.tprintf("context ~%d → ~%d tokens: the oldest history left it and can be read back", before, occupancy(s, system)))
	}
	return true, ""
}

@(private)
in_last_turn :: proc(s: ^Session, i: int) -> bool {
	for m in s.messages[i + 1:] {
		if m.role == .User {
			return false
		}
	}
	return true
}

@(private)
raise_floor :: proc(s: ^Session, floor: int) -> (problem: string) {
	seq := s.messages[len(s.messages) - 1].seq
	if s.journal.evicted != nil {
		if seq, problem = s.journal.evicted(s.journal.data, floor); problem != "" {
			return fmt.aprintf("the eviction cannot be saved: %s", problem)
		}
	}
	s.floor, s.floor_seq = floor, seq
	return ""
}

// evict_share drops about `percent` of the finished turns a request still
// carries, oldest first. The newest turn stays. It answers how many went.
evict_share :: proc(s: ^Session, percent: int) -> (turns: int, problem: string) {
	total := 0
	for m, i in s.messages {
		if carried(s, i) {
			total += weight(m)
		}
	}
	floor, gone, passed := s.floor, 0, 0
	for m, i in s.messages[:max(0, len(s.messages) - 1)] {
		if gone * 100 >= total * percent {
			break
		}
		if carried(s, i) {
			passed += weight(m)
		}
		if s.messages[i + 1].role == .User && m.seq > s.floor {
			floor, gone = m.seq, passed
			turns += 1
		}
	}
	if floor == s.floor {
		return 0, ""
	}
	return turns, raise_floor(s, floor)
}

// too_long recognizes a provider's refusal of a request that does not fit its
// model. The phrases are OpenAI's and its imitators', Anthropic's, Google's and llama.cpp's.
@(private)
too_long :: proc(status: int, detail: string) -> bool {
	if status == 413 {
		return true
	}
	if status != 400 && status != 0 {
		return false
	}
	text := strings.to_lower(detail, context.temp_allocator)
	for phrase in ([]string{"context length", "context_length", "context window", "context limit", "context size", "maximum context", "prompt is too long", "input token count"}) {
		if strings.contains(text, phrase) {
			return true
		}
	}
	return false
}
