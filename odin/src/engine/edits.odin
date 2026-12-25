package engine

import "core:fmt"
import "core:strings"
import "core:sync"

// The model may take messages out of its own window. As with eviction the log
// keeps them, and what a request carries follows from the log, so a resumed
// session sends what this one did. An edit is asked for while an evaluation
// runs and takes effect at the next request.

Edit :: struct {
	// The messages to leave out, by their place in the log.
	seqs: []int,
	// What the model wants to remember of them, or FOR_ROOM.
	note: string,
}

// FOR_ROOM is the note of an edit that the person asked for: it takes out
// results alone, and what stands for each says why.
FOR_ROOM :: "[to make room]"

// listing is the window as the model sees it from an evaluation: a line for
// each message, with its place, its rough size and how it begins.
listing :: proc(s: ^Session) -> string {
	sync.guard(&s.lock)
	b := strings.builder_make()
	total := 0
	for m, i in s.messages {
		if carried(s, i) {
			total += weight(m)
		}
	}
	fmt.sbprintf(&b, "~%d tokens in %d messages", total, len(s.messages))
	if s.provider.window > 0 {
		fmt.sbprintf(&b, ", of a window of %d", s.provider.window)
	}
	stays := newest(s)
	for m, i in s.messages {
		if !carried(s, i) {
			continue
		}
		what: string
		text := m.text
		switch m.role {
		case .User:
			what = "prompt"
		case .Assistant:
			what = "you"
			if len(m.calls) > 0 {
				what, text = "call", m.calls[0].arguments
			}
		case .Tool:
			what = "result" if m.kept == .Whole else "dropped result"
		}
		fmt.sbprintf(&b, "\n%d · %s · ~%d · %s%s", m.seq, what, weight(m), first_line(text), " · stays" if protected(s, i, stays) else "")
	}
	return strings.to_string(b)
}

// newest is where the round the model is in begins.
@(private)
newest :: proc(s: ^Session) -> int {
	#reverse for m, i in s.messages {
		if m.role == .Assistant {
			return i
		}
	}
	return len(s.messages)
}

@(private)
protected :: proc(s: ^Session, i, newest: int) -> bool {
	return i >= newest || (s.messages[i].role == .User && in_last_turn(s, i))
}

// drop asks for the messages from first to last to leave, but for those named
// in keep. It says what will, or why nothing does.
drop :: proc(s: ^Session, first, last: int, keep: []int, note: string) -> (told, problem: string) {
	sync.guard(&s.lock)
	stays := newest(s)
	seqs := make([dynamic]int)
	size, spared := 0, 0
	next: for m, i in s.messages {
		if m.seq < first || m.seq > last || !carried(s, i) || m.kept != .Whole {
			continue
		}
		for seq in keep {
			if seq == m.seq {
				continue next
			}
		}
		if protected(s, i, stays) {
			spared += 1
			continue
		}
		append(&seqs, m.seq)
		size += weight(m)
	}
	if len(seqs) == 0 {
		delete(seqs)
		if spared > 0 {
			return "", "the prompt you are working on and your newest round stay"
		}
		return "", fmt.aprintf("nothing in your context is between seq %d and %d; nc.window() lists it", first, last)
	}
	append(&s.asked, Edit{seqs[:], strings.clone(strings.trim_space(note))})
	return fmt.aprintf("%d messages, ~%d tokens, leave your context at the next request", len(seqs), size), ""
}

// take_edits makes the edits asked for since the last request.
@(private)
take_edits :: proc(s: ^Session, system: string, observer: Observer) -> (problem: string) {
	asked: []Edit
	{
		sync.guard(&s.lock)
		asked = s.asked[:]
		s.asked = nil
	}
	if len(asked) == 0 {
		return ""
	}
	before, count := occupancy(s, system), 0
	for edit in asked {
		seq := s.messages[len(s.messages) - 1].seq
		if s.journal.edited != nil {
			if seq, problem = s.journal.edited(s.journal.data, edit); problem != "" {
				return fmt.aprintf("the context edit cannot be saved: %s", problem)
			}
		}
		count += apply(s, edit, seq)
	}
	if observer.notice != nil && count > 0 {
		observer.notice(observer.data, fmt.tprintf("context ~%d → ~%d tokens: the model took %d messages out", before, occupancy(s, system), count))
	}
	return ""
}

// apply leaves an edit's messages out of the window. seq is the edit's own
// place in the log: thinking up to there was made behind a history that is no more.
apply :: proc(s: ^Session, edit: Edit, seq: int) -> (count: int) {
	sync.guard(&s.lock)
	ahead := make([dynamic]string, context.temp_allocator)
	first, last := 0, 0
	inside := false
	for &m, i in s.messages {
		// A call and its results leave together.
		if m.role != .Tool {
			inside = false
		}
		named := false
		for wanted in edit.seqs {
			named |= wanted == m.seq
		}
		if !(named || inside) || m.kept == .Gone || m.seq <= s.floor && !carried(s, i) {
			continue
		}
		inside |= m.role == .Assistant
		m.kept = .Blank if m.role == .Tool && !inside else .Gone
		m.roomed = edit.note == FOR_ROOM
		if m.kept == .Gone && m.ahead != "" {
			append(&ahead, m.ahead)
			m.ahead = ""
		}
		if first == 0 {
			first = m.seq
		}
		last = m.seq
		count += 1
	}
	if count == 0 {
		return
	}
	s.floor_seq = max(s.floor_seq, seq)
	if edit.note == FOR_ROOM {
		return
	}
	line := fmt.tprintf("[you took %d messages out of your context: seq %d–%d · nc.recall_entry(seq) reads one back]", count, first, last)
	append(&ahead, line, edit.note)
	for &m, i in s.messages {
		if m.seq > first && m.role != .Assistant && carried(s, i) {
			append(&ahead, m.ahead)
			m.ahead = strings.clone(joined(ahead[:]))
			break
		}
	}
	return
}
