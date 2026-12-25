package history

import "../engine"
import "../snapshot"
import "../store"
import "../wire"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

@(private)
count :: proc(text: string) -> int {
	number, _ := strconv.parse_f64(text)
	return int(number)
}

// use_copies readies the copies of the session's folder that undo restores.
use_copies :: proc(s: ^Session, home_root: string, cancel: ^bool) {
	s.copies, s.why_not = snapshot.open(home_root, s.folder, cancel)
	s.has_copies = s.why_not == ""
}

// run is engine.run_turn with its beginning, its end and the folder's state
// around it recorded.
run :: proc(s: ^Session, prompt, aside: string, images: []engine.Image, observer: engine.Observer) -> (ending: engine.Ending, problem: string) {
	s.observer = observer
	ending, problem = engine.run_turn(s.conversation, prompt, aside, observer, images)
	return finish(s, ending, problem)
}

// resume takes up the turn a crash left open.
resume :: proc(s: ^Session, observer: engine.Observer) -> (ending: engine.Ending, problem: string) {
	s.observer = observer
	tries: int
	if tries, problem = store.number(s.log, "select total(kind = '" + RESUMED + "') - total(kind = '" + RELEASED + "') from events where turn = ? and kind in ('" + RESUMED + "', '" + RELEASED + "')", s.turn); problem != "" {
		return .Failed, problem
	}
	if tries >= MAX_RESUMES {
		return finish(s, .Failed, fmt.aprintf("this turn was cut off %d times, so it is not taken up again", tries + 1))
	}
	if _, problem = note(s, RESUMED, ""); problem != "" {
		return .Failed, problem
	}
	trees: map[string]string
	if trees, problem = captured(s, s.turn); problem != "" {
		return .Failed, problem
	}
	s.before = trees["start"]
	messages := s.conversation.messages
	if last := messages[len(messages) - 1]; last.role == .Assistant && len(last.calls) == 0 && last.onward == "" {
		// Only its ending was lost.
		return finish(s, .Completed, "")
	}
	ending, problem = engine.continue_turn(s.conversation, observer)
	return finish(s, ending, problem)
}

// refuse records a prompt that cannot run, and why. With a turn left open by a
// crash, it is that one that ends.
refuse :: proc(s: ^Session, prompt, reason: string) -> (ending: engine.Ending, problem: string) {
	if s.turn == "" {
		if _, problem = wrote(s, {role = .User, text = prompt}); problem != "" {
			return .Failed, problem
		}
	}
	return finish(s, .Failed, reason)
}

@(private)
finish :: proc(s: ^Session, ending: engine.Ending, reason: string) -> (engine.Ending, string) {
	if s.turn == "" {
		return ending, reason
	}
	kind := COMPLETED
	switch ending {
	case .Completed:
	case .Failed:
		kind = FAILED
	case .Cancelled:
		kind = CANCELLED
	}
	// Before the end is told: from then on whoever waited may change the files,
	// and those changes are not the turn's.
	copied := s.before != ""
	if copied {
		// What stopped the turn is not to stop this: the files of a turn cut off
		// are the ones most wanted back. The start's copy left little to do.
		copies := s.copies
		copies.cancel = nil
		s.last = {s.turn, s.before, capture(s, copies, "end")}
		s.before = ""
	}
	{
		sync.guard(&s.lock)
		if _, problem := record(s, {turn = s.turn, kind = kind, text = reason, payload = "{}"}); problem != "" {
			// The turn stays open, and is taken up again when the session is next opened.
			return .Failed, reason if ending == .Failed else fmt.aprintf("the turn's end cannot be saved: %s", problem)
		}
		s.turn = ""
	}
	if copied {
		snapshot.tidy(s.copies)
	}
	return ending, reason
}

// capture copies the folder at a turn's start or end. A turn goes on without
// it: undo then says that it cannot restore the files.
@(private)
capture :: proc(s: ^Session, copies: snapshot.Folder, boundary: string) -> string {
	tree, problem := snapshot.capture(copies, fmt.tprintf("%s/%s", s.turn, boundary))
	if problem != "" && s.observer.notice != nil {
		s.observer.notice(s.observer.data, fmt.tprintf("undo will not restore this turn's files: %s", problem))
	}
	note(s, CAPTURED, problem, {"boundary-kind", boundary}, {"tree-sha", tree})
	return tree
}

@(private)
captured :: proc(s: ^Session, turn: string) -> (trees: map[string]string, problem: string) {
	found: []store.Event
	found, problem = store.events(s.log, "select " + store.EVENT_COLUMNS + " from events e where e.turn = ? and e.kind = '" + CAPTURED + "' order by e.seq", turn)
	for event in found {
		about, _ := wire.parse(event.payload)
		trees[wire.str(about, "boundary-kind")] = wire.str(about, "tree-sha")
	}
	return
}

@(private)
wrote :: proc(data: rawptr, m: engine.Message) -> (seq: int, problem: string) {
	s := (^Session)(data)
	switch m.role {
	case .User:
		{
			sync.guard(&s.lock)
			turn := s.next.turn if s.next.turn != "" else new_turn()
			payload := asked({"parent-turn-id", s.head}, {"instructions", m.instructions}, {"aside", m.aside}, {"command-id", s.next.command}, {"wake", "yes" if s.next.wake else ""}, {"cell", s.next.cell}, {"typed", s.next.typed}, target = s.next.target, images = m.images)
			if s.files != s.head {
				b := strings.builder_make(context.temp_allocator)
				strings.write_string(&b, payload[:len(payload) - 1])
				wire.str_member(&b, FILES, s.files)
				strings.write_byte(&b, '}')
				payload = strings.to_string(b)
			}
			s.next = {}
			started := store.Event{turn = turn, kind = STARTED, text = m.text, payload = payload}
			if s.unwritten {
				seq, problem = record(s, selected(s.pick, s.earlier), started)
				seq += 1
			} else {
				seq, problem = record(s, started)
			}
			if problem != "" {
				return 0, problem
			}
			s.unwritten = false
			s.head, s.files, s.turn = turn, turn, turn
		}
		// After the prompt is safe: a folder's first copy takes a while.
		if s.has_copies {
			s.before = capture(s, s.copies, "start")
		}
	case .Assistant:
		sync.guard(&s.lock)
		events := make([dynamic]store.Event, context.temp_allocator)
		append(&events, store.Event{turn = s.turn, kind = ANSWER, text = m.text, payload = answer_payload(m)})
		for call in m.calls {
			append(&events, store.Event{turn = s.turn, kind = CALL, text = call.arguments, payload = object({"id", call.id}, {"name", call.name}, {"signature", call.signature})})
		}
		return record(s, ..events[:])
	case .Tool:
		sync.guard(&s.lock)
		payload := asked({"id", m.call_id}, images = m.images)
		if m.steps != "" {
			payload = fmt.tprintf(`%s,"steps":%s}`, payload[:len(payload) - 1], m.steps)
		}
		return record(s, {turn = s.turn, kind = RESULT, text = m.text, payload = payload})
	}
	return
}

@(private)
answer_payload :: proc(m: engine.Message) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "provider", m.provider)
	wire.str_member(&b, "model", m.model)
	wire.str_member(&b, "prefix", m.prefix)
	if m.onward != "" {
		wire.str_member(&b, "onward", m.onward)
	}
	usage_member(&b, m.usage)
	if m.first > 0 {
		wire.member(&b, "first-ms")
		fmt.sbprint(&b, int(time.duration_milliseconds(m.first)))
	}
	wire.member(&b, "thinking")
	strings.write_byte(&b, '[')
	for t in m.thinking {
		wire.comma(&b)
		strings.write_string(&b, object({"text", t.text}, {"signature", t.signature}, {"id", t.id}, {"redacted", t.redacted}))
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
usage_member :: proc(b: ^strings.Builder, u: engine.Usage) {
	wire.member(b, "usage")
	fmt.sbprintf(b, `{{"input":%d,"output":%d,"cache-read":%d,"cache-write":%d}}`, u.input, u.output, u.cache_read, u.cache_write)
}

// note_side_call keeps what a request beside the conversation spent.
note_side_call :: proc(s: ^Session, purpose, provider, model: string, usage: engine.Usage) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "purpose", purpose)
	wire.str_member(&b, "provider", provider)
	wire.str_member(&b, "model", model)
	usage_member(&b, usage)
	strings.write_byte(&b, '}')
	sync.guard(&s.lock)
	record(s, {turn = s.head, kind = SIDE_CALL, payload = strings.to_string(b)})
}

@(private)
evicted :: proc(data: rawptr, through: int) -> (seq: int, problem: string) {
	s := (^Session)(data)
	sync.guard(&s.lock)
	return record(s, {turn = s.turn if s.turn != "" else s.head, kind = EVICTED, payload = fmt.tprintf(`{{"through":%d}}`, through)})
}

@(private)
edited :: proc(data: rawptr, edit: engine.Edit) -> (seq: int, problem: string) {
	s := (^Session)(data)
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"seqs":[`)
	for at in edit.seqs {
		wire.comma(&b)
		fmt.sbprint(&b, at)
	}
	strings.write_string(&b, "]}")
	sync.guard(&s.lock)
	return record(s, {turn = s.turn if s.turn != "" else s.head, kind = EDITED, text = edit.note, payload = strings.to_string(b)})
}

// too_long remembers a window the provider taught, for every later session on that model.
@(private)
too_long :: proc(data: rawptr, tokens: int) {
	s := (^Session)(data)
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "provider", s.conversation.provider.id)
	wire.str_member(&b, "model", s.conversation.provider.model)
	wire.member(&b, "tokens")
	fmt.sbprintf(&b, "%d}}", tokens)
	sync.guard(&s.lock)
	// Losing it costs one refused request more.
	record(s, {turn = s.turn, kind = WINDOW, payload = strings.to_string(b)})
}
