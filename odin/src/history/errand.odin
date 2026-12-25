package history

import "../store"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"

// What a session knows of the errands sent from it is in its own events: that
// one began, and what came of it.
ERRAND :: "session.errand_begun"
ERRAND_ENDED :: "session.errand_ended"

Errand_Outcome :: enum {
	None,
	Done,
	Failed,
	Stopped,
}

ERRAND_OUTCOMES := [Errand_Outcome]string {
	.None    = "over",
	.Done    = "done",
	.Failed  = "failed",
	.Stopped = "stopped",
}

Errand :: struct {
	id, task:     string,
	begun, ended: time.Time,
	outcome:      Errand_Outcome,
	// Why it failed.
	reason:       string,
}

// send_off makes the session of an errand: it goes on from the last finished turn,
// and what it spends is its sender's.
send_off :: proc(from: ^Session) -> (s: ^Session, problem: string) {
	if is_created(from) {
		if s, problem = branch(from, id = new_session(), finished = true); problem != "" {
			return
		}
	} else {
		// Nothing can be branched off what is not in the log yet.
		s = begin(from.log, from.folder)
		s.pick = from.pick
	}
	s.errand, s.payer = strings.clone(from.id), strings.clone(payer(from))
	return
}

@(private)
is_created :: proc(s: ^Session) -> bool {
	sync.guard(&s.lock)
	return s.created != 0
}

errand_begun :: proc(s: ^Session, id, task: string) -> (problem: string) {
	_, problem = note(s, ERRAND, task, {"id", id})
	return
}

// errand_over records what came of one, and the line that the model hears of it.
errand_over :: proc(s: ^Session, id: string, e: Errand, answer: string, files: []Changed_File = nil) -> (problem: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "id", id)
	wire.str_member(&b, "task", e.task)
	wire.str_member(&b, "outcome", ERRAND_OUTCOMES[e.outcome])
	if e.reason != "" {
		wire.str_member(&b, "reason", e.reason)
	}
	wire.member(&b, "files")
	strings.write_byte(&b, '[')
	for file in files {
		wire.comma(&b)
		wire.encode(&b, wire.Value(file.path))
	}
	strings.write_string(&b, "]}")

	word := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&word, `The errand "%s" `, e.task)
	switch e.outcome {
	case .None, .Done:
		strings.write_string(&word, "is done")
	case .Failed:
		fmt.sbprintf(&word, "failed (%s)", e.reason)
	case .Stopped:
		strings.write_string(&word, "was stopped")
	}
	NAMED :: 10
	for file, i in files[:min(len(files), NAMED)] {
		fmt.sbprintf(&word, "%s%s", ", " if i > 0 else "; it changed ", file.path)
	}
	if more := len(files) - NAMED; more > 0 {
		fmt.sbprintf(&word, " and %d more", more)
	}
	strings.write_byte(&word, '.')

	sync.guard(&s.lock)
	turn := s.turn if s.turn != "" else s.head
	_, problem = record(s, {turn = turn, kind = ERRAND_ENDED, text = answer, payload = strings.to_string(b)}, {turn = turn, kind = WORD, text = strings.to_string(word)})
	return
}

// errands is those sent from the session, the first one first. All of it is the
// temp allocator's.
errands :: proc(s: ^Session) -> (all: []Errand, problem: string) {
	return errands_from(s.log, s.id)
}

// errand_of is what an errand's sender knows of it.
errand_of :: proc(s: ^Session) -> (e: Errand, known: bool) {
	all, _ := errands_from(s.log, s.errand)
	for each in all {
		if each.id == s.id {
			return each, true
		}
	}
	return
}

@(private)
errands_from :: proc(log: ^store.Store, id: string) -> (all: []Errand, problem: string) {
	context.allocator = context.temp_allocator
	found: []store.Event
	if found, problem = store.events(log, "select " + store.EVENT_COLUMNS + " from events e where e.session = ? and e.kind in ('" + ERRAND + "', '" + ERRAND_ENDED + "') order by e.seq", id); problem != "" {
		return
	}
	listed := make([dynamic]Errand)
	for event in found {
		about, _ := wire.parse(event.payload)
		at, _ := time.rfc3339_to_time_utc(event.at)
		if event.kind == ERRAND {
			append(&listed, Errand{id = wire.str(about, "id"), task = event.text, begun = at})
			continue
		}
		for &e in listed {
			if e.id == wire.str(about, "id") {
				e.ended = at
				for word, outcome in ERRAND_OUTCOMES {
					if word == wire.str(about, "outcome") {
						e.outcome = outcome
					}
				}
			}
		}
	}
	return listed[:], ""
}
